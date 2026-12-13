# run_update.R
# Purpose: refresh the recall data from both sources and rerun the pipeline
# without anyone at the keyboard, then write a change report comparing the
# new data/bike_recalls.csv with the previous one.
#
# Steps:
#   1. Keep a copy of the current data/bike_recalls.csv for comparison.
#   2. Download the CPSC and Health Canada files to temporary paths, check
#      their record counts against methods/raw_counts.csv, and only then
#      replace the copies in data-raw/.
#   3. Run 03, 04, 05, 06, 12, 10, and 13 in order. Their console output goes to
#      data-interim/update_log.txt.
#   4. Write data-interim/change_report.md.
#
# Not run here:
#   - 01 and 02 are exploration scripts (02 also fetches sample pages).
#   - 07, 08, 09, and 11 are the validation samples and scoring. Validation
#     results describe the hand-labelled samples and must not change.
#
# Health Canada pages already in data-raw/hc_pages/ are not fetched again
# (03 skips cached pages), so only new notices cause new page requests.
#
# Run from the project folder:  Rscript R/run_update.R

library(httr2)
library(jsonlite)
library(dplyr)
library(readr)
library(stringr)
library(purrr)
library(tibble)

user_agent <- "bike-recall-surveillance (independent research project)"
log_path    <- "data-interim/update_log.txt"
report_path <- "data-interim/change_report.md"
prev_path   <- "data-interim/previous_bike_recalls.csv"

dir.create("data-raw", showWarnings = FALSE)
dir.create("data-interim", showWarnings = FALSE)

started <- Sys.time()
step <- function(msg) cat(format(Sys.time(), "%H:%M:%S"), msg, "\n")

# ---------------------------------------------------------------------------
# 1. Copy the current output so we can compare after the run
# ---------------------------------------------------------------------------
read_recalls <- function(path) {
  read_csv(path, col_types = cols(.default = col_character()))
}

step("Saving a copy of the current data/bike_recalls.csv")
file.copy("data/bike_recalls.csv", prev_path, overwrite = TRUE)
previous <- read_recalls(prev_path)

# ---------------------------------------------------------------------------
# 2. Download both sources, checking each file before it replaces the old one
# ---------------------------------------------------------------------------
# A download that fails, or returns far fewer records than the previous
# download, stops the run so a bad file never reaches the pipeline.
#
# The previous record counts are kept in methods/raw_counts.csv, which is
# tracked in git. The raw files themselves are not (data-raw/ is ignored), so
# on GitHub Actions there is no earlier copy to count: the tracked file is
# what makes the check work there.
min_share   <- 0.95  # new file must hold at least 95% of the previous record count
counts_path <- "methods/raw_counts.csv"

previous_counts <- if (file.exists(counts_path)) {
  read_csv(counts_path, col_types = cols(file = col_character(),
                                         records = col_integer(),
                                         downloaded_on = col_date()))
} else {
  tibble(file = character(), records = integer(), downloaded_on = as.Date(character()))
}

download_checked <- function(url, dest, count_records) {
  tmp <- tempfile(fileext = paste0(".", tools::file_ext(dest)))
  request(url) |>
    req_user_agent(user_agent) |>
    req_timeout(600) |>
    req_retry(max_tries = 3) |>
    req_perform(path = tmp)

  n_new <- count_records(tmp)

  # Previous count: the tracked record first, then a local copy of the file
  n_old <- previous_counts$records[previous_counts$file == basename(dest)]
  if (length(n_old) == 0) n_old <- if (file.exists(dest)) count_records(dest) else NA_integer_
  if (is.na(n_old)) {
    warning(basename(dest), ": no previous record count, so the size check was skipped.")
  } else if (n_new < min_share * n_old) {
    stop(sprintf("%s: new file has %d records, previous had %d. Stopping.",
                 basename(dest), n_new, n_old))
  }
  file.copy(tmp, dest, overwrite = TRUE)
  unlink(tmp)
  tibble(file = basename(dest), records_before = n_old, records_after = n_new)
}

count_cpsc <- function(path) nrow(fromJSON(path, simplifyDataFrame = TRUE))
count_hc   <- function(path) nrow(read_csv(path, show_col_types = FALSE))

step("Downloading CPSC recalls")
raw_cpsc <- download_checked(
  "https://www.saferproducts.gov/RestWebServices/Recall?format=json",
  "data-raw/cpsc_recalls_raw.json", count_cpsc)

step("Downloading Health Canada recalls and safety alerts")
raw_hc <- download_checked(
  paste0("https://recalls-rappels.canada.ca/sites/default/files/",
         "opendata-donneesouvertes/HCRSAMOpenData.csv"),
  "data-raw/hc_recalls_raw.csv", count_hc)

raw_counts <- bind_rows(raw_cpsc, raw_hc)

# Both downloads passed: record their counts for the next run's check
raw_counts |>
  transmute(file, records = records_after, downloaded_on = Sys.Date()) |>
  write_csv(counts_path)

# ---------------------------------------------------------------------------
# 3. Run the pipeline scripts in order
# ---------------------------------------------------------------------------
# Each script runs in its own environment so objects from one cannot leak
# into the next. Console output is appended to the log file.
pipeline <- c("R/03_fetch_hc_pages.R",
              "R/04_parse_hc_pages.R",
              "R/05_apply_case_definition.R",
              "R/06_classify_cases.R",
              "R/12_review_status.R",
              "R/10_data_dictionary.R",
              "R/13_signal_log.R")

pages_before <- length(list.files("data-raw/hc_pages", pattern = "\\.html$"))

cat("Update run started", format(started), "\n", file = log_path)
for (script in pipeline) {
  step(paste("Running", script))
  cat("\n\n==========", script, "==========\n", file = log_path, append = TRUE)
  log_con <- file(log_path, open = "a")
  sink(log_con)
  sink(log_con, type = "message")
  result <- tryCatch(
    { source(script, local = new.env()); "ok" },
    error = function(e) conditionMessage(e)
  )
  sink(type = "message")
  sink()
  close(log_con)
  if (result != "ok") stop(script, " failed: ", result, " (see ", log_path, ")")
}

pages_after <- length(list.files("data-raw/hc_pages", pattern = "\\.html$"))

# ---------------------------------------------------------------------------
# 4. Compare previous and new output, and write the change report
# ---------------------------------------------------------------------------
step("Writing the change report")
current <- read_recalls("data/bike_recalls.csv")

added   <- anti_join(current, previous, by = "record_id")
removed <- anti_join(previous, current, by = "record_id")

# Fields where a change to an existing record matters for the analysis
watch_fields <- c("case_status", "recall_date", "product_form", "is_ebike_related",
                  "failed_component", "hazard_group", "linked_cpsc_id",
                  "event_id", "in_trend_window")

changed <- inner_join(previous, current, by = "record_id",
                      suffix = c("_old", "_new")) |>
  select(record_id, title = title_new,
         all_of(paste0(watch_fields, "_old")),
         all_of(paste0(watch_fields, "_new")))

changes <- map(watch_fields, function(f) {
  old <- changed[[paste0(f, "_old")]]
  new <- changed[[paste0(f, "_new")]]
  differs <- coalesce(old, "") != coalesce(new, "")
  tibble(record_id = changed$record_id[differs], field = f,
         old = old[differs], new = new[differs])
}) |> list_rbind()

count_by <- function(df, var) {
  # A column added since the previous run is counted as "(not in previous run)"
  if (!var %in% names(df)) df[[var]] <- "(not in previous run)"
  df |> count(.data[[var]], name = "n") |> rename(group = 1)
}
side_by_side <- function(var) {
  full_join(count_by(previous, var), count_by(current, var),
            by = "group", suffix = c("_before", "_after")) |>
    mutate(across(starts_with("n_"), ~ coalesce(.x, 0L)),
           difference = n_after - n_before)
}

md_table <- function(df) {
  if (nrow(df) == 0) return("(none)\n")
  df <- mutate(df, across(everything(), ~ str_replace_all(coalesce(as.character(.x), ""),
                                                           "\\|", "/")))
  header <- paste0("| ", paste(names(df), collapse = " | "), " |")
  rule   <- paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|")
  rows   <- apply(df, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))
  paste(c(header, rule, rows, ""), collapse = "\n")
}

report <- c(
  "# Change report",
  "",
  paste("Run:", format(started, "%Y-%m-%d %H:%M"),
        "| duration:", round(as.numeric(difftime(Sys.time(), started, units = "mins")), 1), "min"),
  "",
  "## Raw downloads",
  "",
  md_table(raw_counts),
  paste("Health Canada pages fetched this run:", pages_after - pages_before),
  "",
  "## Notices in data/bike_recalls.csv",
  "",
  paste("Before:", nrow(previous), "| after:", nrow(current),
        "| added:", nrow(added), "| removed:", nrow(removed)),
  "",
  "### By source",
  "",
  md_table(side_by_side("source")),
  "### By case status",
  "",
  md_table(side_by_side("case_status")),
  "### By product form",
  "",
  md_table(side_by_side("product_form")),
  "### By hazard group",
  "",
  md_table(side_by_side("hazard_group")),
  "### By review status",
  "",
  md_table(side_by_side("review_status")),
  paste0("Notices waiting for review: ",
         sum(current$review_status == "auto-classified, not hand-reviewed"),
         " (listed in methods/review_queue.csv). To review, check each notice,",
         " add any corrections to methods/manual_overrides.csv, manual_links.csv,",
         " or classification_overrides.csv, add a row to methods/review_log.csv,",
         " and rerun the update before merging (see R/12_review_status.R)."),
  "",
  "## Added notices",
  "",
  md_table(added |>
             arrange(recall_date) |>
             select(record_id, source, recall_date, case_status, product_form,
                    hazard_group, linked_cpsc_id, title)),
  "## Removed notices",
  "",
  md_table(removed |> select(record_id, source, recall_date, case_status, title)),
  "## Changes to existing notices",
  "",
  md_table(changes),
  # Signal summary written by 13_signal_log.R
  if (file.exists("data-interim/signal_summary.md")) readLines("data-interim/signal_summary.md")
)

writeLines(report, report_path)

step(paste0("Done. Added ", nrow(added), ", removed ", nrow(removed),
            ", changed fields ", nrow(changes), "."))
step(paste("Report:", report_path))
