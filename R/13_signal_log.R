# 13_signal_log.R
# Purpose: record the signal status of every series at each data update, so
# the site can show what is flagged now and how that has changed.
#
# Reads:  data/bike_recalls.csv
#         data/signal_log.csv          (earlier updates, if any)
# Writes: data/signal_log.csv          (this update's rows added)
#         data-interim/signal_summary.md  (changes since the previous update,
#                                          added to the change report)
#
# Each update adds one row per series for two periods: the last full year and
# the current year to date (the year of the latest notice). The method is in
# R/signal_detection.R and matches the Signals page exactly.
#
# The log is keyed on data_to, the date of the latest notice. Rerunning with
# the same data replaces that update's rows rather than adding duplicates.
#
# log_type is "live" for rows written by this script at an update, and
# "retrospective" for the month-end rows added once by
# R/signal_log_backfill.R (recomputed later, not recorded at the time).
#
# Caution: each live row reflects the data as published on that date. Regulators
# sometimes revise old notices, so rerunning the method later on newer data
# can give slightly different results for the same period.

library(dplyr)
library(readr)
library(stringr)
library(here)
source(here("R", "signal_detection.R"))

log_path     <- "data/signal_log.csv"
summary_path <- "data-interim/signal_summary.md"

baseline_years <- 5   # keep in step with signals.qmd
min_count      <- 3

recalls <- read_csv("data/bike_recalls.csv",
                    col_types = cols(linked_cpsc_id = col_character(), .default = col_guess()),
                    guess_max = 5000)

# ---------------------------------------------------------------------------
# 1. This update's status for every series
# ---------------------------------------------------------------------------
data_to  <- max(recalls$recall_date)
sig_year <- as.integer(format(data_to, "%Y"))

us     <- signal_us(recalls, data_to)
series <- signal_series(us)
assess <- signal_assess(signal_counts(us, series, data_to), sig_year,
                        baseline_years, min_count)

this_update <- assess |>
  filter(year >= sig_year - 1) |>
  transmute(
    data_to   = data_to,
    logged_on = Sys.Date(),
    log_type  = "live",
    group,
    series    = name,
    year,
    period    = label,
    observed,
    expected  = round(expected, 2),
    limit95,
    limit99,
    status
  )

# ---------------------------------------------------------------------------
# 2. Add to the log (replacing any earlier rows for the same data_to)
# ---------------------------------------------------------------------------
log_types <- cols(data_to = col_date(), logged_on = col_date(),
                  year = col_integer(), observed = col_integer(),
                  expected = col_double(), limit95 = col_integer(),
                  limit99 = col_integer(), .default = col_character())

old_log <- if (file.exists(log_path)) read_csv(log_path, col_types = log_types) else NULL
# Rows from before log_type existed were all live updates
if (!is.null(old_log)) {
  if (!"log_type" %in% names(old_log)) old_log$log_type <- NA_character_
  old_log <- mutate(old_log, log_type = coalesce(log_type, "live"))
}

previous_update <- if (!is.null(old_log)) {
  old_log |>
    filter(log_type == "live", data_to < !!data_to) |>
    filter(data_to == max(data_to))
} else {
  NULL
}

new_log <- bind_rows(
  if (!is.null(old_log)) filter(old_log, data_to != !!data_to),
  this_update
) |>
  arrange(desc(data_to), group, series, desc(year))

write_csv(new_log, log_path)

# ---------------------------------------------------------------------------
# 3. Summary of changes since the previous update
# ---------------------------------------------------------------------------
flag_line <- function(df) {
  if (nrow(df) == 0) return("- (none)")
  paste0("- ", df$series, ", ", df$period, ": ", df$status, " (", df$observed,
         " observed, ", formatC(df$expected, format = "f", digits = 1), " expected)")
}

flagged_now <- this_update |> filter(status != "Expected")

summary_lines <- c(
  "## Signals",
  "",
  paste0("US CPSC notices to ", format(data_to, "%d %B %Y"),
         ". Flagged series (Watch or Signal) for ", sig_year - 1, " and ",
         sig_year, " to date:"),
  "",
  flag_line(flagged_now),
  ""
)

if (!is.null(previous_update) && nrow(previous_update) > 0) {
  # Compare like with like: same series and same year
  compared <- full_join(
    previous_update |> select(series, year, status_before = status),
    this_update     |> select(series, year, period, observed, expected, status_after = status),
    by = c("series", "year")
  )
  newly <- compared |>
    filter(status_after != "Expected", coalesce(status_before, "Expected") != status_after) |>
    transmute(series, period, status = status_after, observed, expected)
  ended <- compared |>
    filter(status_before != "Expected", coalesce(status_after, "Expected") == "Expected")

  summary_lines <- c(
    summary_lines,
    paste0("Changes since the previous update (notices to ",
           format(max(previous_update$data_to), "%d %B %Y"), "):"),
    "",
    "New or changed flags:",
    "",
    flag_line(newly),
    "",
    "No longer flagged:",
    "",
    if (nrow(ended) == 0) "- (none)" else paste0("- ", ended$series, ", ", ended$year),
    ""
  )
} else {
  summary_lines <- c(summary_lines, "This is the first update in the signal log.", "")
}

writeLines(summary_lines, summary_path)

cat("\n========== SIGNAL LOG ==========\n")
cat("Data to:", format(data_to), "| rows this update:", nrow(this_update),
    "| updates in log:", n_distinct(new_log$data_to), "\n")
cat(summary_lines, sep = "\n")
