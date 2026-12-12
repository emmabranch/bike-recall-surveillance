# 12_review_status.R
# Purpose: mark which notices have been through review and list those that
# have not. Runs after 06 and before 10 (10 documents the new column).
#
# Reads:  data/bike_recalls.csv          (from 06)
#         methods/baseline_records.csv   (the notices in the v1.3 release,
#                                         with their classification at release)
#         methods/review_log.csv         (notices checked by hand since release)
# Writes: data/bike_recalls.csv          (adds review_status)
#         methods/review_queue.csv       (notices waiting for review)
#
# review_status values:
#   "v1.3 release"   In the v1.3 release, classified by the rules whose
#                    accuracy was estimated in the validation samples, and
#                    unchanged since.
#   "reviewed"       Listed in methods/review_log.csv.
#   "auto-classified, not hand-reviewed"
#                    Added after the release, or a release notice whose
#                    classification has since changed (for example because
#                    the regulator revised the notice text), and not yet in
#                    the review log.
#
# How to review a queued notice:
#   1. Read the notice at its URL and check the classification.
#   2. If it is not a case, add it to methods/manual_overrides.csv.
#      If it should link to a CPSC notice, add it to methods/manual_links.csv.
#      If its product form, e-bike flag, failed part, or hazard is wrong, add
#      one row per field to methods/classification_overrides.csv (see 06).
#   3. Add a row to methods/review_log.csv: record_id, reviewed_on
#      (YYYY-MM-DD), outcome (accepted, corrected, or excluded), and a note.
#   4. Rerun the update. The notice leaves the queue.
#
# A notice counts as reviewed once it has any review log entry. If its
# classification changes later, the monthly change report from run_update.R
# lists the change, so it can be checked again then.

library(dplyr)
library(readr)
library(stringr)
library(purrr)
library(tibble)

recalls  <- read_csv("data/bike_recalls.csv",
                     col_types = cols(linked_cpsc_id = col_character(),
                                      .default = col_guess()),
                     guess_max = 5000)
baseline <- read_csv("methods/baseline_records.csv",
                     col_types = cols(.default = col_character()))
review_log <- read_csv("methods/review_log.csv",
                       col_types = cols(reviewed_on = col_date(),
                                        .default = col_character()))

# Fields compared with the release. A difference in any of these sends a
# release notice back to the queue.
compare_fields <- c("event_id", "case_status", "product_form",
                    "is_ebike_related", "failed_component", "hazard_group")

# Keep the most recent review of each notice
last_review <- review_log |>
  filter(!is.na(record_id), record_id != "") |>
  group_by(record_id) |>
  slice_max(reviewed_on, n = 1, with_ties = FALSE) |>
  ungroup()

# Which release notices have a classification that differs from the release?
current_chr <- recalls |>
  select(record_id, all_of(compare_fields)) |>
  mutate(across(everything(), as.character))

paired <- inner_join(current_chr, baseline, by = "record_id",
                     suffix = c("_now", "_release"))

# One TRUE/FALSE column per field, then the names of the fields that differ
differs <- map(compare_fields, function(f) {
  coalesce(paired[[paste0(f, "_now")]], "") != coalesce(paired[[paste0(f, "_release")]], "")
})
names(differs) <- compare_fields

changed_ids <- tibble(
  record_id = paired$record_id,
  changed_fields = map_chr(seq_len(nrow(paired)), function(i) {
    paste(compare_fields[map_lgl(differs, ~ .x[i])], collapse = "; ")
  })
) |>
  filter(changed_fields != "")

recalls <- recalls |>
  left_join(changed_ids, by = "record_id") |>
  mutate(
    in_release = record_id %in% baseline$record_id,
    reviewed   = record_id %in% last_review$record_id,
    review_status = case_when(
      reviewed                             ~ "reviewed",
      in_release & is.na(changed_fields)   ~ "v1.3 release",
      TRUE                                 ~ "auto-classified, not hand-reviewed"
    ),
    queue_reason = case_when(
      review_status != "auto-classified, not hand-reviewed" ~ NA_character_,
      !in_release ~ "added after release",
      TRUE        ~ paste("changed since release:", changed_fields)
    )
  )

# ---------------------------------------------------------------------------
# Review queue
# ---------------------------------------------------------------------------
queue <- recalls |>
  filter(review_status == "auto-classified, not hand-reviewed") |>
  arrange(recall_date, record_id) |>
  select(record_id, recall_date, source, queue_reason, case_status, case_reason,
         product_form, is_ebike_related, failed_component, hazard_group,
         linked_cpsc_id, title, url)

write_csv(queue, "methods/review_queue.csv", na = "")

# ---------------------------------------------------------------------------
# Public dataset: add review_status after case_reason
# ---------------------------------------------------------------------------
recalls |>
  select(-changed_fields, -in_release, -reviewed, -queue_reason) |>
  relocate(review_status, .after = case_reason) |>
  write_csv("data/bike_recalls.csv")

# ---------------------------------------------------------------------------
# Report
# ---------------------------------------------------------------------------
cat("\n========== REVIEW STATUS ==========\n")
print(count(recalls, review_status))

stale_log <- setdiff(last_review$record_id, recalls$record_id)
if (length(stale_log) > 0) {
  cat("\nReview log entries for notices no longer in the dataset",
      "(for example excluded by override):", paste(stale_log, collapse = ", "), "\n")
}

cat("\nReview queue:", nrow(queue), "notices written to methods/review_queue.csv\n")
if (nrow(queue) > 0) {
  queue |>
    transmute(line = paste0(record_id, " | ", queue_reason, " | ", str_trunc(title, 70))) |>
    pull(line) |>
    cat(sep = "\n")
}
