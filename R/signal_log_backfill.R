# R/signal_log_backfill.R
# Purpose: one-off. Add retrospective month-end rows to data/signal_log.csv,
# so the Signals page has a flag history from before live updates began.
#
# Reads:  data/bike_recalls.csv, data/signal_log.csv
# Writes: data/signal_log.csv (rows with log_type "retrospective")
#
# For each month end from `first_month` up to the first live update, the
# signal method in R/signal_detection.R is run on the notices dated on or
# before that day, exactly as the monthly update would have done.
#
# These rows are recomputed from the current data, not recorded at the time.
# They can differ from what a live system would have shown: regulators
# sometimes revise old notices, Health Canada pages were fetched later, and
# the case definition and classification rules (v1.3) were written after
# most of these dates. The Signals page labels them as retrospective.
#
# Rerunning replaces the earlier retrospective rows. Live rows are never
# changed.

library(dplyr)
library(readr)
library(here)
source(here("R", "signal_detection.R"))

log_path       <- "data/signal_log.csv"
first_month    <- as.Date("2024-01-01")
baseline_years <- 5   # keep in step with signals.qmd and 13_signal_log.R
min_count      <- 3

recalls <- read_csv("data/bike_recalls.csv",
                    col_types = cols(linked_cpsc_id = col_character(), .default = col_guess()),
                    guess_max = 5000)

log_types <- cols(data_to = col_date(), logged_on = col_date(),
                  year = col_integer(), observed = col_integer(),
                  expected = col_double(), limit95 = col_integer(),
                  limit99 = col_integer(), .default = col_character())
old_log <- read_csv(log_path, col_types = log_types)
if (!"log_type" %in% names(old_log)) old_log$log_type <- NA_character_
live <- old_log |>
  mutate(log_type = coalesce(log_type, "live")) |>
  filter(log_type == "live")

# Month ends from first_month to the month before the first live update
first_live <- min(live$data_to)
month_starts <- seq(first_month, first_live, by = "month")
month_ends   <- month_starts[-1] - 1
month_ends   <- month_ends[month_ends < first_live]

one_month <- function(as_of) {
  us     <- signal_us(recalls, as_of)
  series <- signal_series(us)
  yr     <- as.integer(format(as_of, "%Y"))
  signal_assess(signal_counts(us, series, as_of), yr, baseline_years, min_count) |>
    filter(year >= yr - 1) |>
    transmute(data_to = as_of, logged_on = Sys.Date(), log_type = "retrospective",
              group, series = name, year, period = label, observed,
              expected = round(expected, 2), limit95, limit99, status)
}

retro <- lapply(month_ends, one_month) |> bind_rows()

new_log <- bind_rows(live, retro) |>
  select(data_to, logged_on, log_type, group, series, year, period,
         observed, expected, limit95, limit99, status) |>
  arrange(desc(data_to), group, series, desc(year))

write_csv(new_log, log_path)

cat("Retrospective month ends:", length(month_ends),
    "from", format(min(month_ends)), "to", format(max(month_ends)), "\n")
cat("Rows: live", nrow(live), "| retrospective", nrow(retro), "\n")
cat("\nFlags by month (year to date only):\n")
retro |>
  filter(status != "Expected", year == as.integer(format(data_to, "%Y"))) |>
  count(data_to, status) |>
  print(n = 60)
