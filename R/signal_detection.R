# R/signal_detection.R
# Historical limits signal detection for US CPSC bicycle recall notices.
# Shared by the Signals page (signals.qmd) and the monthly signal log
# (R/13_signal_log.R), so both use exactly the same method.
#
# Method, in brief:
#   - Series: all notices, e-bike related, each hazard group, and each failed
#     part. US CPSC notices from 2000 only (one regulator, a consistent series,
#     and enough records for a baseline).
#   - Baseline: mean count in the previous `base_n` years.
#   - Limits: 95th and 99th percentiles of a Poisson distribution with that
#     mean. Above the 95th is Watch, above the 99th is Signal, and counts
#     below `min_n` are never flagged.
#   - The year of the data cut-off is incomplete, so it is compared
#     year-to-date with the same part of each baseline year.

library(dplyr)
library(purrr)
library(tibble)

haz_levels <- c("Fall or crash", "Fire or burn", "Laceration", "Other")

# US notices from 2000, with day of year for year-to-date comparisons.
# `as_of` limits the data to notices on or before that date (default: all).
signal_us <- function(recalls, as_of = max(recalls$recall_date)) {
  recalls |>
    filter(source == "US CPSC", recall_year >= 2000, recall_date <= as_of) |>
    mutate(doy = as.integer(format(recall_date, "%j")))
}

# The list of series: group and name
signal_series <- function(us) {
  comp_lv <- us |> count(failed_component, sort = TRUE) |> pull(failed_component)
  comp_lv <- c(setdiff(comp_lv, "Other or unclear"), "Other or unclear")
  bind_rows(
    tibble(group = "All", name = "All bicycle recalls"),
    tibble(group = "E-bikes", name = "E-bike related"),
    tibble(group = "Hazard", name = haz_levels),
    tibble(group = "Failed part", name = comp_lv)
  )
}

# Annual counts per series: full-year counts and counts up to the day of
# year of `as_of`, for every year from 2000 to the year of `as_of`
signal_counts <- function(us, series, as_of) {
  cut_doy <- as.integer(format(as_of, "%j"))
  yrs     <- 2000:as.integer(format(as_of, "%Y"))
  member  <- function(group, name) {
    switch(group,
           "All"         = rep(TRUE, nrow(us)),
           "E-bikes"     = us$is_ebike_related,
           "Hazard"      = us$hazard_group == name,
           "Failed part" = us$failed_component == name)
  }
  pmap_dfr(series, function(group, name) {
    m <- member(group, name)
    tibble(group, name, year = yrs,
           full = map_int(yrs, function(y) sum(m & us$recall_year == y)),
           ytd  = map_int(yrs, function(y) sum(m & us$recall_year == y & us$doy <= cut_doy)))
  })
}

# Compare each year with its baseline and assign Expected, Watch, or Signal.
# `current_year` is compared year-to-date; earlier years use full counts.
signal_assess <- function(counts, current_year, base_n = 5, min_n = 3) {
  counts |>
    group_by(group, name) |>
    arrange(year, .by_group = TRUE) |>
    mutate(
      base_full = map_dbl(year, function(y) mean(full[year >= y - base_n & year <= y - 1])),
      base_ytd  = map_dbl(year, function(y) mean(ytd[year >= y - base_n & year <= y - 1]))
    ) |>
    ungroup() |>
    filter(year >= 2000 + base_n) |>
    mutate(
      is_ytd   = year == current_year,
      observed = if_else(is_ytd, ytd, full),
      expected = if_else(is_ytd, base_ytd, base_full),
      limit95  = qpois(0.95, expected),
      limit99  = qpois(0.99, expected),
      status   = case_when(
        observed >= min_n & observed > limit99 ~ "Signal",
        observed >= min_n & observed > limit95 ~ "Watch",
        TRUE ~ "Expected"
      ),
      label = if_else(is_ytd, paste0(year, " to date"), as.character(year))
    )
}
