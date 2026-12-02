# R/stats_helpers.R
# Small statistical helpers used in the page text (Trends, E-bikes, Signals).
# Sourced by R/site_setup.R.

# Trend in annual counts: negative binomial regression of count on year,
# reported as a rate ratio per `per` years with a 95% CI. Falls back to
# quasi-Poisson if the negative binomial model does not converge (for example
# when the series has very little extra variation).
count_trend <- function(years, counts, per = 5) {
  d <- data.frame(n = counts, x = (years - min(years)) / per)
  fit <- tryCatch(suppressWarnings(MASS::glm.nb(n ~ x, data = d)), error = function(e) NULL)
  model <- "negative binomial"
  if (is.null(fit) || !isTRUE(fit$converged)) {
    fit <- glm(n ~ x, data = d, family = quasipoisson())
    model <- "quasi-Poisson"
  }
  s <- summary(fit)$coefficients["x", ]
  list(rr = exp(s[["Estimate"]]),
       lower = exp(s[["Estimate"]] - 1.96 * s[["Std. Error"]]),
       upper = exp(s[["Estimate"]] + 1.96 * s[["Std. Error"]]),
       model = model, per = per,
       from = min(years), to = max(years))
}

# Wilson score interval for one proportion
wilson <- function(x, n, z = 1.96) {
  p <- x / n
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half   <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  c(centre - half, centre + half)
}

# Difference between two proportions (p2 - p1) with Newcombe's hybrid score
# interval (method 10), which behaves well for small counts
prop_diff <- function(x1, n1, x2, n2) {
  p1 <- x1 / n1; p2 <- x2 / n2
  w1 <- wilson(x1, n1); w2 <- wilson(x2, n2)
  d  <- p2 - p1
  list(diff = d,
       lower = d - sqrt((p2 - w2[1])^2 + (w1[2] - p1)^2),
       upper = d + sqrt((w2[2] - p2)^2 + (p1 - w1[1])^2),
       p1 = p1, p2 = p2)
}

# Prevalence ratio (p1 / p0) with a 95% CI on the log scale
prev_ratio <- function(x1, n1, x0, n0) {
  pr <- (x1 / n1) / (x0 / n0)
  se <- sqrt(1 / x1 - 1 / n1 + 1 / x0 - 1 / n0)
  list(pr = pr, lower = exp(log(pr) - 1.96 * se), upper = exp(log(pr) + 1.96 * se))
}

# Formatting for the page text
f2 <- function(x) formatC(x, format = "f", digits = 2)
f1 <- function(x) formatC(x, format = "f", digits = 1)
is_sig <- function(lower, upper, null = 1) lower > null | upper < null
sig_word <- function(lower, upper, null = 1) {
  if (is_sig(lower, upper, null)) "statistically significant" else "not statistically significant"
}
pp <- function(x) paste0(if (x > 0) "+" else "", f1(100 * x))   # percentage points
