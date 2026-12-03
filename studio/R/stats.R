# Research statistics. Pure functions, no Shiny.
#
# These are R ports of the JavaScript in lidar_results/within_day_template.html and
# time_course_template.html. tests/testthat/test-js-agreement.R runs the original JS in Node
# and checks agreement, so the offline reports and the Studio give the same numbers.

finite_only <- function(x) x[is.finite(x)]

#' Port of JS calc(): type-7 quantiles, sample SD, CV = 100*SD/|mean|, Tukey 1.5*IQR fences.
#' Also counts missing (NA) and non-finite (NaN/Inf) values, which JS silently drops.
trait_summary <- function(x) {
  n_missing <- sum(is.na(x) & !is.nan(x))
  n_nonfinite <- sum(is.nan(x) | is.infinite(x))
  a <- sort(finite_only(x))
  n <- length(a)
  if (!n) {
    return(data.frame(n = 0L, n_missing = n_missing, n_nonfinite = n_nonfinite, mean = NaN,
                      median = NaN, sd = NaN, min = NaN, max = NaN, q1 = NaN, q3 = NaN,
                      cv = NaN, low = NaN, high = NaN))
  }
  m <- sum(a) / n
  s <- if (n > 1) sqrt(sum((a - m)^2) / (n - 1)) else NaN
  q <- stats::quantile(a, c(0.25, 0.5, 0.75), type = 7, names = FALSE)
  data.frame(n = n, n_missing = n_missing, n_nonfinite = n_nonfinite, mean = m, median = q[2],
             sd = s, min = a[1], max = a[n], q1 = q[1], q3 = q[3],
             cv = if (m != 0) 100 * s / abs(m) else NaN,
             low = q[1] - 1.5 * (q[3] - q[1]), high = q[3] + 1.5 * (q[3] - q[1]))
}

#' Summaries per group. `by` is a column name or NULL.
summarise_trait <- function(obs, trait, by = NULL) {
  if (is.null(by) || identical(by, "none")) {
    return(cbind(group = "All", trait_summary(obs[[trait]])))
  }
  g <- as.character(obs[[by]]); g[is.na(g)] <- "(not recorded)"
  parts <- lapply(sort(unique(g)), function(k) cbind(group = k, trait_summary(obs[[trait]][g == k])))
  do.call(rbind, parts)
}

#' Tukey outlier flags computed within each group (default: date), matching the existing
#' report, which computes fences per date and trait. Returns "low", "high" or "".
#' Flags never remove anything.
tukey_flags <- function(x, group = rep("all", length(x))) {
  out <- character(length(x))
  for (g in unique(group)) {
    idx <- which(group == g)
    s <- trait_summary(x[idx])
    if (s$n < 4 || !is.finite(s$low)) next
    v <- x[idx]
    out[idx][is.finite(v) & v < s$low] <- "low"
    out[idx][is.finite(v) & v > s$high] <- "high"
  }
  out
}

#' Port of JS pairCorrelation() (one-pass sums, n >= 3, variance guard 1e-14, clamped).
pair_correlation <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  a <- x[ok]; b <- y[ok]; n <- length(a)
  if (!n) return(list(r = NaN, n = 0L))
  sx <- sum(a); sy <- sum(b); sxx <- sum(a * a); syy <- sum(b * b); sxy <- sum(a * b)
  vx <- sxx - sx * sx / n; vy <- syy - sy * sy / n
  r <- if (n >= 3 && vx > 1e-14 && vy > 1e-14) (sxy - sx * sy / n) / sqrt(vx * vy) else NaN
  list(r = if (is.finite(r)) max(-1, min(1, r)) else NaN, n = n)
}

#' Port of JS regression() (within_day_template.html L457): OLS y ~ x, two-pass.
ols_fit <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  a <- x[ok]; b <- y[ok]; n <- length(a)
  bad <- list(n = n, r = NaN, r2 = NaN, slope = NaN, intercept = NaN)
  if (n < 3) return(bad)
  mx <- sum(a) / n; my <- sum(b) / n
  sxx <- sum((a - mx)^2); syy <- sum((b - my)^2); sxy <- sum((a - mx) * (b - my))
  if (!(sxx > 0 && syy > 0)) return(bad)
  r <- sxy / sqrt(sxx * syy)
  list(n = n, r = r, r2 = r * r, slope = sxy / sxx, intercept = my - sxy / sxx * mx)
}

#' Residuals y - (intercept + slope * x) for a fit from ols_fit().
ols_residuals <- function(fit, x, y) y - (fit$intercept + fit$slope * x)

#' Pairwise correlation matrix (r and n) using pair_correlation().
correlation_matrix <- function(obs, traits) {
  k <- length(traits)
  r <- matrix(NA_real_, k, k, dimnames = list(traits, traits)); n <- r
  for (i in seq_len(k)) for (j in seq_len(k)) {
    pc <- pair_correlation(obs[[traits[i]]], obs[[traits[j]]])
    r[i, j] <- pc$r; n[i, j] <- pc$n
  }
  list(r = r, n = n)
}
