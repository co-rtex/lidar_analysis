# Longitudinal summaries. The statistical unit is always stated:
#   * trends: unit = observation (each side of each plant on each date is one value); no
#     averaging across sides or duplicates happens.
#   * trajectories: one line per series (target + side). A line is drawn only between dates
#     where the series has exactly one finite value; dates with duplicates are shown as points.
#   * cohort: "same cohort" keeps units that have a finite value on every selected date.
#     unit = "series" (Studio default) or "target" (offline report: positionOf, sides pooled).

cohort_filter <- function(obs, dates, trait, unit = c("series", "target")) {
  unit <- match.arg(unit)
  key <- if (unit == "series") obs$.series_id else obs$.target_uid
  ok <- is.finite(obs[[trait]]) & obs$date %in% dates
  present <- tapply(obs$date[ok], key[ok], function(d) all(dates %in% d))
  keep <- names(present)[present %in% TRUE]
  obs[key %in% keep & obs$date %in% dates, , drop = FALSE]
}

trend_summary <- function(obs, dates, trait, by = NULL) {
  groups <- if (is.null(by) || by == "none") rep("All", nrow(obs)) else {
    g <- as.character(obs[[by]]); g[is.na(g)] <- "(not recorded)"; g }
  out <- list()
  for (gk in sort(unique(groups))) for (d in dates) {
    v <- obs[[trait]][obs$date == d & groups == gk]
    s <- trait_summary(v)
    out[[length(out) + 1]] <- data.frame(group = gk, date = d, n = s$n, mean = s$mean, sd = s$sd,
                                         se = if (s$n > 1) s$sd / sqrt(s$n) else NaN,
                                         median = s$median, q1 = s$q1, q3 = s$q3,
                                         n_missing = s$n_missing + s$n_nonfinite)
  }
  res <- do.call(rbind, out)
  res$.date <- as.Date(gsub("_", "-", res$date))
  res
}

#' Per-series status per date: "one value", "duplicate (n)", "missing value", "not observed".
series_coverage <- function(obs, dates, trait) {
  ser <- unique(obs$.series_id)
  grid <- expand.grid(.series_id = ser, date = dates, stringsAsFactors = FALSE)
  key <- paste(obs$.series_id, obs$date)
  n_rows <- table(key); n_fin <- table(key[is.finite(obs[[trait]])])
  gk <- paste(grid$.series_id, grid$date)
  nr <- as.integer(n_rows[gk]); nr[is.na(nr)] <- 0L
  nf <- as.integer(n_fin[gk]); nf[is.na(nf)] <- 0L
  grid$state <- ifelse(nr == 0, "not observed", ifelse(nr > 1, paste0("duplicate (", nr, ")"),
                ifelse(nf == 1, "one value", "missing value")))
  grid
}

#' Line segments for trajectories: only consecutive selected dates where both ends have
#' exactly one finite value. Gaps are never bridged.
trajectory_segments <- function(obs, dates, trait) {
  o <- obs[obs$date %in% dates & is.finite(obs[[trait]]), , drop = FALSE]
  cnt <- stats::ave(seq_len(nrow(o)), paste(o$.series_id, o$date), FUN = length)
  o <- o[cnt == 1, , drop = FALSE]
  o <- o[order(o$.series_id, o$date), , drop = FALSE]
  di <- match(o$date, dates)
  nxt <- c(o$.series_id[-1], NA) == o$.series_id & c(di[-1], NA) == di + 1
  nxt[is.na(nxt)] <- FALSE
  i <- which(nxt)
  data.frame(.series_id = o$.series_id[i], x = o$.date[i], xend = o$.date[i + 1],
             y = o[[trait]][i], yend = o[[trait]][i + 1], side = o$side[i],
             .target_uid = o$.target_uid[i], stringsAsFactors = FALSE)
}

#' Paired comparison between two dates by series. Ambiguous (duplicate) series are counted
#' and excluded, never averaged.
paired_dates <- function(obs, d1, d2, trait) {
  one <- function(d) {
    o <- obs[obs$date == d, , drop = FALSE]
    cnt <- table(o$.series_id)
    list(o = o[o$.series_id %in% names(cnt)[cnt == 1], , drop = FALSE], amb = names(cnt)[cnt > 1])
  }
  a <- one(d1); b <- one(d2)
  m <- merge(a$o[, c(".series_id", ".target_uid", ".target_label", "side", ".obs_id", trait)],
             b$o[, c(".series_id", ".obs_id", trait)], by = ".series_id", suffixes = c("_1", "_2"))
  names(m)[names(m) == paste0(trait, "_1")] <- "value_1"
  names(m)[names(m) == paste0(trait, "_2")] <- "value_2"
  fin <- is.finite(m$value_1) & is.finite(m$value_2)
  m$change <- m$value_2 - m$value_1
  pairs <- m[fin, , drop = FALSE]
  s <- trait_summary(pairs$change)
  list(pairs = pairs,
       counts = c(paired = nrow(pairs), nonfinite_in_pair = sum(!fin),
                  only_date1 = length(setdiff(a$o$.series_id, b$o$.series_id)),
                  only_date2 = length(setdiff(b$o$.series_id, a$o$.series_id)),
                  ambiguous_excluded = length(union(a$amb, b$amb))),
       change = s)
}
