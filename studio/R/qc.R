# Quality control: coverage, duplicates, paired-pass balance, outlier flags.
# Flags are descriptive. Nothing here removes or edits an observation.

#' Port of JS expectedCoverage() for one date's rows, plus a Studio-specific split of
#' "repeated target_id" into (a) the expected two sides and (b) true identity duplicates.
coverage_summary <- function(obs_date, plot_key) {
  has_key <- !is.null(plot_key) && nrow(plot_key) > 0
  tid <- as.character(obs_date$target_id); tid <- tid[nzchar(tid)]
  actual <- table(tid)
  expected <- if (has_key) unique(plot_key$target_id[nzchar(plot_key$target_id)]) else character()
  missing <- if (has_key) setdiff(expected, names(actual)) else character()
  repeated <- names(actual)[actual > 1 & (!has_key | names(actual) %in% expected)]
  list(has_key = has_key, expected = length(expected),
       observed = if (has_key) sum(names(actual) %in% expected) else length(actual),
       missing = missing,
       repeated_target_ids = data.frame(target_id = repeated, n = as.integer(actual[repeated]),
                                        stringsAsFactors = FALSE),
       identity_duplicates = obs_date[obs_date$.dup_count > 1,
                                      c(".obs_id", "target_id", "side", "scan_name"), drop = FALSE],
       extra = if (has_key) setdiff(names(actual), expected) else character())
}

#' Coverage per date as one table.
coverage_by_date <- function(obs, plot_key, dates) {
  do.call(rbind, lapply(dates, function(d) {
    o <- obs[obs$date == d, , drop = FALSE]
    c <- coverage_summary(o, plot_key)
    data.frame(date = d, observations = nrow(o),
               expected_targets = if (c$has_key) c$expected else NA_integer_,
               observed_targets = c$observed,
               missing_targets = if (c$has_key) length(c$missing) else NA_integer_,
               unmapped_targets = length(c$extra),
               targets_with_two_sides = sum(table(unique(o[, c(".target_uid", "side")])$.target_uid) >= 2),
               identity_duplicate_rows = nrow(c$identity_duplicates),
               passes = length(unique(o$scan_name)), stringsAsFactors = FALSE)
  }))
}

#' Port of JS pointBalance().
point_balance <- function(rows) {
  side <- tolower(trimws(as.character(rows$side)))
  n <- rows$points
  ok <- side %in% c("left", "right") & is.finite(n) & n >= 0
  left <- sum(n[ok & side == "left"]); right <- sum(n[ok & side == "right"])
  hi <- max(left, right); lo <- min(left, right)
  list(left = left, right = right, positions_left = sum(ok & side == "left"),
       positions_right = sum(ok & side == "right"), ratio = if (lo > 0) lo / hi else NaN,
       smaller = if (lo == 0 || left == right) "—" else if (left < right) "Left" else "Right")
}

#' Port of JS pairedPassCoverage(): balance per pass (scan_name), mapped rows only, and the
#' "shared positions" variant (positions seen from both sides in that pass). Vectorised;
#' tests/testthat/test-qc-timecourse.R checks it against a direct loop over point_balance().
paired_pass_balance <- function(obs_date) {
  d <- obs_date[obs_date$.mapped & nzchar(trimws(obs_date$scan_name)), , drop = FALSE]
  if (!nrow(d)) return(list(passes = data.frame(), stats = trait_summary(numeric()),
                            shared_stats = trait_summary(numeric())))
  side <- tolower(trimws(as.character(d$side)))
  ok <- side %in% c("left", "right") & is.finite(d$points) & d$points >= 0
  pts <- ifelse(ok, d$points, 0)
  scans <- sort(unique(d$scan_name))
  sum_by <- function(v, s, g) { x <- tapply(v[side == s], factor(g[side == s], levels = unique(g)), sum); x[is.na(x)] <- 0; x }
  left <- sum_by(pts, "left", d$scan_name)[scans]; right <- sum_by(pts, "right", d$scan_name)[scans]
  nleft <- sum_by(as.numeric(ok), "left", d$scan_name)[scans]; nright <- sum_by(as.numeric(ok), "right", d$scan_name)[scans]
  ratio_of <- function(l, r) { lo <- pmin(l, r); ifelse(lo > 0, lo / pmax(l, r), NaN) }
  smaller <- ifelse(pmin(left, right) == 0 | left == right, "\u2014", ifelse(left < right, "Left", "Right"))
  # shared positions: scan x position with a positive total on both sides
  hp <- !is.na(d$.position)
  sp <- paste(d$scan_name, d$.position)[hp]
  sp_levels <- unique(sp)
  pl <- tapply(ifelse(side[hp] == "left", pts[hp], 0), factor(sp, sp_levels), sum)
  pr <- tapply(ifelse(side[hp] == "right", pts[hp], 0), factor(sp, sp_levels), sum)
  shared <- pmin(pl, pr) > 0
  sp_scan <- d$scan_name[hp][match(sp_levels, sp)]
  shl <- tapply(ifelse(shared, pl, 0), factor(sp_scan, scans), sum); shr <- tapply(ifelse(shared, pr, 0), factor(sp_scan, scans), sum)
  nsh <- tapply(as.integer(shared), factor(sp_scan, scans), sum)
  shl[is.na(shl)] <- 0; shr[is.na(shr)] <- 0; nsh[is.na(nsh)] <- 0L
  passes <- data.frame(scan_name = scans, left_points = as.numeric(left), right_points = as.numeric(right),
                       left_windows = as.integer(nleft), right_windows = as.integer(nright),
                       ratio = as.numeric(ratio_of(left, right)), smaller_side = as.character(smaller),
                       shared_positions = as.integer(nsh), shared_ratio = as.numeric(ratio_of(shl, shr)),
                       stringsAsFactors = FALSE)
  ord <- order(ifelse(is.finite(passes$ratio), passes$ratio, Inf), passes$scan_name)
  passes <- passes[ord, , drop = FALSE]; rownames(passes) <- NULL
  list(passes = passes, stats = trait_summary(passes$ratio), shared_stats = trait_summary(passes$shared_ratio))
}

#' Per-observation QC flags for one trait. Outlier fences are per date (as in the report).
#' Returns obs with columns .qc_value_state, .qc_outlier, .qc_status.
qc_flags <- function(obs, trait) {
  v <- obs[[trait]]
  state <- ifelse(is.nan(v) | is.infinite(v), "non-finite", ifelse(is.na(v), "missing value", "finite"))
  out <- tukey_flags(v, obs$date)
  status <- ifelse(obs$.dup_count > 1, "duplicate key",
            ifelse(state != "finite", state,
            ifelse(out != "", paste("outlier", out), ifelse(!obs$.mapped, "unmapped", "ok"))))
  obs$.qc_value_state <- state
  obs$.qc_outlier <- out
  obs$.qc_status <- status
  obs
}

QC_STATUS_LEVELS <- c("ok", "outlier low", "outlier high", "missing value", "non-finite",
                      "duplicate key", "unmapped")
