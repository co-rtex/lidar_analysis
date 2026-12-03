test_that("coverage separates expected sides from identity duplicates", {
  o <- mk_obs(c("1_plant_1", "1_plant_1", "1_plant_2", "1_plant_2"), side = c("left", "right", "left", "left"))
  key <- data.frame(target_id = c("1_plant_1", "1_plant_2", "1_plant_3"), breeder_id = c("A", "B", "C"))
  c <- coverage_summary(o, key)
  expect_equal(c$expected, 3); expect_equal(c$observed, 2); expect_equal(c$missing, "1_plant_3")
  expect_equal(nrow(c$identity_duplicates), 2)    # only the true duplicate (same side, same pass)
  expect_equal(nrow(c$repeated_target_ids), 2)    # JS-style "repeated target_id" count (includes two sides)
})
test_that("point_balance matches the report rule", {
  rows <- data.frame(side = c("left", "right", "left", "right"), points = c(100, 80, 50, NA))
  b <- point_balance(rows)
  expect_equal(b$left, 150); expect_equal(b$right, 80); expect_equal(b$ratio, 80 / 150); expect_equal(b$smaller, "Right")
  expect_true(is.nan(point_balance(data.frame(side = "left", points = 10))$ratio))
})
test_that("qc_flags label but never remove", {
  o <- mk_obs(paste0("1_plant_", 1:8), value = c(1, 1.1, .9, 1, 1.05, .95, NaN, 9))
  q <- qc_flags(o, "height_m")
  expect_equal(nrow(q), 8)
  expect_equal(q$.qc_status[7], "non-finite"); expect_equal(q$.qc_status[8], "outlier high")
})
test_that("trajectories never bridge a missing date and skip duplicated dates", {
  d <- c("2026_05_01", "2026_05_02", "2026_05_03", "2026_05_04")
  o <- rbind(mk_obs("1_plant_1", date = d[1], value = 1), mk_obs("1_plant_1", date = d[2], value = 2),
             mk_obs("1_plant_1", date = d[4], value = 4))
  o$.date <- as.Date(gsub("_", "-", o$date))
  seg <- trajectory_segments(o, d, "height_m")
  expect_equal(nrow(seg), 1); expect_equal(seg$y, 1); expect_equal(seg$yend, 2)
  dup <- rbind(o, mk_obs("1_plant_1", date = d[2], value = 2.5, scan = "other"))
  dup$.date <- as.Date(gsub("_", "-", dup$date))
  dup <- add_identity(dup[, setdiff(names(dup), c(".identity_key", ".dup_count", ".obs_id"))])
  expect_equal(nrow(trajectory_segments(dup, d, "height_m")), 0)
  cov <- series_coverage(dup, d, "height_m")
  expect_equal(cov$state, c("one value", "duplicate (2)", "not observed", "one value"))
})
test_that("paired_dates pairs by series, excludes and counts ambiguous series", {
  o <- rbind(mk_obs(c("1_plant_1", "1_plant_2"), side = "left", date = "2026_05_01", value = c(1, 2)),
             mk_obs(c("1_plant_1", "1_plant_2"), side = "left", date = "2026_05_02", value = c(1.5, 3)),
             mk_obs("1_plant_2", side = "left", date = "2026_05_02", value = 9, scan = "dup"),
             mk_obs("1_plant_1", side = "right", date = "2026_05_02", value = 7))
  p <- paired_dates(o, "2026_05_01", "2026_05_02", "height_m")
  expect_equal(p$counts[["paired"]], 1); expect_equal(p$counts[["ambiguous_excluded"]], 1)
  expect_equal(p$counts[["only_date2"]], 1); expect_equal(p$pairs$change, 0.5)
})
test_that("cohort_filter: series vs target unit", {
  d <- c("2026_05_01", "2026_05_02")
  o <- rbind(mk_obs("1_plant_1", side = "left", date = d[1]), mk_obs("1_plant_1", side = "right", date = d[2]))
  expect_equal(nrow(cohort_filter(o, d, "height_m", "series")), 0)
  expect_equal(nrow(cohort_filter(o, d, "height_m", "target")), 2)
})

# Direct port of the JS loop (pairedPassCoverage), kept here as the reference for the vectorised version.
paired_pass_reference <- function(obs_date) {
  d <- obs_date[obs_date$.mapped & nzchar(trimws(obs_date$scan_name)), , drop = FALSE]
  do.call(rbind, lapply(split(d, d$scan_name), function(rows) {
    bal <- point_balance(rows)
    pos <- split(rows[!is.na(rows$.position), , drop = FALSE], rows$.position[!is.na(rows$.position)])
    shared <- Filter(function(rr) is.finite(point_balance(rr)$ratio), pos)
    sb <- point_balance(if (length(shared)) do.call(rbind, shared) else rows[0, , drop = FALSE])
    data.frame(scan_name = rows$scan_name[1], left_points = bal$left, right_points = bal$right,
               left_windows = bal$positions_left, right_windows = bal$positions_right, ratio = bal$ratio,
               smaller_side = bal$smaller, shared_positions = length(shared), shared_ratio = sb$ratio)
  }))
}
test_that("vectorised paired_pass_balance equals the JS-style loop on every synthetic date", {
  e <- load_experiment(SYN_DIR)
  for (d in e$dates$date) {
    od <- e$obs[e$obs$date == d, ]
    od$points[sample(nrow(od), 3)] <- c(NA, -1, NaN)   # invalid point counts must be ignored identically
    v <- paired_pass_balance(od)$passes
    r <- paired_pass_reference(od); r <- r[match(v$scan_name, r$scan_name), ]; rownames(r) <- NULL
    expect_equal(v, r, info = d)
  }
})
test_that("occurrence_counts equals ave()", {
  k <- c("a", "b", "a", "c", "a", "b")
  oc <- occurrence_counts(k)
  expect_equal(oc$count, stats::ave(seq_along(k), k, FUN = length))
  expect_equal(oc$occurrence, stats::ave(seq_along(k), k, FUN = seq_along))
})
