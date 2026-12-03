gt_fixture <- function(rows, date = "2026_05_01") {
  df <- as.data.frame(rows, stringsAsFactors = FALSE); df$.gt_row <- seq_len(nrow(df))
  list(file = paste0("gt_", date, ".csv"), date = date, rows = df, traits = "height_cm",
       headers = setdiff(names(df), ".gt_row"), sha256 = "x")
}
key <- data.frame(target_id = c("1_plant_1", "1_plant_2", "1_plant_3"), breeder_id = c("A", "B", "C"),
                  breeder_row = c("101", "101", "101"), breeder_range = c("5", "6", "7"))
obs <- join_plot_key(mk_obs(c("1_plant_1", "1_plant_1", "1_plant_2", "1_plant_3"),
                            side = c("left", "right", "left", "left"), value = c(.5, .52, .6, NA)), key)
cols <- list(id = "breeder_id", row = "breeder_row", col = "breeder_range")

test_that("ambiguous reference records are excluded and listed, not resolved", {
  g <- gt_fixture(list(breeder_id = c("A", "B", "B", "Z", "C"), breeder_row = "101",
                       breeder_range = c("5", "6", "6", "9", "7"), height_cm = c("50", "60", "61", "1", "70")))
  a <- gt_associate(g, obs, key, "breeder", "height_cm", "height_m", cols)
  expect_equal(a$gt_status$status, c("matched", "ambiguous_gt", "ambiguous_gt", "unmatched_gt (no key mapping)", "matched"))
  # A pairs with both sides; C has a missing LiDAR value
  expect_equal(nrow(a$pairs), 2); expect_equal(sort(a$pairs$side), c("left", "right"))
  expect_equal(a$counts[["lidar_missing_value"]], 1)
  expect_equal(a$lidar_unmatched$reason, "ground truth ambiguous for this target")
  f <- gt_fits(a$pairs); expect_equal(f$scope, c("pooled (report)", "side left", "side right"))
})
test_that("all three association modes find the same targets on consistent data", {
  g <- gt_fixture(list(breeder_id = c("A", "B"), breeder_row = c("101", "101"), breeder_range = c("5", "6"),
                       lidar_row = c("1", "1"), lidar_position = c("1", "2"), height_cm = c("50", "60")))
  for (m in c("breeder", "breeder_coords")) {
    expect_equal(gt_target_ids(g$rows, m, key, obs, cols), c("1_plant_1", "1_plant_2"))
  }
  expect_equal(gt_target_ids(g$rows, "lidar_coords", key, obs, list(row = "lidar_row", col = "lidar_position")),
               c("1_plant_1", "1_plant_2"))
})
test_that("different collection dates are blocked unless opted in", {
  g <- gt_fixture(list(breeder_id = "A", breeder_row = "101", breeder_range = "5", height_cm = "50"), date = "2026_05_09")
  a <- gt_associate(g, obs, key, "breeder", "height_cm", "height_m", cols)
  expect_true(a$blocked); expect_equal(nrow(a$pairs), 0); expect_match(a$message, "8 days")
  b <- gt_associate(g, obs, key, "breeder", "height_cm", "height_m", cols, allow_date_mismatch = TRUE)
  expect_false(b$blocked); expect_equal(nrow(b$pairs), 2); expect_equal(b$gap_days, 8L)
})
test_that("synthetic ground truth: injected ambiguity and unmatched ids are surfaced", {
  e <- load_experiment(SYN_DIR); g <- e$groundtruth[[1]]
  a <- gt_associate(g, e$obs[e$obs$date == g$date, ], e$plot_key, "breeder", "height_cm", "height_m", gt_default_cols(g))
  expect_equal(a$counts[["gt_ambiguous"]], 4); expect_equal(a$counts[["gt_unmatched"]], 3)
  expect_equal(a$counts[["gt_missing_value"]], 1)
})
