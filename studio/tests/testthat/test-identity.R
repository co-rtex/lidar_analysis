test_that("both target_id formats parse; unparseable ids give NA", {
  p <- parse_target_id(c("2_plant_1", "2_1", "3_plot_7", "border", "x_plant_1"))
  expect_equal(p$row, c(2L, 2L, 3L, NA, NA)); expect_equal(p$position, c(1L, 1L, 7L, NA, NA))
  expect_equal(p$kind, c("plant", NA, "plot", NA, NA))
})
test_that("duplicates are kept, flagged and individually addressable", {
  o <- mk_obs(c("2_plant_1", "2_plant_1", "2_plant_2"), side = "left", value = c(1, 2, 3))
  expect_equal(nrow(o), 3)
  expect_equal(o$.dup_count, c(2L, 2L, 1L))
  expect_equal(length(unique(o$.obs_id)), 3)
  expect_match(o$.obs_id[2], "#2$")
})
test_that("two sides are two observations of one target, never merged", {
  o <- mk_obs("2_plant_1", side = c("left", "right"))
  expect_equal(nrow(o), 2); expect_equal(length(unique(o$.obs_id)), 2)
  expect_equal(length(unique(o$.target_uid)), 1); expect_equal(length(unique(o$.series_id)), 2)
  expect_true(all(o$.dup_count == 1))
})
test_that("plot key join: duplicated key target_id leaves rows unmapped and flagged", {
  o <- mk_obs(c("1_plant_1", "1_plant_2", "9_plant_9"))
  key <- data.frame(target_id = c("1_plant_1", "1_plant_2", "1_plant_2"), breeder_id = c("A", "B", "C"),
                    breeder_row = "1", breeder_range = c("1", "2", "2"))
  j <- join_plot_key(o, key)
  expect_equal(j$.mapped, c(TRUE, FALSE, FALSE)); expect_equal(j$.key_conflict, c(FALSE, TRUE, FALSE))
  expect_equal(j$breeder_id, c("A", NA, NA))
})
