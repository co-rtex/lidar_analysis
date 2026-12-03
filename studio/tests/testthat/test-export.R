test_that("filtered CSV export reproduces source values exactly and carries provenance", {
  e <- load_experiment(SYN_DIR)
  f <- list(dates = "2026_05_21", rows = c(2, 4), sides = "right", treatments = NULL, genotypes = NULL, mapped = "all")
  sub <- apply_filters(e$obs, f)
  expect_true(all(sub$date == "2026_05_21" & sub$side == "right" & sub$.row >= 2 & sub$.row <= 4))
  path <- tempfile(fileext = ".csv")
  write_studio_csv(export_observations(sub, e, describe_filters(f)), path)
  back <- read_csv_text(path)
  expect_equal(nrow(back), nrow(sub))
  expect_true(all(back$data_origin == "synthetic")); expect_true(all(grepl("SYNTHETIC", back$dataset_label)))
  expect_true(all(back$studio_filter == describe_filters(f)))
  src <- read_csv_text(file.path(SYN_DIR, "2026_05_21", "results.csv"))
  src$key <- identity_key(src)
  m <- match(back$studio_obs_id, ifelse(duplicated(src$key), paste0(src$key, "#2"), src$key))
  expect_false(anyNA(m))
  for (col in c("height_m", "pai_m2_m2", "z_pai_m2_m2", "points", "mta_qc_pass", "scan_name", "target_id")) {
    a <- back[[col]]; b <- src[[col]][m]
    num <- suppressWarnings(!is.na(as.numeric(b)))
    expect_equal(parse_numeric(a[num]), parse_numeric(b[num]), info = col)
    expect_equal(a[!num], b[!num], info = col)
  }
})
test_that("non-finite values survive export distinctly", {
  e <- load_experiment(SYN_DIR)
  sub <- e$obs[is.infinite(e$obs$pai_m2_m2) | is.na(e$obs$height_m), ]
  path <- tempfile(fileext = ".csv")
  write_studio_csv(export_observations(sub, e, "test"), path)
  back <- read_csv_text(path)
  expect_true("inf" %in% back$pai_m2_m2); expect_true("" %in% back$height_m)
})
