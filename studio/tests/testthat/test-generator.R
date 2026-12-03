test_that("synthetic generator is deterministic and matches the committed data", {
  env <- new.env(); sys.source(file.path(STUDIO_DIR, "data-raw", "make_synthetic.R"), envir = env)
  base <- yaml::read_yaml(file.path(REPO_DIR, "experiment_config.yaml"))
  dates <- c("2026_05_14", "2026_05_21", "2026_05_28", "2026_06_04", "2026_06_11", "2026_06_18")
  outs <- replicate(2, { d <- tempfile(); env$make_experiment(d, "SYNTHETIC_Alfalfa_2026", 8L, 20L, dates, base_config = base); d })
  hash_tree <- function(root) {
    f <- sort(list.files(root, recursive = TRUE))
    stats::setNames(vapply(file.path(root, f), function(p) digest::digest(file = p, algo = "sha256"), ""), f)
  }
  h1 <- hash_tree(file.path(outs[1], "SYNTHETIC_Alfalfa_2026")); h2 <- hash_tree(file.path(outs[2], "SYNTHETIC_Alfalfa_2026"))
  expect_identical(h1, h2)
  expect_identical(h1, hash_tree(SYN_DIR))
})
