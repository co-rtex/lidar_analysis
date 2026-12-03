# Run from the repository root:  Rscript studio/tests/testthat.R
studio_dir <- normalizePath(if (dir.exists("studio")) "studio" else "..")
Sys.setenv(STUDIO_DIR = studio_dir)
testthat::test_dir(file.path(studio_dir, "tests", "testthat"), reporter = testthat::ProgressReporter$new(show_praise = FALSE),
                   stop_on_failure = TRUE)
