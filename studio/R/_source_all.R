# Source every non-reactive Studio function in a fixed order. Used by app.R, tests and benches.
studio_source <- function(studio_dir, envir = globalenv()) {
  files <- c("identity.R", "data_load.R", "traits.R", "stats.R", "qc.R", "config.R", "timecourse.R",
             "groundtruth.R", "filters.R", "export.R", "theme.R", "plots.R", "registry.R")
  for (f in files) sys.source(file.path(studio_dir, "R", f), envir = envir)
  invisible(TRUE)
}
