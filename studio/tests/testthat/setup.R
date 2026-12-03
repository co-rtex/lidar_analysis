STUDIO_DIR <- Sys.getenv("STUDIO_DIR", normalizePath(file.path("..", "..")))
assign("STUDIO_DIR", STUDIO_DIR, envir = globalenv())
source(file.path(STUDIO_DIR, "R", "_source_all.R"))
studio_source(STUDIO_DIR)
for (f in sort(list.files(file.path(STUDIO_DIR, "modules"), pattern = "\\.R$", full.names = TRUE))) source(f)
load_analyses(file.path(STUDIO_DIR, "analyses"))
REPO_DIR <- normalizePath(file.path(STUDIO_DIR, ".."))
SYN_DIR <- file.path(STUDIO_DIR, "data", "synthetic", "SYNTHETIC_Alfalfa_2026")
FIX_DIR <- file.path(STUDIO_DIR, "data", "fixture", "FIXTURE_Vetch_2026")

#' Minimal observation table for unit tests.
mk_obs <- function(target_id, side = "left", date = "2026_05_01", scan = "2&1_1_20_x", value = 1, plot = NULL,
                   experiment = "T") {
  n <- max(length(target_id), length(side), length(date), length(value))
  raw <- data.frame(experiment = experiment, date = rep_len(date, n), scan_name = rep_len(scan, n), scan_number = "",
                    plot = if (is.null(plot)) paste0("plant_", sub(".*_", "", rep_len(target_id, n))) else rep_len(plot, n),
                    side = rep_len(side, n), target_type = "plant", target_id = rep_len(target_id, n),
                    stringsAsFactors = FALSE)
  o <- prepare_observations(raw, NULL, NULL)
  o$height_m <- rep_len(value, n)
  o$points <- 100
  o
}
