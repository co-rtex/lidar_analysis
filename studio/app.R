# LiDAR Research Studio -- R Shiny + bslib prototype.
#
# Start (from the repository root):
#   STUDIO_DATA_ROOT=studio/data Rscript -e 'shiny::runApp("studio", host = "127.0.0.1", port = 8787)'
#
# STUDIO_DATA_ROOT: one or more folders (":"-separated) searched for experiments laid out like
# Central's raw_mirror. Default: studio/data (synthetic + fixture only). Data are read-only.

# Defined globally because the sourced functions live in the global environment.
assign("STUDIO_DIR", normalizePath(Sys.getenv("STUDIO_DIR", if (file.exists("app.R")) "." else "studio")), envir = globalenv())
source(file.path(STUDIO_DIR, "R", "_source_all.R"))
studio_source(STUDIO_DIR)
for (f in sort(list.files(file.path(STUDIO_DIR, "modules"), pattern = "\\.R$", full.names = TRUE))) source(f)
load_analyses(file.path(STUDIO_DIR, "analyses"))

DATA_ROOTS <- strsplit(Sys.getenv("STUDIO_DATA_ROOT", file.path(STUDIO_DIR, "data")), ":", fixed = TRUE)[[1]]
EXPERIMENTS <- discover_experiments(DATA_ROOTS)
if (!length(EXPERIMENTS)) stop("No experiments found under: ", paste(DATA_ROOTS, collapse = ", "))
# Synthetic first, so the demo opens on the dataset with every feature populated.
EXPERIMENTS <- EXPERIMENTS[order(!grepl("SYNTHETIC_Alfalfa", EXPERIMENTS), EXPERIMENTS)]

shiny::shinyApp(studio_ui(EXPERIMENTS), studio_server(EXPERIMENTS))
