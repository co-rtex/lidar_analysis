# Visual system. Colours are assigned by job:
#   identity  -> CATEGORICAL, fixed order (validated with the dataviz validator: all checks
#                pass, adjacent CVD dE 7.1 so legends + shape keep identity off colour alone)
#   sides     -> slots 1 and 2, always; left = circle, right = triangle
#   magnitude -> SEQUENTIAL single hue, sand -> forest
#   selection -> not a hue: selected marks keep full colour with a dark ring; others recede
#   QC status -> reserved status colours, always with a text label

CATEGORICAL <- c("#1F6FA3", "#C47A1E", "#8E5BA8", "#3F8A3A", "#C2507A", "#0A8A9E")
SIDE_COLOURS <- c(left = "#1F6FA3", right = "#C47A1E")
SIDE_SHAPES <- c(left = 16, right = 17)
SEQUENTIAL <- c("#E9E1BF", "#CBD6A3", "#9DBC80", "#67995E", "#3A6F44", "#14452F")
NOT_OBSERVED_FILL <- "#E2E2DB"
INK <- "#1E2420"; MUTED <- "#5F6B62"; GRID <- "#E6E8E1"; SURFACE <- "#FFFFFF"; PAPER <- "#F7F6F1"
SELECT_RING <- "#111111"; FADED_ALPHA <- 0.28
QC_COLOURS <- c("ok" = "#B9C2B4", "outlier low" = "#7A3E9D", "outlier high" = "#B3261E",
                "missing value" = "#FFFFFF", "non-finite" = "#E8A33D",
                "duplicate key" = "#1E2420", "unmapped" = "#9AA0A6")

theme_studio <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = INK),
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 1, hjust = 0),
      plot.subtitle = ggplot2::element_text(colour = MUTED, size = base_size - 1),
      plot.caption = ggplot2::element_text(colour = MUTED, size = base_size - 3, hjust = 0),
      axis.title = ggplot2::element_text(colour = MUTED, size = base_size - 1),
      axis.text = ggplot2::element_text(colour = MUTED, size = base_size - 2),
      panel.grid.major = ggplot2::element_line(colour = GRID, linewidth = 0.35),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "top", legend.justification = "left",
      legend.title = ggplot2::element_text(size = base_size - 2, colour = MUTED),
      legend.text = ggplot2::element_text(size = base_size - 2),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0, colour = INK),
      plot.background = ggplot2::element_rect(fill = SURFACE, colour = NA),
      plot.margin = ggplot2::margin(8, 12, 8, 8))
}

#' Colour scale for a grouping variable. Sides always get their fixed pair. More than six
#' groups are not given generated hues: the caller should facet or use "None".
scale_group_colour <- function(by, values, aesthetic = c("colour", "fill")) {
  aesthetic <- match.arg(aesthetic)
  if (identical(by, "side")) {
    return(ggplot2::scale_discrete_manual(aesthetic, values = SIDE_COLOURS, name = "Side"))
  }
  lv <- sort(unique(as.character(values)))
  pal <- if (length(lv) <= length(CATEGORICAL)) CATEGORICAL[seq_along(lv)] else
    grDevices::colorRampPalette(c("#9AA0A6", "#3B4540"))(length(lv))
  ggplot2::scale_discrete_manual(aesthetic, values = stats::setNames(pal, lv), name = by_label(by))
}

by_label <- function(by) {
  c(none = "", side = "Side", date = "Date", .row = "LiDAR row", treatment = "Treatment",
    genotype = "Genotype", rep = "Rep", scan_name = "Pass", .mapped_label = "Mapping")[[by]] %||% by
}

scale_sequential <- function(name, aesthetic = "fill") {
  ggplot2::scale_fill_gradientn(colours = SEQUENTIAL, name = name, na.value = "#FFFFFF",
                                guide = ggplot2::guide_colourbar(barwidth = 12, barheight = 0.6))
}

#' Caption used on every figure: origin label + unit of analysis.
figure_caption <- function(exp, unit = NULL, extra = NULL) {
  paste(c(exp$origin_label, if (!is.null(unit)) paste("Unit:", unit), extra), collapse = "  ·  ")
}

#' bslib theme for the app shell.
studio_bs_theme <- function() {
  bslib::bs_theme(
    version = 5, bg = PAPER, fg = INK, primary = "#2D5A3D", secondary = "#5F6B62",
    success = "#3F8A3A", warning = "#C47A1E", danger = "#B3261E", info = "#1F6FA3",
    base_font = bslib::font_collection("Inter", "Source Sans 3", "Segoe UI", "system-ui", "sans-serif"),
    code_font = bslib::font_collection("JetBrains Mono", "SFMono-Regular", "Menlo", "monospace"),
    "font-size-base" = "0.875rem", "border-radius" = "0.35rem", "card-border-color" = "#DCDDD3",
    "navbar-bg" = "#1F3326")
}
