# Trait discovery, units and type conversion.
#
# Traits are discovered from the data columns, never from a hardcoded list, so a trait the
# pipeline adds appears automatically. Units come from the column-name suffix convention used
# by the pipeline (docs/RESULT_SCHEMA.md). Scientific status (validated / exploratory) has NOT
# been approved by Matt (Phase 0b item A4), so every trait reports "status not set".

TRAIT_LABELS <- c(
  height_m = "Height", lai_even = "LAI (even)", lai_uneven = "LAI (uneven)",
  pai_m2_m2 = "PAI", z_pai_m2_m2 = "Z-PAI", fad_app_m2_m3 = "FAD (apparent)",
  point_density_m2 = "Point density", points = "Points", mta_deg = "Mean tilt angle",
  plot_length_m = "Window length", plot_width_m = "Row width (configured)",
  canopy_volume_2p5d_m3 = "Canopy volume 2.5D", canopy_volume_2p5d_m3_m2 = "Canopy volume 2.5D per area",
  max_spread_m = "Max spread", spread_at_50_m = "Spread at 50%", stacked_hull_volume_m3 = "Stacked hull volume",
  voxel_count = "Voxel count", pai_height_m = "PAI box height")

# Ordered: longest suffix first.
UNIT_SUFFIXES <- c("_m3_m2" = "m³/m²", "_m2_m2" = "m²/m²", "_m2_m3" = "m²/m³",
                   "_per_m" = "per m", "_m3" = "m³", "_m2" = "per m²", "_deg" = "degrees",
                   "_m" = "m", "_mm" = "mm", "_cm" = "cm")
UNIT_EXACT <- c(points = "count", voxel_count = "count", lai_even = "m²/m²",
                lai_uneven = "m²/m²", lidar_scans = "count", lidar_angles = "count")

# Shown before other traits in pickers.
CORE_TRAITS <- c("height_m", "z_pai_m2_m2", "pai_m2_m2", "lai_even", "fad_app_m2_m3",
                 "point_density_m2", "points", "canopy_volume_2p5d_m3", "max_spread_m",
                 "mta_deg", "plot_length_m", "plot_width_m")

trait_unit <- function(name) {
  vapply(name, function(n) {
    if (n %in% names(UNIT_EXACT)) return(UNIT_EXACT[[n]])
    hit <- names(UNIT_SUFFIXES)[endsWith(n, names(UNIT_SUFFIXES))]
    if (length(hit)) UNIT_SUFFIXES[[hit[1]]] else "unitless / unknown"
  }, character(1), USE.NAMES = FALSE)
}

trait_label <- function(name) {
  vapply(name, function(n) if (n %in% names(TRAIT_LABELS)) TRAIT_LABELS[[n]] else n,
         character(1), USE.NAMES = FALSE)
}

#' Axis/legend label with unit, e.g. "Height (m)".
trait_axis_label <- function(name) {
  u <- trait_unit(name)
  paste0(trait_label(name), ifelse(u == "unitless / unknown", "", paste0(" (", u, ")")))
}

empty_traits <- function() data.frame(name = character(), label = character(), unit = character(),
                                      kind = character(), family = character(), status = character(),
                                      stringsAsFactors = FALSE)

detect_traits <- function(raw) {
  cand <- setdiff(names(raw), META_COLUMNS)
  cand <- cand[!startsWith(cand, ".")]
  rows <- lapply(cand, function(col) {
    v <- trimws(unique(raw[[col]]))
    nonblank <- v[nzchar(v)]
    if (!length(nonblank)) return(NULL)
    if (all(tolower(nonblank) %in% c("true", "false"))) {
      kind <- "flag"
    } else if (is_numeric_text(nonblank)) {
      kind <- "numeric"
    } else return(NULL)
    family <- if (grepl("^(fad|pai|z_pai)_layer_|_layer_[0-9]", col)) "layer" else if (col %in% CORE_TRAITS) "core" else "other"
    data.frame(name = col, label = trait_label(col), unit = trait_unit(col), kind = kind,
               family = family, status = "status not set (awaiting approval)", stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) return(empty_traits())
  ord <- order(match(out$family, c("core", "other", "layer")), match(out$name, CORE_TRAITS), out$name)
  out[ord, , drop = FALSE]
}

convert_traits <- function(obs, traits) {
  for (i in seq_len(nrow(traits))) {
    col <- traits$name[i]
    if (traits$kind[i] == "numeric") {
      obs[[col]] <- parse_numeric(obs[[col]])
    } else {
      v <- tolower(trimws(obs[[col]]))
      obs[[col]] <- ifelse(v == "true", TRUE, ifelse(v == "false", FALSE, NA))  # flags: few rows, kept simple
    }
  }
  obs
}

numeric_traits <- function(traits, include_layers = FALSE) {
  t <- traits[traits$kind == "numeric", , drop = FALSE]
  if (!include_layers) t <- t[t$family != "layer", , drop = FALSE]
  t$name
}

#' Choices for selectInput: named vector "Label (unit)" -> column.
trait_choices <- function(traits, include_layers = FALSE) {
  t <- traits[traits$kind == "numeric", , drop = FALSE]
  if (!include_layers) t <- t[t$family != "layer", , drop = FALSE]
  stats::setNames(t$name, paste0(trait_axis_label(t$name), "  · ", t$name))
}

validation_issues <- function(obs, traits) {
  issues <- new_issues()
  dups <- obs[obs$.dup_count > 1, , drop = FALSE]
  if (nrow(dups)) {
    for (d in unique(dups$date)) {
      k <- length(unique(dups$.identity_key[dups$date == d]))
      issues <- add_issue(issues, "warning", "identity", d,
                          sprintf("%d observation key(s) appear more than once; rows kept and flagged, not merged.", k))
    }
  }
  unparsed <- obs[is.na(obs$.row), , drop = FALSE]
  if (nrow(unparsed)) {
    issues <- add_issue(issues, "warning", "identity", NA,
                        sprintf("%d row(s) have a target_id the provisional adapter cannot parse.", nrow(unparsed)))
  }
  for (col in numeric_traits(traits)) {
    v <- obs[[col]]
    bad <- is.nan(v) | is.infinite(v)
    if (any(bad)) {
      for (d in unique(obs$date[bad])) {
        issues <- add_issue(issues, "warning", "values", d,
                            sprintf("%s: %d non-finite value(s) (NaN/Inf); excluded from statistics.",
                                    col, sum(bad & obs$date == d)))
      }
    }
  }
  if (any(!obs$.mapped)) {
    n_unmapped <- length(unique(obs$.target_uid[!obs$.mapped]))
    issues <- add_issue(issues, "info", "mapping", NA,
                        sprintf("%d observed target(s) are not in plot_key.csv (unmapped).", n_unmapped))
  }
  issues
}
