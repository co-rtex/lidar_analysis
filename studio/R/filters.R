# Observation filters shared by every view. Pure function: (obs, filter spec) -> obs subset.
# A NULL / empty entry means "no restriction". Missing metadata never silently passes a
# restriction on that field.

empty_filter <- function() list(dates = NULL, rows = NULL, sides = NULL, treatments = NULL,
                                genotypes = NULL, mapped = "all")

apply_filters <- function(obs, f) {
  keep <- rep(TRUE, nrow(obs))
  if (length(f$dates)) keep <- keep & obs$date %in% f$dates
  if (length(f$rows) == 2 && all(is.finite(f$rows))) {
    keep <- keep & !is.na(obs$.row) & obs$.row >= f$rows[1] & obs$.row <= f$rows[2]
  }
  if (length(f$sides)) keep <- keep & obs$side %in% f$sides
  if (length(f$treatments) && "treatment" %in% names(obs)) keep <- keep & obs$treatment %in% f$treatments
  if (length(f$genotypes) && "genotype" %in% names(obs)) keep <- keep & obs$genotype %in% f$genotypes
  if (identical(f$mapped, "mapped")) keep <- keep & obs$.mapped
  if (identical(f$mapped, "unmapped")) keep <- keep & !obs$.mapped
  obs[keep, , drop = FALSE]
}

#' Human-readable description of a filter, written into exports.
describe_filters <- function(f) {
  part <- function(lbl, v) if (length(v)) paste0(lbl, "=", paste(v, collapse = "|")) else NULL
  p <- c(part("dates", f$dates), if (length(f$rows) == 2) paste0("rows=", f$rows[1], "-", f$rows[2]),
         part("sides", f$sides), part("treatment", f$treatments), part("genotype", f$genotypes),
         if (!identical(f$mapped, "all")) paste0("mapping=", f$mapped))
  if (length(p)) paste(p, collapse = "; ") else "none"
}

#' Grouping/colour options available in this dataset.
grouping_choices <- function(obs) {
  base <- c("None" = "none", "Side" = "side", "Date" = "date", "LiDAR row" = ".row",
            "Treatment" = "treatment", "Genotype" = "genotype", "Rep" = "rep",
            "Pass (scan_name)" = "scan_name", "Mapping" = ".mapped_label")
  base[base %in% c("none", names(obs), ".mapped_label")]
}
