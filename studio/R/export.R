# Exports carry provenance in every row so a CSV pulled out of the Studio cannot be mistaken
# for measured data, and can be traced back to exact source files.

PROVENANCE_COLUMNS <- c("data_origin", "dataset_label", "source_file", "source_sha256", "studio_filter")

#' Observation table for export: original columns (unchanged values) + identity + provenance.
export_observations <- function(obs, exp, filter_desc, extra = NULL) {
  original <- setdiff(names(obs)[!startsWith(names(obs), ".")],
                      c("breeder_id", "breeder_row", "breeder_range"))
  out <- obs[, original, drop = FALSE]
  out$breeder_id <- obs$breeder_id; out$breeder_row <- obs$breeder_row; out$breeder_range <- obs$breeder_range
  out$studio_obs_id <- obs$.obs_id
  out$studio_target_uid <- obs$.target_uid
  out$studio_duplicate_key_count <- obs$.dup_count
  if (!is.null(extra)) for (k in names(extra)) out[[k]] <- extra[[k]]
  out$data_origin <- exp$origin
  out$dataset_label <- exp$origin_label
  out$source_file <- obs$.source_file
  out$source_sha256 <- obs$.source_sha256
  out$studio_filter <- filter_desc
  out
}

#' Write CSV the way the pipeline does: NaN -> "nan", Inf -> "inf", NA -> "".
write_studio_csv <- function(df, path) {
  for (k in names(df)) {
    v <- df[[k]]
    if (is.numeric(v)) {
      s <- ifelse(is.nan(v), "nan", ifelse(is.infinite(v), ifelse(v > 0, "inf", "-inf"),
                  ifelse(is.na(v), "", as.character(v))))
      df[[k]] <- s
    } else if (is.logical(v)) {
      df[[k]] <- ifelse(is.na(v), "", ifelse(v, "True", "False"))
    }
  }
  utils::write.csv(df, path, row.names = FALSE, na = "")
  invisible(path)
}

export_filename <- function(exp, what, ext) {
  sprintf("%s_%s_%s_%s.%s", toupper(exp$origin), exp$name, what, format(Sys.time(), "%Y%m%d-%H%M%S"), ext)
}
