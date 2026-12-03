# PROVISIONAL identity adapter -- synthetic and fixture data only.
#
# Two different identities are kept apart on purpose:
#
#   * Observation identity: one measurement row. Uses the pipeline's own unique key
#     (experiment, date, scan_name, scan_number, plot, side; central_runner.py
#     L554-558). Rows that share this key are DUPLICATES and are flagged, never merged.
#
#   * Longitudinal target identity: the biological target followed through time.
#     Provisionally experiment + LiDAR row + position, parsed from target_id. Both
#     sides of a plant share a target but remain separate observations, and a
#     "series" (target + side) is what a trajectory line follows.
#
# Matt has not approved a production identity contract (Phase 0b item A1/A2). Nothing
# here should be reused against production data until he does.

IDENTITY_FIELDS <- c("experiment", "date", "scan_name", "scan_number", "plot", "side")

# Accepts both formats the pipeline writes today: 2_plant_1 (plant marks) and 2_1
# (plot marks / distance split). Reports in lidar_results/ accept only the first.
TARGET_ID_REGEX <- "^([0-9]+)_(?:(plant|plot)_)?([0-9]+)$"

#' Parse target_id into row, position and kind. Unparseable ids give NA.
parse_target_id <- function(target_id) {
  target_id <- as.character(target_id)
  m <- regmatches(target_id, regexec(TARGET_ID_REGEX, target_id, perl = TRUE))
  row <- vapply(m, function(x) if (length(x)) as.integer(x[2]) else NA_integer_, integer(1))
  kind <- vapply(m, function(x) if (length(x) && nzchar(x[3])) x[3] else NA_character_, character(1))
  pos <- vapply(m, function(x) if (length(x)) as.integer(x[4]) else NA_integer_, integer(1))
  data.frame(row = row, position = pos, kind = kind, stringsAsFactors = FALSE)
}

#' Pipeline observation key as one string.
identity_key <- function(df) {
  parts <- lapply(IDENTITY_FIELDS, function(f) {
    if (f %in% names(df)) as.character(df[[f]]) else rep("", nrow(df))
  })
  parts <- lapply(parts, function(x) { x[is.na(x)] <- ""; x })
  do.call(paste, c(parts, sep = "|"))
}

#' Add identity columns. Duplicated identity keys get a "#2", "#3" suffix on .obs_id so
#' every row stays individually addressable, and .dup_count records the collision.
add_identity <- function(df) {
  key <- identity_key(df)
  occurrence <- stats::ave(seq_along(key), key, FUN = seq_along)
  df$.identity_key <- key
  df$.dup_count <- as.integer(stats::ave(seq_along(key), key, FUN = length))
  df$.obs_id <- ifelse(occurrence > 1, paste0(key, "#", occurrence), key)
  parsed <- parse_target_id(df$target_id)
  df$.row <- parsed$row
  df$.position <- parsed$position
  df$.target_kind <- parsed$kind
  df$.target_uid <- ifelse(is.na(parsed$row), paste0(df$experiment, "|unparsed:", df$target_id),
                           paste0(df$experiment, "|", parsed$row, "|", parsed$position))
  df$.series_id <- paste0(df$.target_uid, "|", df$side)
  df$.target_label <- ifelse(is.na(parsed$row), as.character(df$target_id),
                             paste0("R", parsed$row, "-P", parsed$position))
  df
}
