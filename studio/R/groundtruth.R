# Ground-truth association. Mirrors the rules of the offline report
# (lidar_results/within_day_template.html getPairs/associationTarget) and makes every
# outcome visible instead of only counting it:
#
#   * Reference (ground truth) on X, LiDAR on Y, as in the report.
#   * Three association modes: breeder ID via plot key, breeder row + range via plot key,
#     LiDAR row + position.
#   * Several ground-truth rows mapping to the same target are AMBIGUOUS: all of them are
#     excluded from pairing and listed with status "ambiguous_gt". Nothing is resolved silently.
#   * Collection date comes from YYYY_MM_DD in the file name (as in the report). A different
#     LiDAR date is blocked unless the caller opts in.
#   * Both sides of a plant are separate LiDAR observations. Each forms its own pair; fits are
#     reported per side and pooled (pooled = the offline report's behaviour).

GT_ID_COLUMNS <- c("breeder_id", "id", "plot_id", "breeder_row", "breeder_range", "row", "range",
                   "col", "column", "position", "plant", "plot", "lidar_row", "lidar_position", "date", "notes")

load_groundtruth_dir <- function(dir) {
  if (!dir.exists(dir)) return(list())
  files <- sort(list.files(dir, pattern = "\\.csv$", full.names = TRUE))
  lapply(files, function(f) {
    df <- read_csv_text(f)
    m <- regmatches(basename(f), regexpr("[0-9]{4}_[0-9]{2}_[0-9]{2}", basename(f)))
    gdate <- if (length(m)) m else NA_character_
    traits <- names(df)[vapply(names(df), function(c) !(tolower(c) %in% GT_ID_COLUMNS) && is_numeric_text(df[[c]]),
                               logical(1))]
    df$.gt_row <- seq_len(nrow(df))
    list(file = basename(f), path = f, sha256 = file_sha256(f), date = gdate,
         rows = df, traits = traits, headers = setdiff(names(df), ".gt_row"))
  })
}

#' Integer-like coordinate text ("7", "7.0") -> "7"; otherwise NA. Mirrors JS coordinate().
gt_coordinate <- function(x) {
  v <- suppressWarnings(as.numeric(trimws(as.character(x))))
  ifelse(is.finite(v) & v == round(v), as.character(as.integer(round(v))), NA_character_)
}

#' Map each ground-truth row to a target_id under one mode. NA when no mapping.
gt_target_ids <- function(gt_rows, mode, plot_key, obs_date_rows, cols) {
  if (mode == "breeder") {
    if (is.null(plot_key)) return(rep(NA_character_, nrow(gt_rows)))
    key <- plot_key[!duplicated(plot_key$breeder_id), ]
    return(key$target_id[match(trimws(gt_rows[[cols$id]]), key$breeder_id)])
  }
  if (mode == "breeder_coords") {
    if (is.null(plot_key)) return(rep(NA_character_, nrow(gt_rows)))
    kk <- paste(gt_coordinate(plot_key$breeder_row), gt_coordinate(plot_key$breeder_range), sep = "|")
    gk <- paste(gt_coordinate(gt_rows[[cols$row]]), gt_coordinate(gt_rows[[cols$col]]), sep = "|")
    return(plot_key$target_id[match(gk, kk)])
  }
  # lidar_coords: build "<row>_<type>_<pos>" using the LiDAR target type of that date.
  ttype <- unique(stats::na.omit(obs_date_rows$.target_kind))
  ttype <- if (length(ttype) == 1) ttype else NA_character_
  r <- gt_coordinate(gt_rows[[cols$row]]); p <- gt_coordinate(gt_rows[[cols$col]])
  ifelse(is.na(r) | is.na(p) | is.na(ttype), NA_character_, paste0(r, "_", ttype, "_", p))
}

GT_MODE_LABELS <- c(breeder = "Breeder ID (plot key)", breeder_coords = "Breeder row + range (plot key)",
                    lidar_coords = "LiDAR row + position")

#' Unique / duplicated association counts for every mode (as shown by the report).
gt_mode_scores <- function(gt, obs_date_rows, plot_key, cols) {
  avail <- unique(as.character(obs_date_rows$target_id))
  do.call(rbind, lapply(names(GT_MODE_LABELS), function(mode) {
    tid <- gt_target_ids(gt$rows, mode, plot_key, obs_date_rows, cols)
    tid <- tid[!is.na(tid) & tid %in% avail]
    tab <- table(tid)
    data.frame(mode = mode, label = GT_MODE_LABELS[[mode]], unique = sum(tab == 1), duplicated = sum(tab > 1))
  }))
}

#' Associate one ground-truth file with the LiDAR observations of one date.
#' Returns list(pairs, gt_status, lidar_unmatched, counts, blocked, message).
gt_associate <- function(gt, obs_date_rows, plot_key, mode, gt_trait, lidar_trait, cols,
                         allow_date_mismatch = FALSE) {
  lidar_date <- unique(obs_date_rows$date)
  gap <- if (!is.na(gt$date) && length(lidar_date) == 1) {
    as.integer(as.Date(gsub("_", "-", gt$date)) - as.Date(gsub("_", "-", lidar_date)))
  } else NA_integer_
  base <- list(pairs = data.frame(), gt_status = data.frame(), lidar_unmatched = data.frame(),
               counts = c(matched_pairs = 0L, gt_matched = 0L, gt_ambiguous = 0L, gt_unmatched = 0L,
                          gt_missing_value = 0L, lidar_unmatched = 0L, lidar_missing_value = 0L),
               gap_days = gap, blocked = FALSE, message = NULL)
  if (is.na(gt$date)) {
    base$blocked <- TRUE; base$message <- "Ground-truth date is missing (needs YYYY_MM_DD in the file name)."
    return(base)
  }
  if (!is.na(gap) && gap != 0 && !allow_date_mismatch) {
    base$blocked <- TRUE
    base$message <- sprintf("Different measurement dates: LiDAR %s vs ground truth %s (%d days apart). Opt in to compare.",
                            lidar_date, gt$date, abs(gap))
    return(base)
  }
  g <- gt$rows
  g$.target_id <- gt_target_ids(g, mode, plot_key, obs_date_rows, cols)
  n_by_target <- table(g$.target_id[!is.na(g$.target_id)])
  g$.x <- parse_numeric(g[[gt_trait]])
  avail <- as.character(obs_date_rows$target_id)
  g$status <- ifelse(is.na(g$.target_id), "unmatched_gt (no key mapping)",
              ifelse(as.integer(n_by_target[g$.target_id]) > 1, "ambiguous_gt",
              ifelse(!(g$.target_id %in% avail), "unmatched_gt (no LiDAR observation)",
              ifelse(!is.finite(g$.x), "missing_value_gt", "matched"))))
  good <- g[g$status == "matched", , drop = FALSE]
  idx <- match(as.character(obs_date_rows$target_id), good$.target_id)
  lid <- obs_date_rows
  lid$.x <- good$.x[idx]; lid$.gt_row <- good$.gt_row[idx]
  lid$.y <- lid[[lidar_trait]]
  paired <- lid[!is.na(idx) & is.finite(lid$.y), , drop = FALSE]
  lid_missing <- sum(!is.na(idx) & !is.finite(lid$.y))
  unmatched_lid <- lid[is.na(idx), c(".obs_id", "target_id", "side", "breeder_id"), drop = FALSE]
  ambiguous_targets <- unique(g$.target_id[g$status == "ambiguous_gt"])
  if (nrow(unmatched_lid)) {
    unmatched_lid$reason <- ifelse(unmatched_lid$target_id %in% ambiguous_targets,
                                   "ground truth ambiguous for this target", "no ground-truth record")
  }
  pairs <- if (nrow(paired)) data.frame(
    .obs_id = paired$.obs_id, target_id = paired$target_id, breeder_id = paired$breeder_id,
    lidar_row = paired$.row, lidar_position = paired$.position, side = paired$side,
    scan_name = paired$scan_name, lidar_date = paired$date, groundtruth_date = gt$date,
    groundtruth_file = gt$file, groundtruth_row = paired$.gt_row, groundtruth_trait = gt_trait,
    lidar_trait = lidar_trait, x = paired$.x, y = paired$.y, stringsAsFactors = FALSE) else data.frame()
  base$pairs <- pairs
  base$gt_status <- data.frame(groundtruth_row = g$.gt_row, target_id = g$.target_id, value = g$.x,
                               status = g$status, g[gt$headers], check.names = FALSE, stringsAsFactors = FALSE)
  base$lidar_unmatched <- unmatched_lid
  base$counts <- c(matched_pairs = nrow(pairs), gt_matched = sum(g$status == "matched"),
                   gt_ambiguous = sum(g$status == "ambiguous_gt"),
                   gt_unmatched = sum(startsWith(g$status, "unmatched_gt")),
                   gt_missing_value = sum(g$status == "missing_value_gt"),
                   lidar_unmatched = nrow(unmatched_lid), lidar_missing_value = lid_missing)
  base
}

#' Fits per side plus pooled. Residual = LiDAR - fitted LiDAR.
gt_fits <- function(pairs) {
  groups <- c("pooled", sort(unique(pairs$side)))
  do.call(rbind, lapply(groups, function(s) {
    p <- if (s == "pooled") pairs else pairs[pairs$side == s, , drop = FALSE]
    f <- ols_fit(p$x, p$y)
    data.frame(scope = if (s == "pooled") "pooled (report)" else paste("side", s),
               n = f$n, r = f$r, r2 = f$r2, slope = f$slope, intercept = f$intercept,
               rmse = if (is.finite(f$slope)) sqrt(mean(ols_residuals(f, p$x, p$y)^2)) else NaN)
  }))
}

#' Default column guesses, mirroring the report's findHeader().
gt_default_cols <- function(gt) {
  pick <- function(cands) { h <- gt$headers; hit <- h[tolower(h) %in% tolower(cands)]; if (length(hit)) hit[1] else h[1] }
  list(id = pick(c("breeder_id", "ID", "plot_id")),
       row = pick(c("row", "range", "breeder_row", "lidar_row")),
       col = pick(c("col", "column", "position", "plant", "plot", "breeder_range", "lidar_position")))
}
