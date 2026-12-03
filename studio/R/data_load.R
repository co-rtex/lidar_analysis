# Loading and validating experiments laid out like Central's raw_mirror:
#   <root>/<experiment>/<YYYY_MM_DD>/results.csv
#   <root>/<experiment>/<YYYY_MM_DD>/scan_metadata/experiment_config.snapshot.yaml   (optional)
#   <root>/<experiment>/<YYYY_MM_DD>/state.yaml                                       (optional)
#   <root>/<experiment>/plot_key.csv, field_design.csv, groundtruth/*.csv, dataset.yaml (optional)
# Everything is read-only.

DATE_DIR_REGEX <- "^[0-9]{4}_[0-9]{2}_[0-9]{2}$"

META_COLUMNS <- c(IDENTITY_FIELDS, "target_type", "target_id", "split_source", "row",
                  "target_number", "lidar_id", "breeder_id")

#' Find experiment folders (one or two levels below each root).
discover_experiments <- function(roots) {
  out <- character()
  for (root in roots) {
    if (!dir.exists(root)) next
    for (cand in list.dirs(root, recursive = TRUE, full.names = TRUE)) {
      if (length(list.files(cand, pattern = DATE_DIR_REGEX)) &&
          any(file.exists(file.path(cand, list.files(cand, pattern = DATE_DIR_REGEX), "results.csv")))) {
        out <- c(out, normalizePath(cand))
      }
    }
  }
  unique(out)
}

file_sha256 <- function(path) {
  if (!file.exists(path)) return(NA_character_)
  digest::digest(file = path, algo = "sha256")
}

#' Parse pipeline numeric text. "" and "NA" become NA; "nan" becomes NaN; "inf" Inf.
parse_numeric <- function(x) {
  x <- as.character(x)
  u <- unique(x)                              # convert each distinct text once
  if (length(u) < length(x)) return(parse_numeric(u)[match(x, u)])
  x <- trimws(x)
  low <- tolower(x)
  out <- suppressWarnings(as.numeric(x))
  out[low %in% c("", "na", "none", "null")] <- NA_real_
  out[low == "nan"] <- NaN
  out[low %in% c("inf", "+inf", "infinity")] <- Inf
  out[low %in% c("-inf", "-infinity")] <- -Inf
  out
}

is_numeric_text <- function(x) {
  v <- trimws(unique(as.character(x)))
  v <- v[!(tolower(v) %in% c("", "na", "nan", "inf", "-inf", "+inf", "none", "null"))]
  length(v) > 0 && !anyNA(suppressWarnings(as.numeric(v)))
}

read_csv_text <- function(path) {
  utils::read.csv(path, colClasses = "character", check.names = FALSE,
                  na.strings = character(), stringsAsFactors = FALSE, encoding = "UTF-8")
}

#' Load one experiment. Returns a list; never modifies any file.
load_experiment <- function(exp_dir) {
  exp_dir <- normalizePath(exp_dir, mustWork = TRUE)
  issues <- new_issues()
  manifest_path <- file.path(exp_dir, "dataset.yaml")
  manifest <- if (file.exists(manifest_path)) yaml::read_yaml(manifest_path) else list()
  origin <- if (!is.null(manifest$origin)) manifest$origin else "undeclared"
  if (identical(origin, "undeclared")) {
    issues <- add_issue(issues, "warning", "provenance", NA,
                        "No dataset.yaml: data origin is not declared.")
  }

  date_dirs <- sort(list.files(exp_dir, pattern = DATE_DIR_REGEX))
  frames <- list(); dates <- list()
  for (d in date_dirs) {
    path <- file.path(exp_dir, d, "results.csv")
    cfg_path <- file.path(exp_dir, d, "scan_metadata", "experiment_config.snapshot.yaml")
    state_path <- file.path(exp_dir, d, "state.yaml")
    state <- if (file.exists(state_path)) yaml::read_yaml(state_path) else list()
    info <- list(date = d, results_path = path, results_sha256 = file_sha256(path),
                 config_path = if (file.exists(cfg_path)) cfg_path else NA_character_,
                 config_sha256 = file_sha256(cfg_path),
                 state_status = state$status %||% NA_character_,
                 last_rerun_status = state$last_rerun_status %||% NA_character_,
                 last_error = state$last_error %||% NA_character_, n_rows = 0L)
    if (!file.exists(path)) {
      issues <- add_issue(issues, "error", "output", d, "results.csv is missing.")
    } else {
      df <- tryCatch(read_csv_text(path), error = function(e) e)
      if (inherits(df, "error")) {
        issues <- add_issue(issues, "error", "output", d, paste("Cannot read results.csv:", conditionMessage(df)))
      } else if (!nrow(df)) {
        issues <- add_issue(issues, "error", "output", d, "results.csv has no data rows.")
      } else {
        missing_cols <- setdiff(c("experiment", "date", "scan_name", "plot", "side", "target_id"), names(df))
        if (length(missing_cols)) {
          issues <- add_issue(issues, "error", "schema", d,
                              paste("Missing identity column(s):", paste(missing_cols, collapse = ", ")))
        } else {
          df$.source_file <- file.path(basename(exp_dir), d, "results.csv")
          df$.source_sha256 <- info$results_sha256
          frames[[d]] <- df
          info$n_rows <- nrow(df)
        }
      }
    }
    if (!is.na(info$last_rerun_status) && info$last_rerun_status == "failed") {
      issues <- add_issue(issues, "warning", "processing", d,
                          paste("Last rerun failed:", info$last_error %||% "no message"))
    }
    if (is.na(info$config_path)) {
      issues <- add_issue(issues, "info", "configuration", d,
                          "No config snapshot; configuration consistency is unknown for this date.")
    }
    dates[[d]] <- info
  }
  date_tbl <- do.call(rbind, lapply(dates, function(x) as.data.frame(x, stringsAsFactors = FALSE)))
  all_cols <- unique(unlist(lapply(frames, names)))
  frames <- lapply(frames, function(df) { for (c in setdiff(all_cols, names(df))) df[[c]] <- ""; df[all_cols] })
  raw <- if (length(frames)) do.call(rbind, unname(frames)) else data.frame()

  plot_key <- read_optional_csv(file.path(exp_dir, "plot_key.csv"))
  design <- read_optional_csv(file.path(exp_dir, "field_design.csv"))
  gt <- load_groundtruth_dir(file.path(exp_dir, "groundtruth"))

  obs <- if (nrow(raw)) prepare_observations(raw, plot_key, design) else data.frame()
  traits <- if (nrow(raw)) detect_traits(raw) else empty_traits()
  if (nrow(obs)) {
    obs <- convert_traits(obs, traits)
    issues <- rbind(issues, validation_issues(obs, traits))
  }
  list(name = basename(exp_dir), dir = exp_dir, manifest = manifest, origin = origin,
       origin_label = manifest$label %||% "Origin not declared",
       obs = obs, traits = traits, dates = date_tbl, plot_key = plot_key, design = design,
       groundtruth = gt, configs = load_configs(date_tbl), issues = issues)
}

read_optional_csv <- function(path) if (file.exists(path)) read_csv_text(path) else NULL

prepare_observations <- function(raw, plot_key, design) {
  obs <- add_identity(raw)
  obs$.date <- as.Date(gsub("_", "-", obs$date))
  obs$.doy <- as.integer(format(obs$.date, "%j"))
  obs$.mapped <- FALSE
  obs$breeder_id <- NA_character_; obs$breeder_row <- NA_integer_; obs$breeder_range <- NA_integer_
  if (!is.null(plot_key) && nrow(plot_key)) {
    obs <- join_plot_key(obs, plot_key)
  }
  if (!is.null(design) && nrow(design) && "breeder_id" %in% names(design)) {
    extra <- setdiff(names(design), "breeder_id")
    idx <- match(obs$breeder_id, design$breeder_id)
    for (col in extra) obs[[col]] <- design[[col]][idx]
  }
  obs
}

#' Join plot key by target_id (the key's own join column). One key row per target_id is
#' required; a duplicated target_id in the key is reported and left unmapped.
join_plot_key <- function(obs, plot_key) {
  dup <- unique(plot_key$target_id[duplicated(plot_key$target_id)])
  key <- plot_key[!(plot_key$target_id %in% dup), , drop = FALSE]
  idx <- match(as.character(obs$target_id), key$target_id)
  obs$.mapped <- !is.na(idx)
  obs$breeder_id <- key$breeder_id[idx]
  obs$breeder_row <- suppressWarnings(as.integer(key$breeder_row[idx]))
  obs$breeder_range <- suppressWarnings(as.integer(key$breeder_range[idx]))
  obs$.key_conflict <- as.character(obs$target_id) %in% dup
  obs
}

`%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a

new_issues <- function() data.frame(severity = character(), category = character(), date = character(),
                                    message = character(), stringsAsFactors = FALSE)
add_issue <- function(issues, severity, category, date, message) {
  rbind(issues, data.frame(severity = severity, category = category, date = as.character(date),
                           message = message, stringsAsFactors = FALSE))
}
