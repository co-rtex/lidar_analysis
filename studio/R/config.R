# Per-date configuration snapshots: flatten, hash, and compare. Read-only.
#
# The Studio only DESCRIBES configuration differences between dates. It does not judge whether
# a difference invalidates a comparison; that is a scientific decision (Phase 0b, A6).

#' Flatten a nested YAML list to "a.b.c" = "value" strings.
flatten_config <- function(x, prefix = "") {
  if (is.null(x)) return(stats::setNames("null", prefix))
  if (is.list(x) && length(x) && !is.null(names(x)) && all(nzchar(names(x)))) {
    parts <- lapply(names(x), function(k) flatten_config(x[[k]], if (nzchar(prefix)) paste0(prefix, ".", k) else k))
    return(unlist(parts))
  }
  if (is.list(x) && !length(x)) return(stats::setNames("{}", prefix))
  val <- if (is.list(x) || length(x) > 1) {
    paste0("[", paste(vapply(x, function(v) paste(format(unlist(v)), collapse = ","), character(1)), collapse = ", "), "]")
  } else format(x)
  stats::setNames(val, prefix)
}

#' Read every date's snapshot. Returns list(flat = list(date -> named chr), hash = named chr).
load_configs <- function(date_tbl) {
  flat <- list(); hash <- character()
  if (is.null(date_tbl) || !nrow(date_tbl)) return(list(flat = flat, hash = hash))
  for (i in seq_len(nrow(date_tbl))) {
    p <- date_tbl$config_path[i]
    d <- date_tbl$date[i]
    if (is.na(p)) { hash[d] <- NA_character_; next }
    cfg <- tryCatch(yaml::read_yaml(p), error = function(e) NULL)
    if (is.null(cfg)) { hash[d] <- NA_character_; next }
    f <- flatten_config(cfg)
    flat[[d]] <- f[order(names(f))]
    hash[d] <- substr(digest::digest(paste(names(flat[[d]]), flat[[d]], sep = "=", collapse = "\n"), algo = "sha256"), 1, 10)
  }
  list(flat = flat, hash = hash)
}

#' Keys whose value differs across the given dates (or exist on only some dates).
#' Returns a data.frame: key, then one column per date.
config_differences <- function(configs, dates = names(configs$flat)) {
  dates <- intersect(dates, names(configs$flat))
  if (length(dates) < 2) return(data.frame(key = character()))
  keys <- sort(unique(unlist(lapply(configs$flat[dates], names))))
  vals <- vapply(dates, function(d) { v <- configs$flat[[d]][keys]; v[is.na(v)] <- "(absent)"; unname(v) },
                 character(length(keys)))
  if (is.null(dim(vals))) vals <- matrix(vals, nrow = length(keys), dimnames = list(NULL, dates))
  differs <- apply(vals, 1, function(r) length(unique(r)) > 1)
  out <- data.frame(key = keys[differs], vals[differs, , drop = FALSE], check.names = FALSE,
                    stringsAsFactors = FALSE)
  rownames(out) <- NULL
  out
}

#' Group dates by identical config hash: "A", "B", ... in first-seen order.
config_groups <- function(configs, dates) {
  h <- configs$hash[dates]
  lab <- rep("no snapshot", length(dates))
  u <- unique(h[!is.na(h)])
  lab[!is.na(h)] <- LETTERS[match(h[!is.na(h)], u)]
  stats::setNames(lab, dates)
}
