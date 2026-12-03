# Server-side computation benchmark (no browser). Times the non-reactive functions each view
# calls, on the normal synthetic dataset and the ~100k-row scale dataset.
#   Rscript studio/bench/bench_server.R [scale_dir]
# Scale data: Rscript studio/data-raw/make_synthetic.R --scale studio/bench/data

args <- commandArgs(trailingOnly = TRUE)
STUDIO_DIR <- normalizePath("studio")
source(file.path(STUDIO_DIR, "R", "_source_all.R")); studio_source(STUDIO_DIR)
scale_dir <- if (length(args)) args[[1]] else file.path(STUDIO_DIR, "bench", "data", "SYNTHETIC_Scale_100k")

# Resident set size of this R process in MB: /proc on Linux, `ps` elsewhere (macOS has no /proc).
rss_mb <- function() {
  if (file.exists("/proc/self/status")) {
    s <- readLines("/proc/self/status"); return(as.numeric(gsub("[^0-9]", "", grep("^VmRSS", s, value = TRUE))) / 1024)
  }
  kb <- suppressWarnings(as.numeric(system2("ps", c("-o", "rss=", "-p", Sys.getpid()), stdout = TRUE)))
  if (length(kb) == 1 && is.finite(kb)) kb / 1024 else NA_real_
}
time_it <- function(expr, reps = 5) {
  expr <- substitute(expr); env <- parent.frame()
  t <- vapply(seq_len(reps), function(i) { gc(FALSE); system.time(eval(expr, env))[["elapsed"]] }, 0)
  c(median_ms = 1000 * stats::median(t), max_ms = 1000 * max(t))
}

run <- function(dir, label) {
  rss0 <- rss_mb()
  t_load <- system.time(e <- load_experiment(dir))[["elapsed"]]
  rss1 <- rss_mb()
  o <- e$obs; dates <- e$dates$date; focus <- dates[length(dates)]
  od <- o[o$date == focus, ]
  trait <- "height_m"
  res <- list(
    filter_focus_date = time_it(apply_filters(o, list(dates = focus, sides = c("left", "right")))),
    filter_all = time_it(apply_filters(o, list(rows = c(2, 5), sides = "left"))),
    summary_by_side_focus = time_it(summarise_trait(od, trait, "side")),
    summary_all_by_date = time_it(summarise_trait(o, trait, "date")),
    qc_flags_all = time_it(qc_flags(o, trait)),
    coverage_by_date = time_it(coverage_by_date(o, e$plot_key, dates), reps = 3),
    paired_pass_focus = time_it(paired_pass_balance(od), reps = 3),
    trend_summary = time_it(trend_summary(o, dates, trait, "treatment")),
    cohort_series = time_it(cohort_filter(o, dates, trait, "series")),
    trajectory_segments = time_it(trajectory_segments(o, dates, trait), reps = 3),
    paired_dates = time_it(paired_dates(o, dates[1], focus, trait)),
    corr_matrix_core = time_it(correlation_matrix(od, numeric_traits(e$traits)[1:10]), reps = 3),
    plot_scatter_focus_svg = time_it({
      g <- studio_girafe(plot_scatter(od, trait, "pai_m2_m2", "side", character(), e)); nchar(g$x$html) }, reps = 3),
    plot_fieldmap_focus_svg = time_it({
      l <- field_map_layout(qc_flags(od, trait), e$plot_key)
      g <- studio_girafe(plot_field_map(l, trait, "trait", character(), e)); nchar(g$x$html) }, reps = 3),
    plot_timecourse_trends_only_svg = time_it({
      tr <- trend_summary(o, dates, trait, "treatment")
      g <- studio_girafe(plot_timecourse(o[0, ], tr, trajectory_segments(o[0, ], dates, trait), trait, character(), e)); nchar(g$x$html) }, reps = 3))
  # Size of the SVG payload the browser receives for the focus-date scatter and all-date scatter.
  svg_focus <- nchar(studio_girafe(plot_scatter(od, trait, "pai_m2_m2", "side", character(), e))$x$html)
  svg_all <- if (nrow(o) <= 20000) nchar(studio_girafe(plot_scatter(o, trait, "pai_m2_m2", "side", character(), e))$x$html) else NA
  out <- do.call(rbind, lapply(names(res), function(k) data.frame(dataset = label, step = k, median_ms = round(res[[k]][1], 1),
                                                                     max_ms = round(res[[k]][2], 1))))
  meta <- data.frame(dataset = label, rows = nrow(o), dates = length(dates), traits = nrow(e$traits),
                     focus_date_rows = nrow(od), load_s = round(t_load, 2),
                     obs_object_mb = round(as.numeric(utils::object.size(o)) / 2^20, 1),
                     rss_before_mb = round(rss0), rss_after_load_mb = round(rss1),
                     svg_focus_scatter_kb = round(svg_focus / 1024), svg_all_dates_scatter_kb = round(svg_all / 1024))
  list(steps = out, meta = meta)
}

cat("R", R.version.string, "| cores", parallel::detectCores(), "|", format(Sys.time()), "\n")
a <- run(file.path(STUDIO_DIR, "data", "synthetic", "SYNTHETIC_Alfalfa_2026"), "normal (synthetic)")
b <- if (dir.exists(scale_dir)) run(scale_dir, "scale (~100k rows)") else NULL
meta <- rbind(a$meta, b$meta); steps <- rbind(a$steps, b$steps)
print(meta, row.names = FALSE)
w <- reshape(steps[, c("dataset", "step", "median_ms")], idvar = "step", timevar = "dataset", direction = "wide")
names(w) <- sub("median_ms\\.", "", names(w)); print(w, row.names = FALSE)
dir.create(file.path(STUDIO_DIR, "bench", "out"), showWarnings = FALSE)
write.csv(meta, file.path(STUDIO_DIR, "bench", "out", "server_meta.csv"), row.names = FALSE)
write.csv(steps, file.path(STUDIO_DIR, "bench", "out", "server_steps.csv"), row.names = FALSE)
