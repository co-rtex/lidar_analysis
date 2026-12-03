# Deterministic synthetic dataset generator for the LiDAR Research Studio prototype.
#
# EVERYTHING THIS SCRIPT WRITES IS SYNTHETIC. No value is a measurement.
# Files mirror the pipeline's output formats (results.csv, plot_key.csv,
# scan_metadata/experiment_config.snapshot.yaml, state.yaml) so the Studio can
# be exercised end to end without touching real research data.
#
# Usage (from the repository root):
#   Rscript studio/data-raw/make_synthetic.R                 # normal dataset -> studio/data/synthetic
#   Rscript studio/data-raw/make_synthetic.R --scale <dir>   # ~100,000-row benchmark dataset
#
# Determinism: a fixed seed and a fixed RNG kind; no timestamps are written.

suppressPackageStartupMessages(library(yaml))

SEED <- 20261203L

fmt_num <- function(x, digits = 2) {
  # Mirrors the pipeline's float_format="%.2f" (central_runner.py L781-783):
  # NaN -> empty field, +/-Inf -> "inf"/"-inf".
  out <- sprintf(paste0("%.", digits, "f"), x)
  out[is.na(x)] <- ""
  out[is.infinite(x) & x > 0] <- "inf"
  out[is.infinite(x) & x < 0] <- "-inf"
  out
}

logistic <- function(t, hmax, k, t0) hmax / (1 + exp(-k * (t - t0)))

day_of_year <- function(date_name) as.integer(format(as.Date(gsub("_", "-", date_name)), "%j"))

#' Build one synthetic experiment.
#' @param n_rows,n_pos LiDAR rows and plant positions per row.
#' @param dates measurement dates, YYYY_MM_DD.
#' @param extra_traits number of additional synthetic numeric traits (scale test).
#' @param inject whether to inject the documented defects (normal dataset only).
make_experiment <- function(out_root, experiment, n_rows, n_pos, dates,
                            extra_traits = 0L, inject = TRUE, base_config = NULL) {
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  set.seed(SEED)
  exp_dir <- file.path(out_root, experiment)
  dir.create(exp_dir, recursive = TRUE, showWarnings = FALSE)

  # ---- Field design: breeder grid, genotypes, treatments (all synthetic) ----
  n_geno <- max(4L, floor(n_rows * n_pos / 4))
  key <- expand.grid(lidar_position = seq_len(n_pos), lidar_row = seq_len(n_rows))
  key$breeder_row <- 100L + key$lidar_row          # plot_id.yaml anchor 101, direction +1
  key$breeder_range <- 4L + key$lidar_position     # ranges start at 5
  key$breeder_id <- sprintf("SYN-%03d-%03d", key$breeder_row, key$breeder_range)
  key$target_id <- sprintf("%d_plant_%d", key$lidar_row, key$lidar_position)
  key$lidar_id <- sprintf("%d-%d", key$lidar_row, key$lidar_position)
  key$target_type <- "plant"
  key$genotype <- sprintf("G%03d", sample(rep(seq_len(n_geno), length.out = nrow(key))))
  key$treatment <- ifelse(key$lidar_row <= ceiling(n_rows / 2), "control", "thinned")
  key$rep <- ((key$lidar_position - 1L) %/% max(1L, n_pos %/% 4L)) + 1L

  plot_key <- key[, c("target_id", "lidar_id", "breeder_id", "breeder_row", "breeder_range",
                      "lidar_row", "lidar_position", "target_type")]
  write.csv(plot_key, file.path(exp_dir, "plot_key.csv"), row.names = FALSE, quote = FALSE)
  write.csv(key[, c("breeder_id", "genotype", "treatment", "rep")],
            file.path(exp_dir, "field_design.csv"), row.names = FALSE, quote = FALSE)

  # Per-genotype growth parameters
  geno_ids <- sort(unique(key$genotype))
  gp <- data.frame(genotype = geno_ids,
                   hmax = runif(length(geno_ids), 0.55, 0.95),
                   k = runif(length(geno_ids), 0.06, 0.12),
                   t0 = runif(length(geno_ids), 140, 160))

  # Observed targets also include unmapped border plants (not in plot_key)
  targets <- key[, c("lidar_row", "lidar_position", "target_id", "genotype", "treatment")]
  if (inject) {
    border <- data.frame(lidar_row = c(1L, n_rows), lidar_position = n_pos + 1L,
                         target_id = sprintf("%d_plant_%d", c(1L, n_rows), n_pos + 1L),
                         genotype = geno_ids[1], treatment = "border")
    targets <- rbind(targets, border)
  }
  targets <- merge(targets, gp, by = "genotype", all.x = TRUE, sort = FALSE)
  targets$plant_effect <- rnorm(nrow(targets), 0, 0.03)

  # ---- Passes: alley a (1..n_rows-1) sees row a+1 on the left, row a on the right.
  # Rows 1 and n_rows are therefore observed from one side only.
  passes <- do.call(rbind, lapply(seq_len(n_rows - 1L), function(a)
    data.frame(alley = a, row = c(a + 1L, a), side = c("left", "right"))))

  config_base <- base_config
  rows_out <- list()
  for (di in seq_along(dates)) {
    d <- dates[[di]]
    doy <- day_of_year(d)
    obs <- merge(passes, targets, by.x = "row", by.y = "lidar_row", sort = FALSE)
    obs <- obs[order(obs$alley, obs$side, obs$lidar_position), ]
    obs$date <- d
    obs$experiment <- experiment
    obs$scan_name <- sprintf("%d&%d_1_%d_syn_%s", obs$alley + 1L, obs$alley, n_pos, d)
    obs$scan_number <- ""
    obs$plot <- sprintf("plant_%d", obs$lidar_position)
    obs$target_type <- "plant"

    n <- nrow(obs)
    trt <- ifelse(obs$treatment == "thinned", 0.88, 1.0)
    gradient <- 0.015 * (obs$row - 1) / max(1, n_rows - 1)      # gentle spatial gradient
    side_bias <- ifelse(obs$side == "right", 1.03, 1.0)          # synthetic side bias
    h_true <- pmax(0.02, logistic(doy, obs$hmax, obs$k, obs$t0) * trt + gradient + obs$plant_effect)
    obs$height_true <- h_true
    obs$height_m <- pmax(0.01, h_true * side_bias + rnorm(n, 0, 0.02))
    frac <- h_true / obs$hmax
    obs$z_pai_m2_m2 <- pmax(0, 0.4 + 3.2 * frac * trt + rnorm(n, 0, 0.15))
    obs$pai_m2_m2 <- pmax(0, obs$z_pai_m2_m2 * 0.92 + rnorm(n, 0, 0.12))
    obs$lai_even <- pmax(0, obs$z_pai_m2_m2 * 0.8 + rnorm(n, 0, 0.1))
    obs$fad_app_m2_m3 <- pmax(0, obs$z_pai_m2_m2 / pmax(0.1, obs$height_m) + rnorm(n, 0, 0.2))
    obs$points <- rpois(n, 2500 * (0.5 + h_true) * ifelse(obs$side == "left", 1.0, 0.93))
    obs$plot_length_m <- 0.30
    obs$plot_width_m <- 1.40                                    # config echo, as in the pipeline
    obs$point_density_m2 <- obs$points / (obs$plot_length_m * obs$plot_width_m)
    obs$canopy_volume_2p5d_m3 <- pmax(0, 0.42 * h_true * (0.8 + rnorm(n, 0, 0.05)))
    obs$max_spread_m <- pmax(0.05, 0.25 + 0.5 * frac + rnorm(n, 0, 0.04))
    obs$mta_deg <- pmin(89, pmax(5, 48 + 10 * (1 - frac) + rnorm(n, 0, 6)))
    obs$mta_qc_pass <- ifelse(runif(n) < 0.8, "True", "False")
    if (extra_traits > 0) {
      for (j in seq_len(extra_traits)) {
        obs[[sprintf("syn_trait_%02d", j)]] <- h_true * j + rnorm(n, 0, 0.1)
      }
    }

    if (inject) {
      # 3% of observations missing at random; whole pass missing on date 5.
      drop <- runif(n) < 0.03
      if (di == 5) drop <- drop | obs$alley == 3L
      obs <- obs[!drop, ]
      n <- nrow(obs)
      # One gross outlier per date (height x 2.5), deterministic position.
      oi <- ((di * 37L) %% n) + 1L
      obs$height_m[oi] <- obs$height_m[oi] * 2.5
      # Nonfinite and blank values
      if (di == 2) { obs$z_pai_m2_m2[5] <- NaN; obs$pai_m2_m2[6] <- Inf }
      if (di == 3) { obs$height_m[7] <- NA }
      # One duplicated observation (same identity, slightly different value)
      if (di == 2) {
        dup <- obs[10, ]
        dup$height_m <- dup$height_m + 0.04
        obs <- rbind(obs, dup)
      }
    }

    num_cols <- c("height_m", "z_pai_m2_m2", "pai_m2_m2", "lai_even", "fad_app_m2_m3",
                  "point_density_m2", "plot_length_m", "plot_width_m",
                  "canopy_volume_2p5d_m3", "max_spread_m", "mta_deg",
                  grep("^syn_trait_", names(obs), value = TRUE))
    out <- obs[, c("experiment", "date", "scan_name", "scan_number", "plot", "side",
                   "target_type", "target_id", "points", num_cols, "mta_qc_pass")]
    for (cc in num_cols) out[[cc]] <- fmt_num(out[[cc]])
    out$points <- as.character(out$points)

    date_dir <- file.path(exp_dir, d)
    dir.create(file.path(date_dir, "scan_metadata"), recursive = TRUE, showWarnings = FALSE)
    write.csv(out, file.path(date_dir, "results.csv"), row.names = FALSE, quote = FALSE, na = "")

    # Config snapshot per date; a synthetic geometry change from date 4 onward.
    if (!is.null(config_base)) {
      cfg <- config_base
      cfg$experiment_name <- experiment
      if (inject && di >= 4) cfg$analysis$ray_box$x_near_m <- 0.3
      writeLines(c("# SYNTHETIC config snapshot generated by studio/data-raw/make_synthetic.R",
                   as.yaml(cfg)),
                 file.path(date_dir, "scan_metadata", "experiment_config.snapshot.yaml"))
    }
    state <- list(experiment_name = experiment, date = d, status = "complete",
                  last_rerun_status = if (inject && di == 5) "failed" else "success",
                  last_error = if (inject && di == 5) "SYNTHETIC: simulated rerun failure for QC demonstration" else NULL)
    writeLines(as.yaml(state), file.path(date_dir, "state.yaml"))
    rows_out[[d]] <- obs
  }

  # ---- Synthetic ground truth (manual height in cm) on dates 3 and 6 ----
  if (inject) {
    gt_dir <- file.path(exp_dir, "groundtruth")
    dir.create(gt_dir, showWarnings = FALSE)
    for (di in intersect(c(3L, 6L), seq_along(dates))) {
      d <- dates[[di]]
      o <- rows_out[[d]]
      o <- o[!duplicated(o$target_id) & o$treatment != "border", ]
      o <- merge(o, key[, c("target_id", "breeder_id", "breeder_row", "breeder_range")], by = "target_id")
      gt <- data.frame(breeder_id = o$breeder_id, breeder_row = o$breeder_row,
                       breeder_range = o$breeder_range,
                       date = gsub("_", "-", d),
                       height_cm = round(100 * o$height_true + rnorm(nrow(o), 0, 2.5), 1))
      gt <- gt[order(gt$breeder_row, gt$breeder_range), ]
      # Ambiguity: the same plot recorded twice with different values
      amb <- gt[c(3, 11), ]; amb$height_cm <- amb$height_cm + c(6, -5)
      # Unmatched: plots that do not exist in the plot key
      extra <- data.frame(breeder_id = c("SYN-999-001", "SYN-999-002", "SYN-999-003"),
                          breeder_row = 999L, breeder_range = 1:3, date = gsub("_", "-", d),
                          height_cm = c(40.2, 51.7, 38.9))
      gt <- rbind(gt, amb, extra)
      gt$height_cm[8] <- NA
      write.csv(gt, file.path(gt_dir, sprintf("SYNTHETIC_height_%s.csv", d)),
                row.names = FALSE, quote = FALSE, na = "")
    }
  }

  manifest <- list(
    origin = "synthetic",
    label = "SYNTHETIC DATA - generated, not measured",
    generator = "studio/data-raw/make_synthetic.R",
    seed = SEED,
    description = paste(
      "Synthetic alfalfa-like experiment. Logistic growth per genotype, a thinning",
      "treatment, a spatial gradient and a +3% right-side bias. Injected defects:",
      if (inject) "3% missing observations, one missing pass (date 5), one 2.5x height outlier per date,",
      if (inject) "NaN/Inf/blank cells, one duplicated observation (date 2), two unmapped border",
      if (inject) "plants, a config change from date 4, ambiguous and unmatched ground truth." else ""),
    rows = n_rows, positions = n_pos, dates = as.list(dates))
  writeLines(as.yaml(manifest), file.path(exp_dir, "dataset.yaml"))
  invisible(exp_dir)
}

main <- function(args = commandArgs(trailingOnly = TRUE)) {
  script_path <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
  studio_dir <- normalizePath(file.path(dirname(script_path), ".."))
  repo_cfg <- file.path(studio_dir, "..", "experiment_config.yaml")
  base_cfg <- if (file.exists(repo_cfg)) yaml::read_yaml(repo_cfg) else NULL

  if (length(args) >= 2 && args[[1]] == "--scale") {
    out <- args[[2]]
    # 25 dates x 50 rows x 41 positions x ~2 sides ~= 100,000 observations, 30 traits
    dates <- format(seq(as.Date("2026-05-01"), by = "4 days", length.out = 25), "%Y_%m_%d")
    make_experiment(out, "SYNTHETIC_Scale_100k", n_rows = 50L, n_pos = 41L,
                    dates = dates, extra_traits = 19L, inject = FALSE, base_config = base_cfg)
    message("Scale dataset written to ", out)
    return(invisible())
  }
  out <- file.path(studio_dir, "data", "synthetic")
  unlink(out, recursive = TRUE)
  dates <- c("2026_05_14", "2026_05_21", "2026_05_28", "2026_06_04", "2026_06_11", "2026_06_18")
  make_experiment(out, "SYNTHETIC_Alfalfa_2026", n_rows = 8L, n_pos = 20L,
                  dates = dates, base_config = base_cfg)
  message("Synthetic dataset written to ", out)
}

if (sys.nframe() == 0L) main()
