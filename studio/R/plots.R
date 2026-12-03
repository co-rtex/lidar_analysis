# Figure builders. Each returns a plain ggplot object (exportable as PNG/SVG/PDF) built with
# ggiraph interactive geoms; wrap with studio_girafe() for the app. data_id is always the
# observation id (.obs_id), so a click anywhere selects the same observation everywhere.

obs_tooltip <- function(df, traits = character()) {
  esc <- htmltools::htmlEscape
  lines <- paste0("<b>", esc(df$.target_label), "</b> · side ", esc(df$side), "<br>",
                  esc(df$date), " · pass ", esc(df$scan_name))
  if ("breeder_id" %in% names(df)) {
    lines <- paste0(lines, ifelse(is.na(df$breeder_id), "<br><i>unmapped (not in plot key)</i>",
                                  paste0("<br>", esc(df$breeder_id))))
  }
  for (t in traits) {
    v <- df[[t]]
    lines <- paste0(lines, "<br>", esc(trait_axis_label(t)), ": ",
                    ifelse(is.nan(v) | is.infinite(v), "non-finite", ifelse(is.na(v), "missing", signif(v, 4))))
  }
  ifelse(df$.dup_count > 1, paste0(lines, "<br><b>duplicate key (", df$.dup_count, " rows)</b>"), lines)
}

group_values <- function(df, by) {
  if (is.null(by) || by == "none") return(rep("All", nrow(df)))
  if (by == ".mapped_label") return(ifelse(df$.mapped, "mapped", "unmapped"))
  g <- as.character(df[[by]]); g[is.na(g)] <- "(not recorded)"; g
}

excluded_note <- function(n_total, n_plotted) {
  if (n_total == n_plotted) sprintf("n = %d", n_plotted)
  else sprintf("n = %d plotted · %d without a finite value not shown", n_plotted, n_total - n_plotted)
}

#' Scatter of two traits. Each point is one observation.
plot_scatter <- function(df, x, y, by = "side", selected = character(), exp = NULL, fit = FALSE) {
  ok <- is.finite(df[[x]]) & is.finite(df[[y]])
  d <- df[ok, , drop = FALSE]
  d$.grp <- group_values(d, by); d$.x <- d[[x]]; d$.y <- d[[y]]
  d$.tip <- obs_tooltip(d, unique(c(x, y)))
  d$.sel <- d$.obs_id %in% selected
  any_sel <- any(d$.sel)
  p <- ggplot2::ggplot(d, ggplot2::aes(.x, .y)) +
    ggiraph::geom_point_interactive(
      ggplot2::aes(colour = .grp, shape = side, data_id = .obs_id, tooltip = .tip),
      size = 2.3, alpha = if (any_sel) FADED_ALPHA else 0.85)
  if (fit && nrow(d) >= 3) {
    f <- ols_fit(d$.x, d$.y)
    if (is.finite(f$slope)) p <- p + ggplot2::geom_abline(slope = f$slope, intercept = f$intercept,
                                                          colour = INK, linewidth = 0.6, linetype = "22")
  }
  if (any_sel) {
    p <- p + ggiraph::geom_point_interactive(
      data = d[d$.sel, ], ggplot2::aes(fill = .grp, shape = side, data_id = .obs_id, tooltip = .tip),
      size = 3.4, colour = SELECT_RING, stroke = 0.9, show.legend = FALSE) +
      ggplot2::scale_shape_manual(values = c(left = 21, right = 24), name = "Side") +
      scale_group_colour(by, d$.grp, "fill")
  } else {
    p <- p + ggplot2::scale_shape_manual(values = SIDE_SHAPES, name = "Side")
  }
  pc <- pair_correlation(d$.x, d$.y)
  p + scale_group_colour(by, d$.grp, "colour") +
    ggplot2::labs(x = trait_axis_label(x), y = trait_axis_label(y),
                  subtitle = paste0(excluded_note(nrow(df), nrow(d)),
                                    if (is.finite(pc$r)) sprintf(" · Pearson r = %.3f", pc$r) else ""),
                  caption = if (!is.null(exp)) figure_caption(exp, "observation (one side of one plant on one date)")) +
    theme_studio()
}

#' Histogram; grouping becomes small multiples (no stacking). Selected values are marked
#' with ticks below the bars.
plot_histogram <- function(df, x, by = "none", selected = character(), exp = NULL, bins = 30) {
  d <- df[is.finite(df[[x]]), , drop = FALSE]
  d$.grp <- group_values(d, by); d$.x <- d[[x]]
  p <- ggplot2::ggplot(d, ggplot2::aes(.x)) +
    ggplot2::geom_histogram(bins = bins, fill = CATEGORICAL[1], colour = SURFACE, linewidth = 0.3, alpha = 0.9)
  sel <- d[d$.obs_id %in% selected, , drop = FALSE]
  if (nrow(sel)) {
    sel$.tip <- obs_tooltip(sel, x)
    p <- p + ggiraph::geom_rug_interactive(data = sel, ggplot2::aes(.x, data_id = .obs_id, tooltip = .tip),
                                           colour = SELECT_RING, linewidth = 0.9, length = ggplot2::unit(0.06, "npc"))
  }
  if (by != "none") p <- p + ggplot2::facet_wrap(~.grp, ncol = 1, scales = "free_y")
  p + ggplot2::labs(x = trait_axis_label(x), y = "Observations",
                    subtitle = paste0(excluded_note(nrow(df), nrow(d)), if (nrow(sel)) " · ticks = selected" else ""),
                    caption = if (!is.null(exp)) figure_caption(exp, "observation")) +
    theme_studio()
}

#' Box plot by group with every observation shown (deterministic jitter). Boxes use
#' ggplot's type-7 quantiles and 1.5 IQR whiskers, the same rule as the report's fences.
plot_box <- function(df, y, by = "side", selected = character(), exp = NULL) {
  if (is.null(by) || by == "none") by <- "none"
  d <- df[is.finite(df[[y]]), , drop = FALSE]
  d$.grp <- group_values(d, by); d$.y <- d[[y]]
  d$.tip <- obs_tooltip(d, y); d$.sel <- d$.obs_id %in% selected
  any_sel <- any(d$.sel)
  jit <- ggplot2::position_jitter(width = 0.18, height = 0, seed = 1)
  p <- ggplot2::ggplot(d, ggplot2::aes(.grp, .y)) +
    ggplot2::geom_boxplot(outlier.shape = NA, fill = "#EEF0E8", colour = MUTED, width = 0.55, linewidth = 0.4) +
    ggiraph::geom_point_interactive(ggplot2::aes(colour = .grp, data_id = .obs_id, tooltip = .tip, shape = side),
                                    position = jit, size = 1.9, alpha = if (any_sel) FADED_ALPHA else 0.75)
  if (any_sel) {
    p <- p + ggiraph::geom_point_interactive(data = d[d$.sel, ], ggplot2::aes(data_id = .obs_id, tooltip = .tip, shape = side),
                                             position = jit, size = 3.2, colour = SELECT_RING, show.legend = FALSE)
  }
  p + scale_group_colour(by, d$.grp, "colour") + ggplot2::scale_shape_manual(values = SIDE_SHAPES, name = "Side") +
    ggplot2::guides(colour = if (by %in% c("none", "side")) "none" else "legend") +
    ggplot2::labs(x = if (by == "none") NULL else by_label(by), y = trait_axis_label(y),
                  subtitle = excluded_note(nrow(df), nrow(d)),
                  caption = if (!is.null(exp)) figure_caption(exp, "observation")) +
    theme_studio()
}

#' Field-map geometry. One tile per position; each tile is split into a left half and a right
#' half for the two observation sides. Duplicate observations split their half vertically.
#' Expected-but-missing targets (from the plot key) are returned separately.
field_map_layout <- function(obs_date, plot_key) {
  use_key <- !is.null(plot_key) && nrow(plot_key) > 0
  d <- if (use_key) obs_date[obs_date$.mapped, , drop = FALSE] else obs_date[!is.na(obs_date$.row), , drop = FALSE]
  d$.gx <- if (use_key) d$breeder_row else d$.row
  d$.gy <- if (use_key) d$breeder_range else d$.position
  if (nrow(d)) {
    k <- stats::ave(seq_len(nrow(d)), paste(d$.target_uid, d$side), FUN = seq_along)
    n <- stats::ave(seq_len(nrow(d)), paste(d$.target_uid, d$side), FUN = length)
    left <- d$side == "left"
    d$xmin <- ifelse(left, d$.gx - 0.46, d$.gx + 0.02); d$xmax <- ifelse(left, d$.gx - 0.02, d$.gx + 0.46)
    d$ymin <- d$.gy - 0.45 + (k - 1) * 0.9 / n; d$ymax <- d$.gy - 0.45 + k * 0.9 / n
  }
  tiles <- if (use_key) data.frame(gx = as.integer(plot_key$breeder_row), gy = as.integer(plot_key$breeder_range),
                                   target_id = plot_key$target_id, breeder_id = plot_key$breeder_id)
           else unique(data.frame(gx = d$.gx, gy = d$.gy, target_id = d$target_id, breeder_id = NA))
  tiles$observed <- tiles$target_id %in% obs_date$target_id
  # Sides with no observation for targets that were observed from the other side.
  seen <- unique(paste(d$target_id, d$side))
  gaps <- do.call(rbind, lapply(c("left", "right"), function(s) {
    t <- tiles[tiles$observed & !(paste(tiles$target_id, s) %in% seen), , drop = FALSE]
    if (!nrow(t)) return(NULL)
    data.frame(gx = t$gx, gy = t$gy, target_id = t$target_id, side = s)
  }))
  if (is.null(gaps)) gaps <- data.frame(gx = numeric(), gy = numeric(), target_id = character(), side = character())
  list(obs = d, tiles = tiles, side_gaps = gaps, layout = if (use_key) "plot key (breeder row × range)" else
         "LiDAR row × position (no plot key: provisional layout)",
       xlab = if (use_key) "Breeder row" else "LiDAR row", ylab = if (use_key) "Breeder range" else "Position")
}

plot_field_map <- function(layout, fill = "height_m", fill_type = c("trait", "qc"), selected = character(),
                           exp = NULL) {
  fill_type <- match.arg(fill_type)
  d <- layout$obs; tiles <- layout$tiles
  d$.tip <- obs_tooltip(d, if (fill_type == "trait") fill else character())
  if (fill_type == "qc") d$.tip <- paste0(d$.tip, "<br>QC: ", d$.qc_status)
  d$.fill <- if (fill_type == "trait") ifelse(is.finite(d[[fill]]), d[[fill]], NA_real_) else
    factor(d$.qc_status, levels = QC_STATUS_LEVELS)
  miss <- tiles[!tiles$observed, , drop = FALSE]
  gaps <- layout$side_gaps
  p <- ggplot2::ggplot() +
    ggplot2::geom_rect(data = tiles, ggplot2::aes(xmin = gx - 0.48, xmax = gx + 0.48, ymin = gy - 0.47, ymax = gy + 0.47),
                       fill = NA, colour = "#D8DACF", linewidth = 0.25)
  if (nrow(gaps)) {
    p <- p + ggplot2::geom_rect(data = gaps, ggplot2::aes(xmin = ifelse(side == "left", gx - 0.46, gx + 0.02),
                                                          xmax = ifelse(side == "left", gx - 0.02, gx + 0.46),
                                                          ymin = gy - 0.45, ymax = gy + 0.45),
                                fill = NOT_OBSERVED_FILL, colour = NA)
  }
  p <- p +
    ggiraph::geom_rect_interactive(data = d, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
                                                          fill = .fill, data_id = .obs_id, tooltip = .tip),
                                   colour = SURFACE, linewidth = 0.2)
  if (nrow(miss)) {
    miss$.tip <- paste0("<b>Expected, not observed</b><br>", miss$target_id, "<br>", miss$breeder_id)
    p <- p + ggiraph::geom_rect_interactive(data = miss, ggplot2::aes(xmin = gx - 0.46, xmax = gx + 0.46, ymin = gy - 0.45,
                                                                      ymax = gy + 0.45, tooltip = .tip),
                                            fill = NA, colour = "#8C8F86", linetype = "22", linewidth = 0.35) +
      ggplot2::geom_text(data = miss, ggplot2::aes(gx, gy), label = "×", colour = "#8C8F86", size = 3.2)
  }
  sel <- d[d$.obs_id %in% selected, , drop = FALSE]
  if (nrow(sel)) {
    p <- p + ggiraph::geom_rect_interactive(data = sel, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
                                                                     data_id = .obs_id, tooltip = .tip),
                                            fill = NA, colour = SELECT_RING, linewidth = 0.9)
  }
  p <- p + if (fill_type == "trait") scale_sequential(trait_axis_label(fill)) else
    ggplot2::scale_fill_manual(values = QC_COLOURS, name = "QC status", drop = TRUE, na.value = "#FFFFFF")
  p + ggplot2::scale_x_continuous(breaks = sort(unique(tiles$gx)), expand = ggplot2::expansion(add = 0.3)) +
    ggplot2::scale_y_continuous(breaks = sort(unique(tiles$gy)), expand = ggplot2::expansion(add = 0.3)) +
    ggplot2::coord_equal(ratio = 0.55) +
    ggplot2::labs(x = layout$xlab, y = layout$ylab,
                  subtitle = paste0("Layout: ", layout$layout, " · tile halves = left / right side",
                                    if (nrow(miss)) sprintf(" · × = %d expected, not observed", nrow(miss)) else ""),
                  caption = if (!is.null(exp)) figure_caption(exp, "observation")) +
    theme_studio() + ggplot2::theme(panel.grid.major = ggplot2::element_blank())
}

#' Time course: group trend (mean ± 1 SE, unit = observation) over individual trajectories.
plot_timecourse <- function(obs, trend, segments, trait, selected_series = character(), exp = NULL,
                            show_individuals = TRUE) {
  p <- ggplot2::ggplot()
  if (show_individuals && nrow(segments)) {
    p <- p + ggplot2::geom_segment(data = segments[!(segments$.series_id %in% selected_series), ],
                                   ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
                                   colour = "#B9BDB2", linewidth = 0.25, alpha = 0.6)
  }
  d <- obs[is.finite(obs[[trait]]), , drop = FALSE]
  d$.y <- d[[trait]]; d$.tip <- obs_tooltip(d, trait)
  if (show_individuals) {
    p <- p + ggiraph::geom_point_interactive(data = d, ggplot2::aes(.date, .y, data_id = .obs_id, tooltip = .tip),
                                             colour = "#A7AC9F", size = 0.9, alpha = 0.6)
  }
  trend$.tip <- sprintf("<b>%s</b> %s<br>mean %.4g ± SE %.3g<br>n = %d observations", htmltools::htmlEscape(trend$group),
                        trend$date, trend$mean, trend$se, trend$n)
  grp_by <- if (length(unique(trend$group)) > 1) "group" else NULL
  p <- p + ggplot2::geom_errorbar(data = trend, ggplot2::aes(x = .date, ymin = mean - se, ymax = mean + se, colour = group),
                                  width = 1.2, linewidth = 0.5) +
    ggplot2::geom_line(data = trend[trend$n > 0, ], ggplot2::aes(.date, mean, colour = group), linewidth = 1) +
    ggiraph::geom_point_interactive(data = trend, ggplot2::aes(.date, mean, colour = group, tooltip = .tip, data_id = paste0("trend|", group, "|", date)),
                                    size = 2.6)
  sel_seg <- segments[segments$.series_id %in% selected_series, , drop = FALSE]
  sel_pts <- d[d$.series_id %in% selected_series, , drop = FALSE]
  if (nrow(sel_seg)) p <- p + ggplot2::geom_segment(data = sel_seg, ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
                                                    colour = SELECT_RING, linewidth = 0.9)
  if (nrow(sel_pts)) p <- p + ggiraph::geom_point_interactive(data = sel_pts, ggplot2::aes(.date, .y, data_id = .obs_id, tooltip = .tip, shape = side),
                                                              colour = SELECT_RING, size = 2.6) +
    ggplot2::scale_shape_manual(values = SIDE_SHAPES, name = "Selected side")
  ng <- length(unique(trend$group))
  pal <- if (ng == 2 && all(sort(unique(trend$group)) == c("left", "right"))) SIDE_COLOURS else
    stats::setNames(CATEGORICAL[seq_len(min(ng, 6))], sort(unique(trend$group))[seq_len(min(ng, 6))])
  p + ggplot2::scale_colour_manual(values = pal, name = NULL, guide = if (ng > 1) "legend" else "none") +
    ggplot2::labs(x = NULL, y = trait_axis_label(trait),
                  subtitle = "Group mean ± 1 SE (unit = observation) · grey = individual series, gaps not bridged",
                  caption = if (!is.null(exp)) figure_caption(exp, "observation; series = target + side")) +
    theme_studio()
}

#' Ground truth (X) vs LiDAR (Y). Fits per side plus pooled.
plot_groundtruth <- function(pairs, fits, gt_trait, lidar_trait, selected = character(), exp = NULL,
                             residuals = FALSE) {
  d <- pairs
  d$.tip <- sprintf("<b>%s</b> side %s<br>%s<br>GT %s = %.4g<br>LiDAR %s = %.4g", d$target_id, d$side,
                    d$breeder_id, gt_trait, d$x, lidar_trait, d$y)
  d$.sel <- d$.obs_id %in% selected
  if (residuals) {
    d$.r <- NA_real_
    for (s in unique(d$side)) {
      f <- ols_fit(d$x[d$side == s], d$y[d$side == s])
      d$.r[d$side == s] <- ols_residuals(f, d$x[d$side == s], d$y[d$side == s])
    }
    p <- ggplot2::ggplot(d, ggplot2::aes(x, .r)) + ggplot2::geom_hline(yintercept = 0, colour = MUTED, linewidth = 0.4) +
      ggiraph::geom_point_interactive(ggplot2::aes(colour = side, shape = side, data_id = .obs_id, tooltip = .tip),
                                      size = 2.3, alpha = if (any(d$.sel)) FADED_ALPHA else 0.85)
    if (any(d$.sel)) p <- p + ggplot2::geom_point(data = d[d$.sel, ], ggplot2::aes(x, .r, shape = side), size = 3.4, colour = SELECT_RING)
    return(p + ggplot2::scale_colour_manual(values = SIDE_COLOURS, name = "Side") +
             ggplot2::scale_shape_manual(values = SIDE_SHAPES, name = "Side") +
             ggplot2::labs(x = paste("Ground truth:", gt_trait), y = paste("Residual (LiDAR - fit), per-side fit:", lidar_trait),
                           caption = if (!is.null(exp)) figure_caption(exp, "paired observation")) + theme_studio())
  }
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y)) +
    ggiraph::geom_point_interactive(ggplot2::aes(colour = side, shape = side, data_id = .obs_id, tooltip = .tip),
                                    size = 2.4, alpha = if (any(d$.sel)) FADED_ALPHA else 0.85)
  for (i in seq_len(nrow(fits))) {
    f <- fits[i, ]
    if (!is.finite(f$slope)) next
    side <- sub("^side ", "", f$scope)
    col <- if (side %in% names(SIDE_COLOURS)) SIDE_COLOURS[[side]] else INK
    p <- p + ggplot2::geom_abline(slope = f$slope, intercept = f$intercept, colour = col,
                                  linetype = if (startsWith(f$scope, "pooled")) "22" else "solid", linewidth = 0.7)
  }
  if (any(d$.sel)) p <- p + ggplot2::geom_point(data = d[d$.sel, ], ggplot2::aes(x, y, shape = side), size = 3.6, colour = SELECT_RING)
  p + ggplot2::scale_colour_manual(values = SIDE_COLOURS, name = "Side") +
    ggplot2::scale_shape_manual(values = SIDE_SHAPES, name = "Side") +
    ggplot2::labs(x = paste("Ground truth:", gt_trait), y = paste("LiDAR:", trait_axis_label(lidar_trait)),
                  subtitle = "Solid: per-side OLS fit. Dashed: pooled fit (the offline report's behaviour).",
                  caption = if (!is.null(exp)) figure_caption(exp, "paired observation (GT record × one LiDAR side)")) +
    theme_studio()
}

#' Wrap a ggplot for Shiny with consistent interaction options.
studio_girafe <- function(p, selected = character(), width = 9, height = 5.2, selection = "multiple") {
  ggiraph::girafe(ggobj = p, width_svg = width, height_svg = height,
                  options = list(
                    ggiraph::opts_selection(type = selection, selected = selected, only_shiny = TRUE,
                                            css = "stroke:#111111;stroke-width:1.6px;"),
                    ggiraph::opts_hover(css = "stroke:#111111;stroke-width:1.2px;cursor:pointer;"),
                    ggiraph::opts_tooltip(css = paste0("background:#1E2420;color:#F7F6F1;padding:6px 9px;border-radius:4px;",
                                                       "font-size:12px;line-height:1.35;max-width:320px;"), opacity = 0.95),
                    ggiraph::opts_toolbar(saveaspng = FALSE, position = "topright",
                                          hidden = c("lasso_deselect", "zoom_onoff", "zoom_reset", "zoom_rect")),
                    ggiraph::opts_zoom(min = 1, max = 1),
                    ggiraph::opts_sizing(rescale = TRUE)))
}
