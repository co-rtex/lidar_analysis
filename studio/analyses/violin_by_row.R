# Example add-on analysis: trait distribution per LiDAR row, as violins.
# Added WITHOUT editing app.R or any module: dropping this file into studio/analyses/ is enough.

register_analysis(
  id = "violin_by_row",
  title = "Violin by row",
  description = paste("Distribution of one trait per LiDAR row on the focus date, sides drawn separately.",
                      "Every observation is shown; nothing is averaged."),
  controls = function(ns, ctx) {
    shiny::tagList(
      shiny::selectInput(ns("trait"), "Trait", choices = ctx$trait_choices, selected = ctx$trait),
      shiny::checkboxInput(ns("split_sides"), "Separate sides", TRUE))
  },
  compute = function(obs, input, ctx) {
    trait <- input$trait %||% ctx$trait
    d <- obs[!is.na(obs$.row), , drop = FALSE]
    rows <- sort(unique(d$.row))
    summ <- do.call(rbind, lapply(rows, function(r) {
      parts <- if (isTRUE(input$split_sides)) split(d[d$.row == r, ], d$side[d$.row == r]) else list(both = d[d$.row == r, ])
      do.call(rbind, lapply(names(parts), function(s) cbind(row = r, side = s, trait_summary(parts[[s]][[trait]]))))
    }))
    list(obs = d, trait = trait, summary = summ, split = isTRUE(input$split_sides))
  },
  plot = function(res, input, ctx) {
    d <- res$obs[is.finite(res$obs[[res$trait]]), , drop = FALSE]
    # Same empty-state guard as the other views. Without it an empty plot reaches ggplot2 and the manual
    # side scale warns "No shared levels found" (e.g. briefly while the experiment changes and the old focus
    # date no longer exists, or when the trait has no finite value on the focus date).
    shiny::validate(shiny::need(nrow(d) > 0, paste0("No finite ", res$trait, " values with a LiDAR row on this date ",
                                                    "with the current filters.")))
    d$.y <- d[[res$trait]]; d$.rowf <- factor(d$.row); d$.tip <- obs_tooltip(d, res$trait)
    d$.side <- if (res$split) d$side else "both"
    dodge <- ggplot2::position_dodge(width = 0.8)
    p <- ggplot2::ggplot(d, ggplot2::aes(.rowf, .y, fill = .side)) +
      ggplot2::geom_violin(position = dodge, colour = NA, alpha = 0.55, scale = "width", drop = FALSE) +
      ggiraph::geom_point_interactive(ggplot2::aes(colour = .side, data_id = .obs_id, tooltip = .tip),
                                      position = ggplot2::position_jitterdodge(jitter.width = 0.12, dodge.width = 0.8, seed = 3),
                                      size = 1.1, alpha = 0.8)
    sel <- d[d$.obs_id %in% ctx$selected, , drop = FALSE]
    if (nrow(sel)) p <- p + ggplot2::geom_point(data = sel, ggplot2::aes(.rowf, .y), colour = SELECT_RING, size = 3, shape = 1, stroke = 1.1)
    vals <- c(SIDE_COLOURS, both = CATEGORICAL[1])
    p + ggplot2::scale_fill_manual(values = vals, name = "Side") + ggplot2::scale_colour_manual(values = vals, guide = "none") +
      ggplot2::labs(x = "LiDAR row", y = trait_axis_label(res$trait),
                    caption = figure_caption(ctx$exp, "observation")) + theme_studio()
  },
  table = function(res) {
    s <- res$summary
    s[, c("row", "side", "n", "n_missing", "n_nonfinite", "mean", "sd", "median", "q1", "q3", "min", "max")]
  })
