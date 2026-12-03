# Quality control. Every flag is descriptive; no observation is deleted or edited.

qc_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class = "view-head", shiny::h4("Quality control"),
               shiny::p(class = "muted", "Flags help you look; they do not decide. Outliers stay in every table, figure and export.")),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(bslib::card_header("Coverage by date"),
                  shiny::p(class = "muted small", "Missing = expected in plot_key.csv but no observation. Two sides per interior target are expected and are NOT duplicates; 'duplicate rows' share the full observation key."),
                  DT::DTOutput(ns("coverage"))),
      bslib::card(bslib::card_header(shiny::textOutput(ns("dist_title"), inline = TRUE)),
                  ggiraph::girafeOutput(ns("dist"), height = "330px"))),
    bslib::card(
      bslib::card_header(shiny::textOutput(ns("flags_title"), inline = TRUE)),
      shiny::div(class = "control-strip",
        shiny::selectInput(ns("trait"), "Trait", choices = NULL, width = "220px"),
        shiny::radioButtons(ns("scope"), "Dates", c("Focus date" = "focus", "All dates in scope" = "scope"), inline = TRUE),
        shiny::checkboxGroupInput(ns("status"), "Show", choices = QC_STATUS_LEVELS[-1],
                                  selected = QC_STATUS_LEVELS[-1], inline = TRUE)),
      shiny::p(class = "muted small", "Outlier = outside Tukey fences (q1 − 1.5·IQR, q3 + 1.5·IQR) computed per date across all observations of that date, as in the offline report. Click rows to select."),
      DT::DTOutput(ns("flags"))),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(bslib::card_header("Paired-pass point balance (focus date)"),
                  shiny::p(class = "muted small", "Per pass: total points on the left vs right side, mapped windows only. Ratio = smaller / larger (1 = balanced). Same rule as the offline report."),
                  shiny::uiOutput(ns("balance_summary")), DT::DTOutput(ns("balance"))),
      bslib::card(bslib::card_header("Processing state per date"), DT::DTOutput(ns("processing")))))
}

qc_server <- function(id, ctx) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observeEvent(ctx$exp(), {
      tc <- trait_choices(ctx$exp()$traits)
      shiny::updateSelectInput(session, "trait", choices = tc, selected = if ("height_m" %in% tc) "height_m" else unname(tc[1]))
    })
    shiny::observeEvent(ctx$trait(), shiny::updateSelectInput(session, "trait", selected = ctx$trait()), ignoreInit = TRUE)

    output$coverage <- DT::renderDT({
      e <- ctx$exp(); cv <- coverage_by_date(ctx$obs_scope(), e$plot_key, ctx$scope_dates())
      names(cv) <- c("date", "rows", "expected", "observed", "missing", "unmapped", "two sides", "dup rows", "passes")
      DT::datatable(cv, rownames = FALSE, class = "compact", options = list(dom = "t", pageLength = 100, scrollX = TRUE))
    })
    flagged <- shiny::reactive({
      shiny::req(input$trait)
      o <- if (input$scope == "focus") ctx$obs_focus() else ctx$obs_scope()
      qc_flags(o, input$trait)
    })
    output$dist_title <- shiny::renderText(sprintf("%s by date, outliers marked", trait_axis_label(input$trait)))
    dist_gg <- shiny::reactive({
      o <- qc_flags(ctx$obs_scope(), input$trait); o <- o[is.finite(o[[input$trait]]), ]
      shiny::validate(shiny::need(nrow(o) > 0, "No finite values."))
      o$.y <- o[[input$trait]]; o$.tip <- paste0(obs_tooltip(o, input$trait), "<br>QC: ", o$.qc_status)
      o$.flag <- ifelse(o$.qc_outlier == "", "within fences", paste("outlier", o$.qc_outlier))
      # Large data: draw every outlier, but not every in-fence point (boxes still use all values).
      pts <- if (nrow(o) > SVG_POINT_LIMIT) o[o$.flag != "within fences" | o$.obs_id %in% ctx$selection(), ] else o
      ggplot2::ggplot(o, ggplot2::aes(date, .y)) +
        ggplot2::geom_boxplot(outlier.shape = NA, fill = "#EEF0E8", colour = MUTED, width = 0.6, linewidth = 0.35) +
        ggiraph::geom_point_interactive(data = pts, ggplot2::aes(colour = .flag, data_id = .obs_id, tooltip = .tip, size = .flag),
                                        position = ggplot2::position_jitter(width = 0.15, height = 0, seed = 4), alpha = 0.8) +
        ggplot2::scale_colour_manual(values = c("within fences" = "#B9C2B4", "outlier high" = QC_COLOURS[["outlier high"]],
                                                "outlier low" = QC_COLOURS[["outlier low"]]), name = NULL) +
        ggplot2::scale_size_manual(values = c("within fences" = 0.8, "outlier high" = 2.4, "outlier low" = 2.4), guide = "none") +
        ggplot2::labs(x = NULL, y = trait_axis_label(input$trait),
                      subtitle = if (nrow(pts) < nrow(o)) sprintf("%s observations: boxes use all; only outliers and selected points drawn", format(nrow(o), big.mark = ",")),
                      caption = figure_caption(ctx$exp(), "observation")) +
        theme_studio(12) + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
    })
    dist_ids <- shiny::reactive({
      o <- qc_flags(ctx$obs_scope(), input$trait)
      if (nrow(o) > SVG_POINT_LIMIT) o$.obs_id[o$.qc_outlier != ""] else o$.obs_id
    })
    output$dist <- ggiraph::renderGirafe(studio_girafe(dist_gg(), intersect(ctx$selection(), dist_ids()), width = 6, height = 4.6))
    observe_girafe_selection(input, "dist", dist_ids, ctx$selection)

    flags_view <- shiny::reactive({
      f <- flagged(); f <- f[f$.qc_status %in% input$status, , drop = FALSE]
      out <- data.frame(.obs_id = f$.obs_id, status = f$.qc_status, target = f$.target_label, side = f$side, date = f$date,
                        pass = f$scan_name, value = f[[input$trait]], dup_rows = f$.dup_count, stringsAsFactors = FALSE)
      out
    })
    output$flags_title <- shiny::renderText({
      f <- flagged(); t <- table(factor(f$.qc_status, levels = QC_STATUS_LEVELS))
      paste0("Observation flags · ", paste(sprintf("%s %d", names(t), t), collapse = " · "))
    })
    output$flags <- DT::renderDT({
      d <- flags_view()
      DT::datatable(d, rownames = FALSE, class = "compact stripe", selection = "multiple",
                    options = list(pageLength = 10, scrollX = TRUE, columnDefs = list(list(visible = FALSE, targets = 0)),
                                   language = list(emptyTable = "No observations with the chosen flags."))) |>
        DT::formatSignif("value", 4)
    })
    shiny::observeEvent(input$flags_rows_selected, {
      d <- flags_view(); ctx$selection(union(ctx$selection(), d$.obs_id[input$flags_rows_selected]))
    })

    bal <- shiny::reactive(paired_pass_balance(ctx$obs_focus()))
    output$balance_summary <- shiny::renderUI({
      b <- bal(); s <- b$stats
      if (!nrow(b$passes)) return(empty_state("No mapped passes on this date"))
      shiny::p(sprintf("%d passes · median ratio %.3f (range %.3f–%.3f) · shared-position median %.3f",
                       s$n, s$median, s$min, s$max, b$shared_stats$median))
    })
    output$balance <- DT::renderDT({
      p <- bal()$passes; shiny::req(nrow(p) > 0)
      DT::datatable(p, rownames = FALSE, class = "compact", options = list(dom = "tp", pageLength = 8, scrollX = TRUE)) |>
        DT::formatRound(c("ratio", "shared_ratio"), 3)
    })
    output$processing <- DT::renderDT({
      d <- ctx$exp()$dates
      d <- data.frame(date = d$date, state = d$state_status, last_rerun = d$last_rerun_status, error = d$last_error,
                      config = unname(config_groups(ctx$exp()$configs, d$date)))
      DT::datatable(d, rownames = FALSE, class = "compact", options = list(dom = "t", pageLength = 100))
    })
  })
}
