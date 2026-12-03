# Time course: group trends, individual trajectories, cohort choice, paired date comparison.

timecourse_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class = "view-head", shiny::h4("Time course"),
               shiny::p(class = "muted", "Trends summarise observations (each side counted separately). Trajectories follow one series = one target seen from one side. Selected series are drawn in black.")),
    shiny::div(class = "control-strip",
      shiny::selectInput(ns("trait"), "Trait", choices = NULL, width = "220px"),
      shiny::selectInput(ns("by"), "Trend groups", choices = NULL, width = "160px"),
      shiny::radioButtons(ns("cohort"), "Observations for trends",
                          c("All available" = "all", "Same cohort (series)" = "series", "Same cohort (target, as report)" = "target"), inline = TRUE),
      shiny::checkboxInput(ns("individuals"), "Show individual series", TRUE)),
    bslib::layout_columns(
      col_widths = c(8, 4),
      bslib::card(full_screen = TRUE, class = "plot-card",
                  bslib::card_header(class = "d-flex justify-content-between align-items-center",
                    shiny::span(shiny::textOutput(ns("title"), inline = TRUE)),
                    shiny::downloadButton(ns("fig_png"), "PNG", class = "btn-sm btn-outline-secondary")),
                  shiny::uiOutput(ns("notice")),
                  ggiraph::girafeOutput(ns("plot"), height = "500px")),
      bslib::card(bslib::card_header("Cohort and coverage"), shiny::uiOutput(ns("cohort_info")),
                  shiny::hr(), shiny::h6("Selected series by date"),
                  shiny::p(class = "muted small", "Explicit state for every date: one value, missing value, duplicate, or not observed."),
                  shiny::tableOutput(ns("sel_cov")))),
    bslib::card(
      bslib::card_header("Paired date comparison"),
      shiny::div(class = "control-strip",
        shiny::selectInput(ns("d1"), "From", choices = NULL, width = "150px"),
        shiny::selectInput(ns("d2"), "To", choices = NULL, width = "150px")),
      shiny::p(class = "muted small", "Pairs are formed per series (same target, same side). Series with duplicate rows on either date are excluded and counted, not averaged."),
      bslib::layout_columns(col_widths = c(4, 8), shiny::uiOutput(ns("paired_summary")), DT::DTOutput(ns("paired_table")))),
    bslib::card(bslib::card_header("Trend values"), shiny::tableOutput(ns("trend_table"))))
}

timecourse_server <- function(id, ctx) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observeEvent(ctx$exp(), {
      e <- ctx$exp(); tc <- trait_choices(e$traits)
      shiny::updateSelectInput(session, "trait", choices = tc, selected = if ("height_m" %in% tc) "height_m" else unname(tc[1]))
      gc <- grouping_choices(e$obs); gc <- gc[!(gc %in% c("date", "scan_name"))]
      shiny::updateSelectInput(session, "by", choices = gc, selected = if ("treatment" %in% gc) "treatment" else "none")
    })
    shiny::observeEvent(ctx$trait(), shiny::updateSelectInput(session, "trait", selected = ctx$trait()), ignoreInit = TRUE)
    shiny::observeEvent(ctx$scope_dates(), {
      d <- ctx$scope_dates()
      shiny::updateSelectInput(session, "d1", choices = d, selected = d[1])
      shiny::updateSelectInput(session, "d2", choices = d, selected = d[length(d)])
    })

    obs <- shiny::reactive({ shiny::req(input$trait); ctx$obs_scope() })
    sample <- shiny::reactive({
      o <- obs(); if (input$cohort == "all") o else cohort_filter(o, ctx$scope_dates(), input$trait, input$cohort)
    })
    sel_series <- shiny::reactive({ o <- ctx$exp()$obs; unique(o$.series_id[o$.obs_id %in% ctx$selection()]) })
    large <- shiny::reactive(nrow(obs()) > SVG_POINT_LIMIT)
    shown_ids <- shiny::reactive(if (isTRUE(input$individuals) && !large()) obs()$.obs_id else
                                 obs()$.obs_id[obs()$.series_id %in% sel_series()])
    gg <- shiny::reactive({
      o <- obs(); shiny::validate(shiny::need(nrow(o) > 0, "No observations in scope."))
      tr <- trend_summary(sample(), ctx$scope_dates(), input$trait, input$by)
      show_ind <- isTRUE(input$individuals) && !large()
      seg <- trajectory_segments(if (show_ind) o else o[o$.series_id %in% sel_series(), ], ctx$scope_dates(), input$trait)
      pts <- if (show_ind) o else o[o$.series_id %in% sel_series(), , drop = FALSE]
      plot_timecourse(pts, tr, seg, input$trait, sel_series(), ctx$exp(), show_individuals = TRUE)
    })
    output$notice <- shiny::renderUI(if (large() && isTRUE(input$individuals)) shiny::div(class = "notice", sprintf(
      "%s observations: individual series are hidden for responsiveness; selected series are still drawn.", format(nrow(obs()), big.mark = ","))))
    output$plot <- ggiraph::renderGirafe(studio_girafe(gg(), selected = intersect(ctx$selection(), shown_ids()), height = 5))
    observe_girafe_selection(input, "plot", shown_ids, ctx$selection)
    output$title <- shiny::renderText(paste(trait_axis_label(input$trait), "over time"))

    output$cohort_info <- shiny::renderUI({
      o <- obs(); s <- sample(); fin <- is.finite(o[[input$trait]])
      shiny::tags$dl(class = "counts",
        shiny::tags$dt("Dates in scope"), shiny::tags$dd(length(ctx$scope_dates())),
        shiny::tags$dt("Series with ≥1 value"), shiny::tags$dd(length(unique(o$.series_id[fin]))),
        shiny::tags$dt("Series on every date"), shiny::tags$dd(length(unique(cohort_filter(o, ctx$scope_dates(), input$trait, "series")$.series_id))),
        shiny::tags$dt("Targets on every date (either side)"), shiny::tags$dd(length(unique(cohort_filter(o, ctx$scope_dates(), input$trait, "target")$.target_uid))),
        shiny::tags$dt("Observations in trends"), shiny::tags$dd(sum(is.finite(s[[input$trait]]))))
    })
    output$sel_cov <- shiny::renderTable({
      ser <- sel_series(); shiny::validate(shiny::need(length(ser) > 0, "Select observations in any view to list their series here."))
      o <- ctx$exp()$obs
      cov <- series_coverage(o[o$.series_id %in% ser, ], ctx$scope_dates(), input$trait)
      lab <- unique(o[o$.series_id %in% ser, c(".series_id", ".target_label", "side")])
      cov$series <- paste(lab$.target_label, lab$side)[match(cov$.series_id, lab$.series_id)]
      w <- stats::reshape(cov[, c("series", "date", "state")], idvar = "series", timevar = "date", direction = "wide")
      names(w) <- sub("^state\\.", "", names(w)); utils::head(w, 12)
    }, spacing = "xs", striped = TRUE)

    paired <- shiny::reactive({ shiny::req(input$d1, input$d2, input$d1 != input$d2); paired_dates(obs(), input$d1, input$d2, input$trait) })
    output$paired_summary <- shiny::renderUI({
      p <- paired(); c <- p$counts; s <- p$change
      shiny::tags$dl(class = "counts",
        shiny::tags$dt("Paired series"), shiny::tags$dd(c[["paired"]]),
        shiny::tags$dt("Mean change"), shiny::tags$dd(if (s$n) sprintf("%.4g %s (SD %.3g)", s$mean, trait_unit(input$trait), s$sd) else "—"),
        shiny::tags$dt("Median change"), shiny::tags$dd(if (s$n) sprintf("%.4g", s$median) else "—"),
        shiny::tags$dt("Only on 'From' date"), shiny::tags$dd(c[["only_date1"]]),
        shiny::tags$dt("Only on 'To' date"), shiny::tags$dd(c[["only_date2"]]),
        shiny::tags$dt("Non-finite in pair"), shiny::tags$dd(c[["nonfinite_in_pair"]]),
        shiny::tags$dt("Excluded: duplicate rows"), shiny::tags$dd(c[["ambiguous_excluded"]]))
    })
    output$paired_table <- DT::renderDT({
      p <- paired()$pairs
      d <- data.frame(series = paste(p$.target_label, p$side), from = p$value_1, to = p$value_2, change = p$change)
      DT::datatable(d, rownames = FALSE, class = "compact", options = list(dom = "tp", pageLength = 8, order = list(list(3, "desc")))) |>
        DT::formatSignif(2:4, 4)
    })
    output$trend_table <- shiny::renderTable({
      tr <- trend_summary(sample(), ctx$scope_dates(), input$trait, input$by)
      tr[, c("group", "date", "n", "n_missing", "mean", "sd", "se", "median", "q1", "q3")]
    }, digits = 4, spacing = "xs", striped = TRUE, na = "—")
    output$fig_png <- shiny::downloadHandler(
      filename = function() export_filename(ctx$exp(), "time_course", "png"),
      content = function(file) ggplot2::ggsave(file, gg(), width = 10, height = 6, dpi = 200))
  })
}
