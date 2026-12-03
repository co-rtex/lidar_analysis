# Data Explorer: independent X/Y traits, scatter / histogram / box, grouping, brushing,
# sortable table, descriptive statistics, CSV and figure export.
# Nothing is aggregated: every mark and every table row is one observation.

explorer_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class = "view-head", shiny::h4("Data explorer"),
               shiny::p(class = "muted", "Each mark is one observation (one side of one target on one date). Click or lasso to select; the selection follows you to every view.")),
    shiny::div(class = "control-strip",
      shiny::radioButtons(ns("type"), "Plot", c("Scatter" = "scatter", "Histogram" = "hist", "Box" = "box"), inline = TRUE),
      shiny::selectInput(ns("x"), "X trait", choices = NULL, width = "210px"),
      shiny::selectInput(ns("y"), "Y trait", choices = NULL, width = "210px"),
      shiny::selectInput(ns("by"), "Colour / group by", choices = NULL, width = "170px"),
      shiny::radioButtons(ns("scope"), "Observations", c("Focus date" = "focus", "All dates in scope" = "scope"), inline = TRUE),
      shiny::radioButtons(ns("engine"), "Renderer", c("ggiraph (SVG)" = "ggiraph", "Plotly (WebGL)" = "plotly"), inline = TRUE),
      shiny::checkboxInput(ns("fit"), "OLS line", FALSE)),
    bslib::layout_columns(
      col_widths = c(8, 4),
      bslib::card(full_screen = TRUE, class = "plot-card",
        bslib::card_header(class = "d-flex justify-content-between align-items-center",
          shiny::span(shiny::textOutput(ns("plot_title"), inline = TRUE)),
          shiny::span(class = "export-group",
            shiny::downloadButton(ns("fig_png"), "PNG", class = "btn-sm btn-outline-secondary"),
            shiny::downloadButton(ns("fig_svg"), "SVG", class = "btn-sm btn-outline-secondary"),
            shiny::downloadButton(ns("fig_pdf"), "PDF", class = "btn-sm btn-outline-secondary"))),
        shiny::uiOutput(ns("plot_ui"))),
      bslib::card(bslib::card_header("Descriptive statistics"),
        shiny::p(class = "muted small", "Unit = observation. Same formulas as the offline report: type-7 quartiles, sample SD, CV = 100·SD/|mean|, Tukey fences at 1.5·IQR. Non-finite and missing values are counted, never imputed."),
        shiny::tableOutput(ns("stats")),
        shiny::uiOutput(ns("corr")))),
    bslib::card(
      bslib::card_header(class = "d-flex justify-content-between align-items-center",
        shiny::span("Observations"),
        shiny::span(class = "export-group",
          shiny::radioButtons(ns("table_mode"), NULL, c("All shown" = "all", "Selected only" = "sel"), inline = TRUE),
          shiny::downloadButton(ns("csv"), "Filtered CSV", class = "btn-sm btn-outline-primary"))),
      shiny::p(class = "muted small", "Sort by any column. Click rows to add/remove them from the selection. 'outlier' = outside the Tukey fences for that date; flagged only, never removed."),
      DT::DTOutput(ns("table"))))
}

explorer_server <- function(id, ctx) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    shiny::observeEvent(ctx$exp(), {
      e <- ctx$exp(); tc <- trait_choices(e$traits)
      shiny::updateSelectInput(session, "x", choices = tc, selected = if ("height_m" %in% tc) "height_m" else unname(tc[1]))
      shiny::updateSelectInput(session, "y", choices = tc, selected = if ("pai_m2_m2" %in% tc) "pai_m2_m2" else unname(tc[min(2, length(tc))]))
      shiny::updateSelectInput(session, "by", choices = grouping_choices(e$obs), selected = "side")
    })
    shiny::observeEvent(ctx$trait(), shiny::updateSelectInput(session, "x", selected = ctx$trait()), ignoreInit = TRUE)

    data <- shiny::reactive({
      d <- if (identical(input$scope, "scope")) ctx$obs_scope() else ctx$obs_focus()
      shiny::req(input$x %in% names(d))
      d$.qc_outlier <- tukey_flags(d[[input$x]], d$date)
      d
    })
    shown_ids <- shiny::reactive(data()$.obs_id)
    by <- shiny::reactive(input$by %||% "side")

    gg <- shiny::reactive({
      d <- data(); shiny::validate(shiny::need(nrow(d) > 0, "No observations match the current filters."))
      sel <- ctx$selection()
      switch(input$type,
             scatter = { shiny::req(input$y %in% names(d)); plot_scatter(d, input$x, input$y, by(), sel, ctx$exp(), fit = isTRUE(input$fit)) },
             hist = plot_histogram(d, input$x, by(), sel, ctx$exp()),
             box = plot_box(d, input$x, by(), sel, ctx$exp()))
    })
    too_many <- shiny::reactive(nrow(data()) > SVG_POINT_LIMIT)

    output$plot_title <- shiny::renderText({
      d <- data()
      what <- switch(input$type, scatter = paste(trait_label(input$y), "vs", trait_label(input$x)),
                     hist = paste("Distribution of", trait_label(input$x)), box = paste(trait_label(input$x), "by", by_label(by())))
      paste0(what, " · ", if (identical(input$scope, "scope")) paste(length(unique(d$date)), "dates") else ctx$focus_date())
    })

    output$plot_ui <- shiny::renderUI({
      if (identical(input$engine, "plotly")) {
        if (input$type != "scatter") return(shiny::div(class = "notice", "Plotly is evaluated for the scatter view only in this prototype. Switch to ggiraph for histogram and box plots."))
        return(plotly::plotlyOutput(ns("ply"), height = "520px"))
      }
      if (too_many()) {
        return(shiny::tagList(shiny::div(class = "notice", sprintf(
          "%s observations exceed the interactive SVG limit (%s). Showing a static image; use Plotly (WebGL) or narrow the filters to select points.",
          format(nrow(data()), big.mark = ","), format(SVG_POINT_LIMIT, big.mark = ","))),
          shiny::plotOutput(ns("static"), height = "520px")))
      }
      ggiraph::girafeOutput(ns("plot"), height = "540px")
    })
    output$plot <- ggiraph::renderGirafe({
      shiny::req(!too_many())
      studio_girafe(gg(), selected = intersect(ctx$selection(), shown_ids()))
    })
    output$static <- shiny::renderPlot(gg(), res = 96)
    observe_girafe_selection(input, "plot", shown_ids, ctx$selection)

    # Plotly evaluation path (scatter only, WebGL).
    output$ply <- plotly::renderPlotly({
      d <- data(); x <- input$x; y <- input$y
      d <- d[is.finite(d[[x]]) & is.finite(d[[y]]), ]
      d$.grp <- group_values(d, by()); sel <- d$.obs_id %in% ctx$selection()
      pal <- if (by() == "side") SIDE_COLOURS else stats::setNames(rep(CATEGORICAL, length.out = length(unique(d$.grp))), sort(unique(d$.grp)))
      p <- plotly::plot_ly(source = ns("ply"))
      p <- plotly::add_trace(p, data = d, x = d[[x]], y = d[[y]], color = d$.grp, colors = pal, customdata = d$.obs_id,
                             type = "scattergl", mode = "markers",
                             marker = list(size = 6, opacity = if (any(sel)) FADED_ALPHA else 0.8),
                             text = paste(d$.target_label, d$side, d$date), hoverinfo = "text+x+y")
      if (any(sel)) p <- plotly::add_trace(p, x = d[[x]][sel], y = d[[y]][sel], type = "scattergl", mode = "markers",
                                           marker = list(size = 10, color = "rgba(0,0,0,0)", line = list(color = SELECT_RING, width = 2)),
                                           customdata = d$.obs_id[sel], name = "selected", hoverinfo = "skip")
      p <- plotly::layout(p, dragmode = "lasso", xaxis = list(title = trait_axis_label(x)), yaxis = list(title = trait_axis_label(y)),
                          font = list(family = "system-ui", size = 12), legend = list(orientation = "h"))
      plotly::event_register(plotly::event_register(plotly::config(p, displaylogo = FALSE), "plotly_selected"), "plotly_click")
    })
    # Only ask for plotly events once the plotly output exists (avoids "not registered" warnings).
    ply_event <- function(name) if (identical(input$engine, "plotly") && identical(input$type, "scatter"))
      plotly::event_data(name, source = ns("ply"))
    shiny::observeEvent(ply_event("plotly_selected"), {
      ev <- ply_event("plotly_selected")
      if (!is.null(ev$customdata)) ctx$selection(merge_selection(ctx$selection(), shown_ids(), ev$customdata))
    })
    shiny::observeEvent(ply_event("plotly_click"), {
      id <- ply_event("plotly_click")$customdata
      if (length(id)) ctx$selection(if (id %in% ctx$selection()) setdiff(ctx$selection(), id) else union(ctx$selection(), id))
    })

    output$stats <- shiny::renderTable({
      d <- data(); traits <- if (input$type == "scatter") unique(c(input$x, input$y)) else input$x
      do.call(rbind, lapply(traits, function(t) {
        s <- summarise_trait(d, t, if (by() %in% c("none", ".mapped_label")) NULL else by())
        data.frame(trait = trait_label(t), group = s$group, n = s$n, `NA/non-finite` = s$n_missing + s$n_nonfinite,
                   mean = s$mean, sd = s$sd, median = s$median, `CV %` = s$cv, min = s$min, max = s$max, check.names = FALSE)
      }))
    }, digits = 4, na = "—", striped = TRUE, spacing = "xs", width = "100%")
    output$corr <- shiny::renderUI({
      shiny::req(input$type == "scatter"); d <- data()
      pc <- pair_correlation(d[[input$x]], d[[input$y]]); f <- ols_fit(d[[input$x]], d[[input$y]])
      shiny::div(class = "corr-box",
                 shiny::tags$b("Pearson r "), if (is.finite(pc$r)) sprintf("%.3f", pc$r) else "— (n < 3 or no variance)",
                 sprintf(" · n = %d pairs", pc$n), shiny::br(),
                 if (is.finite(f$slope)) sprintf("OLS: y = %.4g + %.4g·x · R² = %.3f", f$intercept, f$slope, f$r2),
                 shiny::div(class = "muted small", "Exploratory association across observations; repeated sides and dates are not independent."))
    })

    table_data <- shiny::reactive({
      d <- data()
      if (identical(input$table_mode, "sel")) d <- d[d$.obs_id %in% ctx$selection(), , drop = FALSE]
      x <- input$x; y <- if (input$type == "scatter") input$y else NULL
      cols <- c(".obs_id", ".target_label", "side", "date", "scan_name", "breeder_id",
                intersect(c("genotype", "treatment"), names(d)), unique(c(x, y)), ".qc_outlier", ".dup_count")
      out <- d[, cols, drop = FALSE]
      names(out) <- c(".obs_id", "target", "side", "date", "pass", "breeder_id", intersect(c("genotype", "treatment"), names(d)),
                      unique(c(x, y)), "outlier", "dup_rows")
      out
    })
    output$table <- DT::renderDT({
      d <- table_data()
      DT::datatable(d, rownames = FALSE, class = "compact stripe hover",
                    selection = list(mode = "multiple", selected = which(d$.obs_id %in% shiny::isolate(ctx$selection()))),
                    options = list(pageLength = 12, scrollX = TRUE, dom = "frtip",
                                   columnDefs = list(list(visible = FALSE, targets = 0))))
    }, server = TRUE)
    proxy <- DT::dataTableProxy("table")
    shiny::observeEvent(ctx$selection(), {
      d <- shiny::isolate(table_data())
      want <- which(d$.obs_id %in% ctx$selection())
      if (!setequal(want, input$table_rows_selected %||% integer())) DT::selectRows(proxy, want)
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$table_rows_selected, {
      d <- table_data()
      new <- merge_selection(ctx$selection(), d$.obs_id, d$.obs_id[input$table_rows_selected])
      if (!setequal(new, ctx$selection())) ctx$selection(new)
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    output$csv <- shiny::downloadHandler(
      filename = function() export_filename(ctx$exp(), "explorer_filtered", "csv"),
      content = function(file) {
        d <- data()
        extra <- list(studio_selected = d$.obs_id %in% ctx$selection(),
                      studio_outlier_flag = d$.qc_outlier)
        desc <- paste0(ctx$filter_desc(), "; scope=", if (identical(input$scope, "scope")) "all dates in scope" else paste("focus", ctx$focus_date()),
                       "; outlier_trait=", input$x)
        write_studio_csv(export_observations(d, ctx$exp(), desc, extra), file)
      })
    fig <- function(ext, dev) shiny::downloadHandler(
      filename = function() export_filename(ctx$exp(), paste0("explorer_", input$type), ext),
      content = function(file) ggplot2::ggsave(file, gg(), width = 10, height = 6.2, dpi = 200, device = dev))
    output$fig_png <- fig("png", "png")
    output$fig_svg <- fig("svg", svglite::svglite)
    output$fig_pdf <- fig("pdf", grDevices::cairo_pdf)
  })
}
