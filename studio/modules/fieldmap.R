# Interactive field map for the focus date. Positions come from the plot key; without a key
# the map falls back to LiDAR row x position and says so. Sides are never merged: each tile
# has a left and a right half. Expected-but-missing targets and unmapped observations are
# shown separately, because they mean different things.

fieldmap_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class = "view-head", shiny::h4("Field map"),
               shiny::uiOutput(ns("subtitle"))),
    shiny::div(class = "control-strip",
      shiny::radioButtons(ns("colour"), "Colour by", c("Trait" = "trait", "QC status" = "qc"), inline = TRUE),
      shiny::selectInput(ns("trait"), "Trait", choices = NULL, width = "220px"),
      shiny::selectInput(ns("group_field"), "Select a group", choices = NULL, width = "170px"),
      shiny::selectizeInput(ns("group_value"), "Value", choices = NULL, width = "170px"),
      shiny::actionButton(ns("group_add"), "Add group to selection", class = "btn-sm btn-outline-secondary mt-4")),
    bslib::layout_columns(
      col_widths = c(9, 3),
      bslib::card(full_screen = TRUE, class = "plot-card",
                  bslib::card_header(class = "d-flex justify-content-between align-items-center",
                    shiny::span(shiny::textOutput(ns("title"), inline = TRUE)),
                    shiny::downloadButton(ns("fig_png"), "PNG", class = "btn-sm btn-outline-secondary")),
                  ggiraph::girafeOutput(ns("map"), height = "620px")),
      bslib::card(bslib::card_header("On this date"),
                  shiny::uiOutput(ns("counts")),
                  shiny::hr(),
                  shiny::h6("Legend"),
                  shiny::div(class = "map-legend",
                    shiny::div(shiny::span(class = "lg-half lg-left"), shiny::span(class = "lg-half lg-right"), " left / right side of one target"),
                    shiny::div(shiny::span(class = "lg-gap"), " grey half = that side not observed on this date"),
                    shiny::div(shiny::span(class = "lg-missing", "×"), " expected (plot key), neither side observed"),
                    shiny::div(shiny::span(class = "lg-sel"), " selected"),
                    shiny::div(shiny::span(class = "lg-split"), " stacked halves = duplicate key rows")))),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(bslib::card_header("Expected but not observed"), DT::DTOutput(ns("missing"))),
      bslib::card(bslib::card_header("Observed but unmapped (not on the map)"),
                  shiny::p(class = "muted small", "target_ids absent from plot_key.csv, e.g. border windows. Kept for QC, never dropped."),
                  DT::DTOutput(ns("unmapped")))))
}

fieldmap_server <- function(id, ctx) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observeEvent(ctx$exp(), {
      e <- ctx$exp(); tc <- trait_choices(e$traits)
      shiny::updateSelectInput(session, "trait", choices = tc, selected = if ("height_m" %in% tc) "height_m" else unname(tc[1]))
      g <- c("LiDAR row" = ".row", "Breeder row" = "breeder_row", "Genotype" = "genotype", "Treatment" = "treatment", "Pass" = "scan_name")
      shiny::updateSelectInput(session, "group_field", choices = g[g %in% names(e$obs)])
    })
    shiny::observeEvent(ctx$trait(), shiny::updateSelectInput(session, "trait", selected = ctx$trait()), ignoreInit = TRUE)
    shiny::observeEvent(list(input$group_field, ctx$obs_focus()), {
      shiny::req(input$group_field)
      shiny::updateSelectizeInput(session, "group_value", choices = sort(unique(stats::na.omit(ctx$obs_focus()[[input$group_field]]))))
    })
    shiny::observeEvent(input$group_add, {
      o <- ctx$obs_focus(); shiny::req(input$group_field, input$group_value)
      ids <- o$.obs_id[!is.na(o[[input$group_field]]) & as.character(o[[input$group_field]]) == input$group_value]
      ctx$selection(union(ctx$selection(), ids))
    })

    layout <- shiny::reactive({
      shiny::req(input$trait)
      o <- qc_flags(ctx$obs_focus(), input$trait)
      field_map_layout(o, ctx$exp()$plot_key)
    })
    shown_ids <- shiny::reactive(layout()$obs$.obs_id)
    gg <- shiny::reactive({
      l <- layout(); shiny::validate(shiny::need(nrow(l$obs) > 0, "No mappable observations on this date with the current filters."))
      plot_field_map(l, input$trait, input$colour, ctx$selection(), ctx$exp())
    })
    output$map <- ggiraph::renderGirafe({
      l <- layout()
      w <- max(7, min(14, 2.2 + 0.55 * length(unique(l$tiles$gx))))
      h <- max(5, min(11, 1.6 + 0.28 * length(unique(l$tiles$gy))))
      studio_girafe(gg(), selected = intersect(ctx$selection(), shown_ids()), width = w, height = h)
    })
    observe_girafe_selection(input, "map", shown_ids, ctx$selection)

    output$subtitle <- shiny::renderUI(shiny::p(class = "muted", sprintf(
      "Focus date %s. %s. Click a half-tile to select that observation; lasso to select a block.",
      ctx$focus_date(), layout()$layout)))
    output$title <- shiny::renderText(sprintf("%s · %s", if (input$colour == "qc") "QC status" else trait_axis_label(input$trait), ctx$focus_date()))
    output$counts <- shiny::renderUI({
      l <- layout(); o <- ctx$obs_focus()
      shiny::tags$dl(class = "counts",
        shiny::tags$dt("Observations on map"), shiny::tags$dd(nrow(l$obs)),
        shiny::tags$dt("Positions (tiles)"), shiny::tags$dd(nrow(l$tiles)),
        shiny::tags$dt("Expected, not observed"), shiny::tags$dd(sum(!l$tiles$observed)),
        shiny::tags$dt("Unmapped observations"), shiny::tags$dd(sum(!o$.mapped)),
        shiny::tags$dt("Selected on this date"), shiny::tags$dd(sum(o$.obs_id %in% ctx$selection())))
    })
    output$missing <- DT::renderDT({
      t <- layout()$tiles; t <- t[!t$observed, c("target_id", "breeder_id", "gx", "gy")]
      names(t) <- c("target_id", "breeder_id", "map x", "map y")
      DT::datatable(t, rownames = FALSE, class = "compact", options = list(dom = "tp", pageLength = 8,
                    language = list(emptyTable = "Every expected target has at least one observation.")))
    })
    output$unmapped <- DT::renderDT({
      o <- ctx$obs_focus(); u <- o[!o$.mapped, c("target_id", "side", "scan_name", ctx$trait()), drop = FALSE]
      DT::datatable(u, rownames = FALSE, class = "compact", options = list(dom = "tp", pageLength = 8,
                    language = list(emptyTable = "No unmapped observations.")))
    })
    output$fig_png <- shiny::downloadHandler(
      filename = function() export_filename(ctx$exp(), "field_map", "png"),
      content = function(file) ggplot2::ggsave(file, gg(), width = 11, height = 8, dpi = 200))
  })
}
