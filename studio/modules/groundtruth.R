# Ground truth: association preview, explicit statuses, scatter, residuals, paired CSV.

groundtruth_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class = "view-head", shiny::h4("Ground truth"),
               shiny::p(class = "muted", "Reference on X, LiDAR on Y (as in the offline report). Ambiguous reference records are listed and excluded, never resolved automatically.")),
    shiny::uiOutput(ns("empty")),
    shiny::div(class = "control-strip",
      shiny::selectInput(ns("file"), "Reference file", choices = NULL, width = "260px"),
      shiny::selectInput(ns("gt_trait"), "Reference trait (X)", choices = NULL, width = "150px"),
      shiny::selectInput(ns("lidar_trait"), "LiDAR trait (Y)", choices = NULL, width = "200px"),
      shiny::selectInput(ns("mode"), "Associate using", choices = stats::setNames(names(GT_MODE_LABELS), GT_MODE_LABELS), width = "230px"),
      shiny::selectInput(ns("col_id"), "ID column", choices = NULL, width = "130px"),
      shiny::selectInput(ns("col_row"), "Row column", choices = NULL, width = "130px"),
      shiny::selectInput(ns("col_col"), "Position column", choices = NULL, width = "130px"),
      shiny::selectInput(ns("lidar_date"), "LiDAR date", choices = NULL, width = "140px"),
      shiny::checkboxInput(ns("allow_mismatch"), "Allow different dates (exploratory)", FALSE)),
    shiny::uiOutput(ns("mode_scores")),
    shiny::uiOutput(ns("date_msg")),
    shiny::uiOutput(ns("counts")),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(full_screen = TRUE, class = "plot-card",
                  bslib::card_header(class = "d-flex justify-content-between align-items-center",
                    shiny::radioButtons(ns("view"), NULL, c("Scatter" = "scatter", "Residuals" = "resid"), inline = TRUE),
                    shiny::span(class = "export-group",
                      shiny::downloadButton(ns("pairs_csv"), "Paired CSV", class = "btn-sm btn-outline-primary"),
                      shiny::downloadButton(ns("fig_png"), "PNG", class = "btn-sm btn-outline-secondary"))),
                  ggiraph::girafeOutput(ns("plot"), height = "470px")),
      bslib::card(bslib::card_header("Fits"),
                  shiny::p(class = "muted small", "Per-side fits treat each side as its own method. 'Pooled' mixes both sides, as the offline report does."),
                  shiny::tableOutput(ns("fits")),
                  shiny::hr(), shiny::h6("Reference records for the current selection"),
                  shiny::tableOutput(ns("sel_refs")))),
    bslib::card(bslib::card_header("Every reference record and its association status"),
                DT::DTOutput(ns("status"))))
}

groundtruth_server <- function(id, ctx) {
  shiny::moduleServer(id, function(input, output, session) {
    gts <- shiny::reactive(ctx$exp()$groundtruth)
    output$empty <- shiny::renderUI(if (!length(gts())) empty_state("No ground-truth files",
      "Add dated CSVs (YYYY_MM_DD in the name) to the experiment's groundtruth/ folder."))
    shiny::observeEvent(gts(), {
      g <- gts(); shiny::req(length(g) > 0)
      shiny::updateSelectInput(session, "file", choices = stats::setNames(seq_along(g), vapply(g, function(x) x$file, "")))
      tc <- trait_choices(ctx$exp()$traits)
      shiny::updateSelectInput(session, "lidar_trait", choices = tc, selected = if ("height_m" %in% tc) "height_m" else unname(tc[1]))
    })
    gt <- shiny::reactive({
      i <- suppressWarnings(as.integer(input$file)); shiny::req(length(gts()) > 0, isTRUE(i >= 1 && i <= length(gts())))
      gts()[[i]]
    })
    shiny::observeEvent(gt(), {
      g <- gt(); cols <- gt_default_cols(g)
      shiny::updateSelectInput(session, "gt_trait", choices = g$traits, selected = g$traits[grepl("height", g$traits)][1] %||% g$traits[1])
      shiny::updateSelectInput(session, "col_id", choices = g$headers, selected = cols$id)
      shiny::updateSelectInput(session, "col_row", choices = g$headers, selected = cols$row)
      shiny::updateSelectInput(session, "col_col", choices = g$headers, selected = cols$col)
      d <- ctx$exp()$dates$date
      shiny::updateSelectInput(session, "lidar_date", choices = d, selected = if (!is.na(g$date) && g$date %in% d) g$date else ctx$focus_date())
    })
    cols <- shiny::reactive(list(id = input$col_id, row = input$col_row, col = input$col_col))
    # Sidebar filters (rows, sides, design, mapping) apply; the LiDAR date is chosen here.
    lidar_rows <- shiny::reactive({
      shiny::req(input$lidar_date); f <- ctx$filters(); f$dates <- input$lidar_date
      apply_filters(ctx$exp()$obs, f)
    })
    assoc <- shiny::reactive({
      shiny::req(input$gt_trait %in% gt()$traits, input$lidar_trait, input$mode,
                 all(c(input$col_id, input$col_row, input$col_col) %in% gt()$headers))
      gt_associate(gt(), lidar_rows(), ctx$exp()$plot_key, input$mode, input$gt_trait, input$lidar_trait, cols(),
                   allow_date_mismatch = isTRUE(input$allow_mismatch))
    })
    output$mode_scores <- shiny::renderUI({
      od <- lidar_rows(); shiny::req(nrow(od) > 0)
      s <- gt_mode_scores(gt(), od, ctx$exp()$plot_key, cols())
      shiny::p(class = "muted small", "Association preview for this LiDAR date — unique matches: ",
               paste(sprintf("%s %d%s", s$label, s$unique, ifelse(s$duplicated > 0, sprintf(" (%d ambiguous)", s$duplicated), "")), collapse = " · "))
    })
    output$date_msg <- shiny::renderUI({
      a <- assoc()
      if (a$blocked) return(shiny::div(class = "notice notice-warn", a$message))
      if (!is.na(a$gap_days) && a$gap_days != 0) return(shiny::div(class = "notice notice-warn",
        sprintf("Exploratory: reference and LiDAR are %d days apart.", abs(a$gap_days))))
      shiny::div(class = "notice notice-ok", "Reference and LiDAR measured on the same day.")
    })
    output$counts <- shiny::renderUI({
      c <- assoc()$counts
      shiny::div(class = "kpi-row compact",
        kpi("Paired observations", c[["matched_pairs"]], "reference × one LiDAR side"),
        kpi("Reference matched", c[["gt_matched"]]),
        kpi("Ambiguous reference", c[["gt_ambiguous"]], "excluded, listed below"),
        kpi("Reference unmatched", c[["gt_unmatched"]]),
        kpi("Reference missing value", c[["gt_missing_value"]]),
        kpi("LiDAR without reference", c[["lidar_unmatched"]]),
        kpi("LiDAR missing value", c[["lidar_missing_value"]]))
    })
    pairs <- shiny::reactive(assoc()$pairs)
    fits <- shiny::reactive({ p <- pairs(); if (nrow(p)) gt_fits(p) else NULL })
    gg <- shiny::reactive({
      p <- pairs(); shiny::validate(shiny::need(nrow(p) > 0, assoc()$message %||% "No paired observations."))
      plot_groundtruth(p, fits(), input$gt_trait, input$lidar_trait, ctx$selection(), ctx$exp(), residuals = input$view == "resid")
    })
    shown_ids <- shiny::reactive(pairs()$.obs_id)
    output$plot <- ggiraph::renderGirafe(studio_girafe(gg(), selected = intersect(ctx$selection(), shown_ids()), height = 5))
    observe_girafe_selection(input, "plot", shown_ids, ctx$selection)
    output$fits <- shiny::renderTable(fits(), digits = 4, spacing = "xs", striped = TRUE, na = "—")
    output$sel_refs <- shiny::renderTable({
      o <- ctx$exp()$obs; s <- o[o$.obs_id %in% ctx$selection(), , drop = FALSE]
      shiny::validate(shiny::need(nrow(s) > 0, "Select observations in any view."))
      st <- assoc()$gt_status
      shiny::validate(shiny::need(nrow(st) > 0, "Association is blocked for this date."))
      hit <- st[!is.na(st$target_id) & st$target_id %in% s$target_id, c("groundtruth_row", "target_id", "value", "status")]
      shiny::validate(shiny::need(nrow(hit) > 0, "No reference record maps to the selected targets in this file."))
      hit
    }, spacing = "xs", digits = 4)
    output$status <- DT::renderDT({
      st <- assoc()$gt_status; shiny::req(nrow(st) > 0)
      DT::datatable(st, rownames = FALSE, class = "compact", filter = "top",
                    options = list(pageLength = 10, scrollX = TRUE, order = list(list(3, "asc")))) |>
        DT::formatStyle("status", fontWeight = DT::styleEqual("ambiguous_gt", "bold"),
                        color = DT::styleEqual(c("ambiguous_gt", "matched"), c("#B3261E", "#3F8A3A")))
    })
    output$pairs_csv <- shiny::downloadHandler(
      filename = function() export_filename(ctx$exp(), "groundtruth_pairs", "csv"),
      content = function(file) {
        p <- pairs(); e <- ctx$exp(); g <- gt()
        if (nrow(p)) {
          p$association_mode <- input$mode
          p$date_gap_days <- assoc()$gap_days
          p$groundtruth_sha256 <- g$sha256
          src <- e$obs[match(p$.obs_id, e$obs$.obs_id), c(".source_file", ".source_sha256")]
          p$source_file <- src$.source_file; p$source_sha256 <- src$.source_sha256
          p$studio_obs_id <- p$.obs_id; p$.obs_id <- NULL
          p$data_origin <- e$origin; p$dataset_label <- e$origin_label
        }
        write_studio_csv(p, file)
      })
    output$fig_png <- shiny::downloadHandler(
      filename = function() export_filename(ctx$exp(), "groundtruth", "png"),
      content = function(file) ggplot2::ggsave(file, gg(), width = 9, height = 6, dpi = 200))
  })
}
