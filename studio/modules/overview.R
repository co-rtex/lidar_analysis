# Experiment overview: counts and provenance only. No metric here is a research finding.

overview_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class = "view-head", shiny::h4("Experiment overview"),
               shiny::p(class = "muted", "Counts describe what was recorded. They are not results; check QC before interpreting anything.")),
    shiny::uiOutput(ns("kpis")),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(bslib::card_header("Measurement dates"),
                  shiny::p(class = "muted small", "Config group: dates with identical configuration snapshots share a letter."),
                  DT::DTOutput(ns("dates"))),
      bslib::card(bslib::card_header("Configuration differences between dates"),
                  shiny::p(class = "muted small", "Described, not judged: whether a difference affects comparability is a scientific decision."),
                  shiny::uiOutput(ns("config_diff")))),
    bslib::card(bslib::card_header("Data issues found while loading"), shiny::uiOutput(ns("issues"))),
    bslib::card(bslib::card_header("Traits in this dataset"),
                shiny::p(class = "muted small", "Discovered from results.csv columns. Units follow the pipeline's suffix convention. Validation status has not been approved and is shown as such."),
                DT::DTOutput(ns("traits"))))
}

kpi <- function(label, value, note = NULL) {
  shiny::div(class = "kpi", shiny::div(class = "kpi-label", label), shiny::div(class = "kpi-value", value),
             if (!is.null(note)) shiny::div(class = "kpi-note", note))
}

overview_server <- function(id, ctx) {
  shiny::moduleServer(id, function(input, output, session) {
    cov <- shiny::reactive({ e <- ctx$exp(); coverage_by_date(e$obs, e$plot_key, e$dates$date) })
    output$kpis <- shiny::renderUI({
      e <- ctx$exp(); shiny::req(e); o <- e$obs; cv <- cov()
      n_warn <- sum(e$issues$severity %in% c("warning", "error"))
      shiny::div(class = "kpi-row",
        kpi("Dates", nrow(e$dates), paste(range(e$dates$date), collapse = " → ")),
        kpi("Observation rows", format(nrow(o), big.mark = ","), "one side · one target · one date"),
        kpi("Targets observed", length(unique(o$.target_uid)), sprintf("%d series (target + side)", length(unique(o$.series_id)))),
        kpi("Expected targets", if (!is.null(e$plot_key)) nrow(e$plot_key) else "—",
            if (!is.null(e$plot_key)) "from plot_key.csv" else "no plot key: cannot be known"),
        kpi("Missing target-dates", if (!is.null(e$plot_key)) sum(cv$missing_targets) else "—", "expected but not observed"),
        kpi("Issues", n_warn, "warnings + errors, see below"))
    })
    output$dates <- DT::renderDT({
      e <- ctx$exp(); cv <- cov(); grp <- config_groups(e$configs, e$dates$date)
      d <- data.frame(date = e$dates$date, doy = as.integer(format(as.Date(gsub("_", "-", e$dates$date)), "%j")),
                      rows = e$dates$n_rows, passes = cv$passes, missing_targets = cv$missing_targets,
                      duplicate_rows = cv$identity_duplicate_rows, config = unname(grp[e$dates$date]),
                      last_rerun = e$dates$last_rerun_status, results_sha256 = substr(e$dates$results_sha256, 1, 12))
      DT::datatable(d, rownames = FALSE, selection = "single", class = "compact",
                    options = list(dom = "t", pageLength = 100, ordering = FALSE)) |>
        DT::formatStyle("last_rerun", color = DT::styleEqual("failed", "#B3261E"), fontWeight = DT::styleEqual("failed", "bold"))
    })
    shiny::observeEvent(input$dates_rows_selected, {
      ctx$set_focus_date(ctx$exp()$dates$date[input$dates_rows_selected])
    })
    output$config_diff <- shiny::renderUI({
      e <- ctx$exp(); diff <- config_differences(e$configs)
      if (!length(e$configs$flat)) return(empty_state("No configuration snapshots", "Consistency across dates is unknown."))
      if (!nrow(diff)) return(empty_state("All snapshots identical", sprintf("%d dates compared.", length(e$configs$flat)), "="))
      shiny::tags$table(class = "table table-sm config-diff",
        shiny::tags$thead(shiny::tags$tr(lapply(names(diff), shiny::tags$th))),
        shiny::tags$tbody(lapply(seq_len(nrow(diff)), function(i) shiny::tags$tr(
          shiny::tags$td(shiny::code(diff$key[i])),
          lapply(names(diff)[-1], function(d) shiny::tags$td(diff[[d]][i]))))))
    })
    output$issues <- shiny::renderUI({
      iss <- ctx$exp()$issues
      if (!nrow(iss)) return(empty_state("No issues detected", NULL, "✓"))
      iss <- iss[order(match(iss$severity, c("error", "warning", "info"))), ]
      shiny::tags$ul(class = "issue-list", lapply(seq_len(nrow(iss)), function(i) shiny::tags$li(
        class = paste0("issue-", iss$severity[i]),
        shiny::span(class = "issue-sev", iss$severity[i]), shiny::span(class = "issue-cat", iss$category[i]),
        if (!is.na(iss$date[i])) shiny::span(class = "issue-date", iss$date[i]), iss$message[i])))
    })
    output$traits <- DT::renderDT({
      t <- ctx$exp()$traits
      DT::datatable(t[t$family != "layer", ], rownames = FALSE, class = "compact",
                    options = list(dom = "tp", pageLength = 12))
    })
  })
}
