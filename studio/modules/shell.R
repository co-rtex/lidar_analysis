# Application shell: shared sidebar, origin banner, selection bar and the session context
# passed to every module.
#
# Session model:
#   * Experiment data are loaded read-only and cached per process (shared, immutable).
#   * Filters, focus date, trait and SELECTION live inside server(): one copy per browser
#     session. Nothing a user selects is visible to another session.

SVG_POINT_LIMIT <- as.integer(Sys.getenv("STUDIO_SVG_POINT_LIMIT", "15000"))

.exp_cache <- new.env(parent = emptyenv())

#' Cached, read-only experiment load. The key includes file mtimes so edits are picked up.
get_experiment <- function(dir) {
  files <- list.files(dir, pattern = "\\.(csv|yaml)$", recursive = TRUE, full.names = TRUE)
  key <- paste(dir, digest::digest(paste(files, file.mtime(files), collapse = ";")))
  if (!exists(key, envir = .exp_cache, inherits = FALSE)) assign(key, load_experiment(dir), envir = .exp_cache)
  get(key, envir = .exp_cache, inherits = FALSE)
}

experiment_choices <- function(dirs) {
  labels <- vapply(dirs, function(d) {
    m <- file.path(d, "dataset.yaml")
    origin <- if (file.exists(m)) (yaml::read_yaml(m)$origin %||% "undeclared") else "undeclared"
    sprintf("%s  [%s]", basename(d), toupper(origin))
  }, character(1))
  stats::setNames(dirs, labels)
}

#' Pure selection merge: a view that shows `shown` ids reports `event` as its selected subset.
#' Ids not shown by that view keep their state.
merge_selection <- function(current, shown, event) {
  union(setdiff(current, shown), intersect(as.character(unlist(event)), shown))
}

#' Wire a girafe output to the shared selection. Empty events are ignored (ggiraph sends one
#' on re-render); use "Clear selection" to empty the selection.
observe_girafe_selection <- function(input, output_id, shown_ids, selection) {
  shiny::observeEvent(input[[paste0(output_id, "_selected")]], {
    ev <- input[[paste0(output_id, "_selected")]]
    new <- merge_selection(selection(), shown_ids(), ev)
    if (!setequal(new, selection())) selection(new)
  }, ignoreInit = TRUE)
}

origin_banner <- function(exp) {
  cls <- switch(exp$origin, synthetic = "origin-synthetic", fixture = "origin-fixture", "origin-unknown")
  shiny::div(class = paste("origin-banner", cls), role = "status",
             shiny::tags$strong(toupper(exp$origin)), shiny::span(exp$origin_label),
             shiny::span(class = "origin-meta", sprintf("%s · %d dates · %d observation rows", exp$name,
                                                       nrow(exp$dates), nrow(exp$obs))))
}

empty_state <- function(title, body = NULL, icon = "○") {
  shiny::div(class = "empty-state", shiny::div(class = "empty-icon", icon), shiny::h5(title),
             if (!is.null(body)) shiny::p(body))
}

studio_ui <- function(experiments) {
  sidebar <- bslib::sidebar(
    width = 290, id = "sidebar", class = "studio-sidebar",
    shiny::selectInput("experiment", "Experiment", choices = experiment_choices(experiments)),
    shiny::selectInput("focus_date", "Focus date (single-date views)", choices = NULL),
    shiny::selectizeInput("dates", "Dates in scope (multi-date views)", choices = NULL, multiple = TRUE,
                          options = list(plugins = list("remove_button"), placeholder = "All dates")),
    shiny::selectInput("trait", "Primary trait", choices = NULL),
    bslib::accordion(
      open = FALSE, multiple = TRUE,
      bslib::accordion_panel(
        "Filters", icon = NULL,
        shiny::sliderInput("rows", "LiDAR rows", min = 1, max = 2, value = c(1, 2), step = 1, ticks = FALSE),
        shiny::checkboxGroupInput("sides", "Sides", choices = c("left", "right"), selected = c("left", "right"), inline = TRUE),
        shiny::selectizeInput("treatments", "Treatment", choices = NULL, multiple = TRUE,
                              options = list(placeholder = "All")),
        shiny::selectizeInput("genotypes", "Genotype", choices = NULL, multiple = TRUE,
                              options = list(placeholder = "All")),
        shiny::radioButtons("mapped", "Plot-key mapping", c("All" = "all", "Mapped" = "mapped", "Unmapped" = "unmapped"),
                            inline = TRUE),
        shiny::actionLink("reset_filters", "Reset filters"))),
    shiny::uiOutput("filter_summary"),
    shiny::hr(),
    shiny::div(class = "provenance-note", shiny::uiOutput("provenance")))

  bslib::page_navbar(
    title = shiny::span(class = "brand", "LiDAR Research Studio", shiny::span(class = "brand-tag", "prototype")),
    id = "nav", theme = studio_bs_theme(), sidebar = sidebar, fillable = FALSE,
    window_title = "LiDAR Research Studio (prototype)",
    header = shiny::tagList(
      shiny::tags$head(shiny::includeCSS(file.path(STUDIO_DIR, "www", "studio.css"))),
      shiny::useBusyIndicators(),
      shiny::uiOutput("banner"),
      selection_bar_ui("selbar")),
    bslib::nav_panel("Overview", overview_ui("overview")),
    bslib::nav_panel("Explorer", explorer_ui("explorer")),
    bslib::nav_panel("Field map", fieldmap_ui("fieldmap")),
    bslib::nav_panel("Time course", timecourse_ui("timecourse")),
    bslib::nav_panel("Ground truth", groundtruth_ui("groundtruth")),
    bslib::nav_panel("QC", qc_ui("qc")),
    bslib::nav_panel("Analyses", analyses_ui("analyses")),
    bslib::nav_spacer(),
    bslib::nav_item(shiny::span(class = "nav-note", "Exploratory · nothing here edits source data")))
}

studio_server <- function(experiments) {
  function(input, output, session) {
    exp <- shiny::reactive({
      shiny::req(input$experiment)
      tryCatch(get_experiment(input$experiment), error = function(e) {
        shiny::showNotification(paste("Could not load experiment:", conditionMessage(e)), type = "error", duration = NULL)
        NULL
      })
    })

    # Reset per-experiment controls when the experiment changes.
    shiny::observeEvent(exp(), {
      e <- exp(); shiny::req(e)
      d <- e$dates$date
      shiny::updateSelectInput(session, "focus_date", choices = d, selected = d[length(d)])
      shiny::updateSelectizeInput(session, "dates", choices = d, selected = character())
      tc <- trait_choices(e$traits)
      shiny::updateSelectInput(session, "trait", choices = tc,
                               selected = if ("height_m" %in% tc) "height_m" else unname(tc[1]))
      rr <- range(e$obs$.row, na.rm = TRUE); if (!all(is.finite(rr))) rr <- c(1, 1)
      shiny::updateSliderInput(session, "rows", min = rr[1], max = rr[2], value = rr)
      shiny::updateSelectizeInput(session, "treatments", choices = sort(unique(stats::na.omit(e$obs$treatment))), selected = character())
      shiny::updateSelectizeInput(session, "genotypes", choices = sort(unique(stats::na.omit(e$obs$genotype))), selected = character())
      selection(character())
    }, priority = 10)

    shiny::observeEvent(input$reset_filters, {
      e <- exp(); shiny::req(e)
      rr <- range(e$obs$.row, na.rm = TRUE)
      shiny::updateSliderInput(session, "rows", value = rr)
      shiny::updateCheckboxGroupInput(session, "sides", selected = c("left", "right"))
      shiny::updateSelectizeInput(session, "treatments", selected = character())
      shiny::updateSelectizeInput(session, "genotypes", selected = character())
      shiny::updateRadioButtons(session, "mapped", selected = "all")
    })

    filt <- shiny::reactive({
      e <- exp(); shiny::req(e)
      rr <- range(e$obs$.row, na.rm = TRUE)
      rows <- input$rows
      if (is.null(rows) || (rows[1] <= rr[1] && rows[2] >= rr[2])) rows <- NULL
      list(dates = input$dates, rows = rows, sides = input$sides, treatments = input$treatments,
           genotypes = input$genotypes, mapped = input$mapped %||% "all")
    })
    scope_dates <- shiny::reactive({ e <- exp(); shiny::req(e); if (length(input$dates)) sort(input$dates) else e$dates$date })
    obs_scope <- shiny::reactive({ f <- filt(); f$dates <- scope_dates(); apply_filters(exp()$obs, f) })
    obs_focus <- shiny::reactive({ shiny::req(input$focus_date); f <- filt(); f$dates <- input$focus_date; apply_filters(exp()$obs, f) })
    filter_desc <- shiny::reactive(describe_filters(filt()))

    selection <- shiny::reactiveVal(character())

    ctx <- list(exp = exp, obs_scope = obs_scope, obs_focus = obs_focus, scope_dates = scope_dates,
                focus_date = shiny::reactive(input$focus_date), trait = shiny::reactive(input$trait),
                filters = filt, filter_desc = filter_desc, selection = selection,
                set_focus_date = function(d) shiny::updateSelectInput(session, "focus_date", selected = d),
                goto = function(tab) bslib::nav_select("nav", tab, session = session))

    output$banner <- shiny::renderUI({ e <- exp(); shiny::req(e); origin_banner(e) })
    output$filter_summary <- shiny::renderUI({
      shiny::req(exp())
      shiny::div(class = "filter-summary",
                 shiny::span(sprintf("%d observations in scope", nrow(obs_scope()))),
                 shiny::span(sprintf("%d on focus date", nrow(obs_focus()))),
                 shiny::span(class = "muted", paste("Filters:", filter_desc())))
    })
    output$provenance <- shiny::renderUI({
      e <- exp(); shiny::req(e)
      shiny::tagList(shiny::tags$b("Source (read-only)"), shiny::br(),
                     shiny::code(e$dir), shiny::br(),
                     sprintf("%d results.csv files; identity adapter: PROVISIONAL", sum(e$dates$n_rows > 0)))
    })

    selection_bar_server("selbar", ctx)
    overview_server("overview", ctx)
    explorer_server("explorer", ctx)
    fieldmap_server("fieldmap", ctx)
    timecourse_server("timecourse", ctx)
    groundtruth_server("groundtruth", ctx)
    qc_server("qc", ctx)
    analyses_server("analyses", ctx)
    invisible(ctx)
  }
}

# ---- Selection bar ------------------------------------------------------------------------

selection_bar_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "selection-bar", shiny::uiOutput(ns("summary"), inline = TRUE),
             shiny::actionButton(ns("details"), "Measurements", class = "btn-sm btn-outline-secondary"),
             shiny::actionButton(ns("series"), "Extend to whole series", class = "btn-sm btn-outline-secondary"),
             shiny::actionButton(ns("clear"), "Clear selection", class = "btn-sm btn-outline-danger"))
}

selection_bar_server <- function(id, ctx) {
  shiny::moduleServer(id, function(input, output, session) {
    sel_obs <- shiny::reactive({ o <- ctx$exp()$obs; o[o$.obs_id %in% ctx$selection(), , drop = FALSE] })
    output$summary <- shiny::renderUI({
      s <- sel_obs()
      if (!nrow(s)) return(shiny::span(class = "sel-empty", "No selection · click or lasso marks in any view; selection is shared across views in this session only"))
      labs <- unique(paste0(s$.target_label, " ", substr(s$side, 1, 1), " ", s$date))
      shiny::span(class = "sel-active",
                  shiny::tags$b(sprintf("%d selected observation%s", nrow(s), if (nrow(s) == 1) "" else "s")),
                  sprintf(" · %d series · %d targets · ", length(unique(s$.series_id)), length(unique(s$.target_uid))),
                  shiny::span(class = "sel-labels", paste(utils::head(labs, 6), collapse = ", "),
                              if (length(labs) > 6) sprintf(" +%d more", length(labs) - 6)))
    })
    shiny::observeEvent(input$clear, ctx$selection(character()))
    shiny::observeEvent(input$series, {
      o <- ctx$exp()$obs
      ser <- unique(o$.series_id[o$.obs_id %in% ctx$selection()])
      ctx$selection(union(ctx$selection(), o$.obs_id[o$.series_id %in% ser]))
    })
    shiny::observeEvent(input$details, {
      shiny::showModal(shiny::modalDialog(
        title = "Selected observations", size = "xl", easyClose = TRUE,
        shiny::p(class = "muted", "One row per observation (one side of one target on one date). Values are exactly as read from results.csv."),
        DT::DTOutput(session$ns("table")), footer = shiny::modalButton("Close")))
    })
    output$table <- DT::renderDT({
      s <- sel_obs(); tr <- numeric_traits(ctx$exp()$traits)
      d <- s[order(s$.target_uid, s$side, s$date), c(".target_label", "side", "date", "scan_name", "breeder_id",
                                                     intersect(c("genotype", "treatment"), names(s)), ".dup_count", tr)]
      names(d)[names(d) == ".target_label"] <- "target"
      names(d)[names(d) == ".dup_count"] <- "dup_rows"
      DT::datatable(d, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE, dom = "tip"),
                    class = "compact stripe")
    })
  })
}
