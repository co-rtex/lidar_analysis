# Generic host for registered analyses (studio/analyses/*.R). This module never needs editing
# to add a new analysis.

analyses_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class = "view-head", shiny::h4("Analyses"),
               shiny::p(class = "muted", "Add-on analyses discovered from studio/analyses/. Each is one R file; see studio/README.md.")),
    shiny::div(class = "control-strip", shiny::selectInput(ns("which"), "Analysis", choices = NULL, width = "260px"),
               shiny::uiOutput(ns("controls"), class = "d-flex gap-3")),
    shiny::uiOutput(ns("description")),
    bslib::card(full_screen = TRUE, class = "plot-card", ggiraph::girafeOutput(ns("plot"), height = "520px")),
    bslib::card(bslib::card_header("Table"), shiny::tableOutput(ns("table"))))
}

analyses_server <- function(id, ctx) {
  shiny::moduleServer(id, function(input, output, session) {
    reg <- registered_analyses()
    shiny::updateSelectInput(session, "which", choices = stats::setNames(names(reg), vapply(reg, function(a) a$title, "")))
    a <- shiny::reactive({ shiny::req(input$which); reg[[input$which]] })
    actx <- shiny::reactive(list(exp = ctx$exp(), trait = ctx$trait(), trait_choices = trait_choices(ctx$exp()$traits),
                                 selected = ctx$selection(), focus_date = ctx$focus_date()))
    output$controls <- shiny::renderUI(a()$controls(session$ns, shiny::isolate(actx())))
    output$description <- shiny::renderUI(shiny::p(class = "muted", a()$description))
    res <- shiny::reactive({
      x <- a(); shiny::req(ctx$obs_focus())
      x$compute(ctx$obs_focus(), input, actx())
    })
    shown <- shiny::reactive(ctx$obs_focus()$.obs_id)
    output$plot <- ggiraph::renderGirafe({
      studio_girafe(a()$plot(res(), input, actx()), intersect(ctx$selection(), shown()))
    })
    observe_girafe_selection(input, "plot", shown, ctx$selection)
    output$table <- shiny::renderTable(if (!is.null(a()$table)) a()$table(res()), digits = 4, spacing = "xs", striped = TRUE, na = "—")
  })
}
