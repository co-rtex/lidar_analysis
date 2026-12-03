# Analysis registry. An analysis is one file in studio/analyses/ that calls
# register_analysis(). The app discovers these files at start-up; adding an analysis never
# requires editing app.R or any module.
#
# An analysis supplies:
#   id, title, description
#   controls(ns, ctx)    -> UI for its own options (ctx: traits, grouping choices)
#   compute(obs, input, ctx) -> any object (pure; no reactives)
#   plot(result, input, ctx) -> ggplot (ggiraph geoms with data_id = .obs_id link to selection)
#   table(result)        -> data.frame shown below the plot (optional)

.studio_registry <- new.env(parent = emptyenv())

register_analysis <- function(id, title, description, controls, compute, plot, table = NULL) {
  stopifnot(is.character(id), is.function(compute), is.function(plot))
  assign(id, list(id = id, title = title, description = description, controls = controls,
                  compute = compute, plot = plot, table = table), envir = .studio_registry)
  invisible(id)
}

registered_analyses <- function() mget(sort(ls(.studio_registry)), envir = .studio_registry)

load_analyses <- function(dir) {
  for (f in sort(list.files(dir, pattern = "\\.R$", full.names = TRUE))) sys.source(f, envir = globalenv())
  invisible(registered_analyses())
}
