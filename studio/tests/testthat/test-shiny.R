test_that("merge_selection keeps ids a view does not show", {
  expect_equal(sort(merge_selection(c("a", "b", "x"), shown = c("a", "b", "c"), event = c("b", "c"))), c("b", "c", "x"))
  expect_equal(merge_selection(character(), c("a"), NULL), character())
})

exps <- discover_experiments(file.path(STUDIO_DIR, "data"))
syn <- exps[grepl("SYNTHETIC_Alfalfa", exps)]

test_that("selection set in one view propagates to the other modules", {
  shiny::testServer(studio_server(exps), {
    session$setInputs(experiment = syn, focus_date = "2026_06_18", trait = "height_m", sides = c("left", "right"), mapped = "all")
    o <- ctx$obs_focus(); id <- o$.obs_id[which.max(o$height_m)]
    ctx$selection(id)
    expect_equal(ctx$selection(), id)
    # Time course module sees the series, field map layout contains the id.
    expect_true(id %in% field_map_layout(qc_flags(ctx$obs_focus(), "height_m"), ctx$exp()$plot_key)$obs$.obs_id)
    # Extending to the whole series adds every date of that series and nothing else.
    session$setInputs(`selbar-series` = 1)
    s <- ctx$exp()$obs[ctx$exp()$obs$.obs_id %in% ctx$selection(), ]
    expect_equal(length(unique(s$.series_id)), 1); expect_equal(nrow(s), 6)
    session$setInputs(`selbar-clear` = 1)
    expect_length(ctx$selection(), 0)
  })
})

test_that("sessions are isolated: selection in one session is not visible in another", {
  ctx_a <- NULL; ctx_b <- NULL
  shiny::testServer(studio_server(exps), {
    session$setInputs(experiment = syn, focus_date = "2026_06_18")
    ctx$selection(ctx$obs_focus()$.obs_id[1:3]); ctx_a <<- ctx$selection()
  })
  shiny::testServer(studio_server(exps), {
    session$setInputs(experiment = syn, focus_date = "2026_06_18")
    ctx_b <<- ctx$selection()
  })
  expect_length(ctx_a, 3); expect_length(ctx_b, 0)
})

test_that("filters change scope without touching the cached experiment", {
  shiny::testServer(studio_server(exps), {
    session$setInputs(experiment = syn, focus_date = "2026_05_21", sides = "left", mapped = "mapped", rows = c(2, 3))
    o <- ctx$obs_focus()
    expect_true(all(o$side == "left" & o$.mapped & o$.row %in% 2:3))
    expect_gt(nrow(ctx$exp()$obs), nrow(o))
  })
})

test_that("violin_by_row analysis registered without editing the app", {
  a <- registered_analyses()
  expect_true("violin_by_row" %in% names(a))
  e <- load_experiment(SYN_DIR)
  r <- a$violin_by_row$compute(e$obs[e$obs$date == "2026_05_21", ], list(trait = "height_m", split_sides = TRUE), list(trait = "height_m"))
  expect_s3_class(a$violin_by_row$plot(r, list(), list(exp = e, selected = character())), "ggplot")
  expect_equal(sum(r$summary$n) + sum(r$summary$n_missing) + sum(r$summary$n_nonfinite), sum(!is.na(r$obs$.row)))
})

test_that("violin_by_row: empty states show a validation message, not a ggplot2 scale warning", {
  a <- registered_analyses()$violin_by_row
  e <- load_experiment(FIX_DIR)
  ctx <- list(exp = e, selected = character())
  plot_of <- function(obs) a$plot(a$compute(obs, list(trait = "height_m", split_sides = TRUE), list(trait = "height_m")),
                                  list(), ctx)
  # Normal case: builds without any warning.
  expect_no_warning(ggplot2::ggplot_build(plot_of(e$obs)))
  # Stale focus date (no rows), trait with no finite value, no parsable LiDAR row.
  all_na <- e$obs; all_na$height_m <- NA_real_
  no_row <- e$obs; no_row$.row <- NA
  for (obs in list(e$obs[0, ], all_na, no_row)) expect_error(plot_of(obs), class = "validation")
})
