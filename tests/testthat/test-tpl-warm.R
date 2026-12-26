# The add-report dialog's first opening (#1086): the study's templates are
# read ahead once its screen is drawn (.tpl_warm()), and a template's
# parameters are made once from its definitions (.tpl_params()).

test_that("spec: 2-4-1-6 (tfl_dev 02-plan): the study's templates are read ahead, and the dialog reads none", {
  testthat::skip_on_cran()
  local_home()
  .arg_defs_reset()
  withr::defer(.arg_defs_reset())
  new_study("S1")
  env <- environment()
  calls <- 0L
  # (app_server() itself, so that the test reads its parts: rv, tpl_modal_ui)
  srv <- app_server
  formals(srv)["start"] <- list(open_study("S1"))
  shiny::testServer(srv, {
    session$flushReact()
    # (read one a tick: run until none is left)
    for (i in seq_len(500L)) if (!later::run_now(0.2)) break
    dir <- rv$study$path
    nm <- .tpl_series_templates(.tpl_copied_lister(dir), dir)$name
    expect_gt(length(nm), 0L)
    heads <- ls(.tpl_head_cache)
    defs <- ls(.arg_defs_cache)
    for (n in nm) {
      expect_true(any(startsWith(heads, paste0(n, " ")) & endsWith(heads, paste0(" ", dir))), info = n)
      expect_true(any(startsWith(defs, paste0("template:", n, "@", dir, "@"))), info = n)
    }
    real <- tflspec::tfl_arg_defs
    testthat::local_mocked_bindings(tfl_arg_defs = function(...) {
      calls <<- calls + 1L
      real(...)
    }, .package = "tflspec", .env = env)
    ui <- tpl_modal_ui()
    expect_s3_class(ui, "shiny.tag.list")
  })
  expect_identical(calls, 0L)
})

test_that("spec: 2-4-1-6 (tfl_dev 02-plan): a template's parameters are made once from its definitions", {
  local_home()
  .arg_defs_reset()
  withr::defer(.arg_defs_reset())
  s <- new_study("S1")
  .tpl_study_dir(s$path)
  withr::defer(.tpl_study_dir(NULL))
  nm <- .tpl_series_templates(.tpl_copied_lister(s$path), s$path)$name
  nm <- Filter(function(n) !is.null(.tpl_defs(n)), nm)[[1L]]
  made <- 0L
  real <- .tpl_params_from_defs
  local_mocked_bindings(.tpl_params_from_defs = function(defs) {
    made <<- made + 1L
    real(defs)
  })
  p1 <- .tpl_params(nm)
  p2 <- .tpl_params(nm)
  expect_identical(p1, p2)
  expect_gt(length(p1), 0L)
  expect_identical(made, 1L)
})
