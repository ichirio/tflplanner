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
    dir <- rv$study$path
    nm <- .tpl_series_templates(.tpl_copied_lister(dir), dir)$name
    expect_gt(length(nm), 0L)
    # (read one a tick, beginning 0.3 s after the study opened: run until all
    # are there -- not until a pause, the beginning is one)
    read <- function() vapply(nm, function(n) any(startsWith(ls(.arg_defs_cache), paste0("template:", n, "@", dir, "@"))), NA)
    until <- Sys.time() + 120
    while (!all(read()) && Sys.time() < until) later::run_now(0.5)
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

test_that("a template is read again when one it extends has changed", {
  local_home()
  .arg_defs_reset()
  withr::defer(.arg_defs_reset())
  s <- new_study("S1")
  d <- dirname(.tpl_copy_file(s$path, paste0(test_series, "/x")))
  writeLines(c("name: own_base", "label: Base", "params:", "  aaa: {type: string}", "data:",
               "  - {id: ADSL, from: ADSL}"), file.path(d, "own_base.yml"))
  writeLines(c("name: own_leaf", "extends: own_base"), file.path(d, "own_leaf.yml"))
  nm <- paste0(test_series, "/own_leaf")
  f <- .tpl_copy_file(s$path, nm)
  defs <- .arg_defs(template = nm, study_dir = s$path)
  expect_identical(defs$name, "aaa")
  expect_identical(.tpl_series_head(nm, f, s$path)$label, "Base")
  expect_identical(.arg_defs(template = nm, study_dir = s$path), defs)
  expect_identical(.tpl_data_def_rows(nm, s$path)[[1L]]$from, "ADSL")
  # the leaf's own file as it was
  writeLines(c("name: own_base", "label: Another base", "params:", "  aaa: {type: string}", "  bbb: {type: string}", "data:",
               "  - {id: ADSL, from: ADLB}"), file.path(d, "own_base.yml"))
  expect_identical(.arg_defs(template = nm, study_dir = s$path)$name, c("aaa", "bbb"))
  expect_identical(.tpl_series_head(nm, f, s$path)$label, "Another base")
  expect_identical(.tpl_data_def_rows(nm, s$path)[[1L]]$from, "ADLB")
})

test_that("a template extends the definitions of its own folder only, those .tpl_files_key() has", {
  # (tflspec's rule: another series', in the same study, stops.  Should it
  # be allowed one day, the key must have that series' files too)
  local_home()
  s <- new_study("S1")
  base <- dirname(dirname(.tpl_copy_file(s$path, paste0(test_series, "/x"))))
  ext <- file.path(dirname(base), "own_ext")
  dir.create(file.path(ext, "templates"), recursive = TRUE)
  writeLines(sub(test_series, "own_ext", readLines(file.path(base, "series.yml")), fixed = TRUE), file.path(ext, "series.yml"))
  writeLines("name: own_base", file.path(base, "templates", "own_base.yml"))
  for (up in c("own_base", paste0(test_series, "/own_base"))) {
    writeLines(c("name: own_leaf", paste0("extends: ", up)), file.path(ext, "templates", "own_leaf.yml"))
    expect_error(tflspec::tfl_arg_defs(template = "own_ext/own_leaf", study_dir = s$path), "extends")
  }
})
