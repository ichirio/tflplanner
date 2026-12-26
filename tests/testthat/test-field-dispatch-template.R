# Every field of every template draws.  A walk, not cases: every parameter of
# every template of the sample study's series (SAMPLE-01, tflspec_v1) and of
# the test series (local_test_series()), drawn by tpl_widget() -- the template
# surface of field_ui() -- in the server's environment as the template's card
# draws it, with and without the "(none)" of a study reference.  Values: none
# (the default shown), "(none)" (tflspec::tfl_unset()) and the values
# field_samples() gives the field's type.  Each draws without an error and has
# the field's id.  The argument of role population (a pick of the study's
# populations, test-srv-add-report-gaps.R) and a column header (the header's
# own form, test-header-arg.R) are drawn another way and have their own tests.

# a field's HTML; an error: its message
.tdispatch_html <- function(f) {
  tryCatch(as.character(htmltools::doRenderTags(shiny::isolate(f()))),
           error = function(e) paste("<error>", conditionMessage(e)))
}

# a value in a failure's message
.tdispatch_show <- function(v) paste(deparse(v, width.cutoff = 200L), collapse = " ")

# the values a parameter is drawn with
.tdispatch_values <- function(x, n, type) {
  sm <- tryCatch(field_samples(x, n, x$name, kind = paste0("tpl:", type)), error = function(e) list())
  c(list(NULL, tflspec::tfl_unset()), sm)
}

test_that("every template field draws, with every kind of value (the sample's series, the test series)", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  local_test_series()
  acc <- new.env()
  acc$n <- 0L
  acc$bad <- character()
  acc$types <- character()
  acc$tpls <- character()
  suppressWarnings(suppressMessages(shiny::testServer(
    function(input, output, session) app_server(input, output, session, s), {
      env <- Filter(function(e) is.environment(e) && exists("tpl_widget", envir = e),
                    lapply(session$userData, function(x) if (is.function(x)) environment(x) else x))
      tpl_widget <- get("tpl_widget", envir = env[[1L]])
      tpl_label <- get("tpl_label", envir = env[[1L]])
      draws <- function(what, id, ...) {
        h <- .tdispatch_html(function() tpl_widget(id, ...))
        acc$n <- acc$n + 1L
        if (startsWith(h, "<error>")) acc$bad <- c(acc$bad, paste(what, h)) else
          if (!grepl(id, h, fixed = TRUE)) acc$bad <- c(acc$bad, paste(what, "has no", id))
      }
      tt <- do.call(rbind, lapply(report_types(), .tpl_list))
      tps <- unique(c(tt$name, "tflplanner_test/params"))
      acc$tpls <- tps
      for (n in tps) {
        prm_all <- .tpl_params(n)
        prm <- .tpl_shown(prm_all)
        drows <- .tpl_data_rows(n, params = prm_all)
        role <- .tpl_role_arg(prm_all)
        for (x in prm_all) {
          if (identical(x$name, role) || .tpl_is_header(x)) next
          type <- .tpl_type(x)
          acc$types <- c(acc$types, type)
          for (v in .tdispatch_values(x, n, type)) {
            what <- sprintf("%s: %s = %s [%s]", n, x$name, .tdispatch_show(v), type)
            for (none in c(FALSE, TRUE)) {
              draws(paste(what, "none =", none), paste0("tpl_", .tpl_id_part(n), "__", x$name), x, v,
                    params = prm, rows = drows, name = n, tpl = n, none = none,
                    label = shiny::span(class = "rp-tpl-arg-head", tpl_label(x, if (none) "key"),
                                        shiny::span(class = "rp-tpl-arg-marks", "mark")))
            }
          }
        }
      }
    })))
  # (the walk reached the templates and the fields' types)
  expect_true("tflplanner_test/params" %in% acc$tpls)
  expect_gt(length(acc$tpls), 10L)
  expect_true(all(c("r", "levels", "pick", "picks", "text", "flag", "number") %in% acc$types))
  expect_false("population" %in% acc$types)
  expect_gt(acc$n, 500L)
  expect_identical(utils::head(acc$bad, 20L), character())
})
