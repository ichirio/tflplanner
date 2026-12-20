# The one field dispatcher draws every template field as before (step 2 of
# s1-tools one-dispatcher-plan-2026-11-25.md: no visible change).  A walk,
# not cases: every parameter of every template of the sample study's series
# (SAMPLE-01, tflspec_v1) and of the test series (local_test_series()),
# drawn by tpl_widget() -- the template surface of field_ui() -- and by
# .legacy_tpl_widget(), the verbatim copy of tpl_widget() before the move
# (helper-legacy-fields.R), in the server's environment.  The two HTML
# strings must be the same.  Values: none (the default shown), "(none)"
# (tflspec::tfl_unset()) and the values field_samples() gives the field's
# type.  The callers' four ways: the dialog's required and more arguments
# (the suggestion, the data rows), the template card's (its args, rows and
# the "(none)" of a study reference), and the report's set (tpl_pop_widget()).

# a field's HTML (an error: its message -- both must fail alike); an id
# drawn at random by a widget made the same in both
.tdispatch_html <- function(f) {
  h <- tryCatch(as.character(htmltools::doRenderTags(shiny::isolate(f()))),
                error = function(e) paste("<error>", conditionMessage(e)))
  gsub("(bslib-[a-z-]+-)[0-9]+", "\\1N", h)
}

# a value in a failure's message
.tdispatch_show <- function(v) paste(deparse(v, width.cutoff = 200L), collapse = " ")

# the values a parameter is drawn with
.tdispatch_values <- function(x, n, type) {
  sm <- tryCatch(field_samples(x, n, x$name, kind = paste0("tpl:", type)), error = function(e) list())
  c(list(NULL, tflspec::tfl_unset()), sm)
}

test_that("every template field draws as before the dispatcher (the sample's series, the test series)", {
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
      # (the report's purpose, read by a required set's suggestion)
      session$setInputs(modal_desc = "Adverse events, safety population")
      env <- Filter(function(e) is.environment(e) && exists("tpl_widget", envir = e),
                    lapply(session$userData, function(x) if (is.function(x)) environment(x) else x))
      senv <- env[[1L]]
      new_w <- get("tpl_widget", envir = senv)
      old_w <- .legacy_tpl_widget
      environment(old_w) <- senv
      tpl_label <- get("tpl_label", envir = senv)
      same <- function(what, ...) {
        a <- list(...)
        new <- .tdispatch_html(function() do.call(new_w, a))
        old <- .tdispatch_html(function() do.call(old_w, a))
        acc$n <- acc$n + 1L
        if (!identical(new, old)) acc$bad <- c(acc$bad, what)
      }
      tt <- do.call(rbind, lapply(report_types(), .tpl_list))
      tps <- unique(c(tt$name, "tflplanner_test/params"))
      acc$tpls <- tps
      for (n in tps) {
        prm_all <- .tpl_params(n)
        prm <- .tpl_shown(prm_all)
        ds <- prm$data$default
        drows <- .tpl_data_rows(n, params = prm_all)
        id <- function(a) paste0("mtpl_", .tpl_id_part(n), "__", .tpl_id_part(a))
        for (x in prm_all) {
          type <- .tpl_type(x)
          acc$types <- c(acc$types, type)
          for (v in .tdispatch_values(x, n, type)) {
            what <- sprintf("%s: %s = %s [%s]", n, x$name, .tdispatch_show(v), type)
            # (the dialog: its required and more arguments)
            same(paste(what, "dialog"), id(x$name), x, v, dataset = ds, params = prm,
                 say_first = TRUE, tpl = n, rows = drows)
            # (the template card: the report's args, a study reference's "(none)")
            for (none in c(FALSE, TRUE)) {
              same(paste(what, "card, none =", none), paste0("tpl_", .tpl_id_part(n), "__", x$name), x, v,
                   ds, params = prm, args = list(data = ds), rows = drows, name = n, none = none,
                   label = shiny::span(class = "rp-tpl-arg-head", tpl_label(x, if (none) "key"),
                                       shiny::span(class = "rp-tpl-arg-marks", "mark")))
            }
          }
        }
        # (the report's set, asked first in the dialog)
        px <- .tpl_pop_param(prm_all)
        if (!is.null(px)) {
          px$unset <- "stop"
          for (v in list(NULL, "SAF")) {
            same(sprintf("%s: report set = %s", n, .tdispatch_show(v)), id("population"), px, v,
                 label = shiny::span("This report's population"), say_first = TRUE, tpl = n)
          }
        }
      }
    })))
  # (the walk reached the templates and the fields' types)
  expect_true("tflplanner_test/params" %in% acc$tpls)
  expect_gt(length(acc$tpls), 10L)
  expect_true(all(c("r", "levels", "pick", "picks", "text", "flag", "number") %in% acc$types))
  expect_gt(acc$n, 500L)
  expect_identical(utils::head(acc$bad, 20L), character())
})
