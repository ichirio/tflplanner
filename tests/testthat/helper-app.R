# Shared by the app's tests: a home of its own, two studies, a server

# started on one of them.



# The series folder tflspec is told (.series_dir_option(): the screens,
# the copy and the programs set it for the home, by design) put back when
# the calling test ends, so no later test reads a removed home -- as
# test-series-screen.R does for its file.  One left by an earlier test of the
# worker (a folder in the session's temporary folder) is dropped first: tflspec
# would go on reading it, not this test's home.  Put back last in, first out.
local_series_opt <- function(env = parent.frame()) {
  was <- list(dir = getOption("tflspec.series_dir"), set = .series_opt[["tflspec.series_dir"]])
  if (!is.null(was$dir) && startsWith(.real_path(was$dir), .real_path(tempdir()))) {
    options(tflspec.series_dir = NULL)
    # (assign(): `<-` would make a .series_opt of this function's own, and
    # substitute() below would put its value in place of the name)
    assign("tflspec.series_dir", NULL, envir = .series_opt)
    was <- list(dir = NULL, set = NULL)
  }
  do.call(on.exit, list(substitute({
    options(tflspec.series_dir = was$dir)
    .series_opt[["tflspec.series_dir"]] <- was$set
  }), add = TRUE, after = FALSE), envir = env)
  invisible(was)
}

local_home <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  local_code_context(env)
  local_series_opt(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE, after = FALSE), envir = env)
  # (new reports minimal: the tests look at what a dialog gives the report; the
  # full form, the app's default, has its own in test-report-params.R)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "ws"),
                                    report_params = "minimal"))
  home
}

two_studies <- function() {
  p1 <- add_output(new_planner(), "A", process_code = "a <- 1",
                   description = "first")
  p2 <- add_output(new_planner(), "B", process_code = "b <- 2",
                   description = "second")
  new_study("S1", planner = p1)
  new_study("S2", planner = p2)
}

# The whole app's server, started on a study.  5-10 s a block: off on CRAN
# (its check time), run on CI and locally (NOT_CRAN=true)
server_for <- function(study) {
  testthat::skip_on_cran()
  start <- open_study(study)
  function(input, output, session) {
    # (a form's edit is applied once the form is drawn, not 1.5 s after:
    # .form_live())
    session$userData$form_settle <- 0
    app_server(input, output, session, start)
  }
}

# Another report opened in a server_for() session.  With unsaved changes
# the app asks first (Save, Discard or Cancel: the forms apply their edits
# at once); a test that goes on with its edits answers Save, as a user who
# keeps them does.  Not asked (nothing unsaved): only the report opened.
# The other inputs (`...`: a step, a switch) are set on the report opened.
open_report <- function(session, target, ...) {
  session$setInputs(target = target)
  if (!identical(shiny::isolate(session$userData$current()), target)) {
    n <- (session$userData$switch_saves %||% 0) + 1
    session$userData$switch_saves <- n
    session$setInputs(switch_save = n)
  }
  if (...length()) session$setInputs(...)
  invisible()
}

# A template report's argument cards of every step, as one text: an
# argument is drawn in the step its `step:` names (data, analysis, content,
# page), the content step's card `main`
tpl_cards_html <- function(output, main = "tpl_card") {
  one <- function(o) tryCatch(paste(as.character(output[[o]]$html), collapse = ""),
                              error = function(e) "")
  paste(vapply(c("tpl_card_data", "tpl_card_ard", main, "tpl_card_page"), one, ""), collapse = " ")
}

# A study made for a test: create_study() with the series every test study
# starts from (a study's series is chosen when it is made, canon 11-24)
test_series <- "tflspec_v1"
new_study <- function(study_id, ...) create_study(study_id, series = test_series, ...)
# (a planner of no study bridges with the test series: .planner_series())
options(tflplanner.series = test_series)

# A template report's arguments put in the builder, as after Add (spec
# 2-4-1: the dialog asks none): the report chosen, its cards drawn (their
# fields' observers then bound), then each field set.
tpl_fill <- function(session, output, rid, args = list()) {
  tp <- .tpl_of(session$userData$rv$p, rid)
  if (is.null(tp)) return(invisible(rid))
  suppressWarnings(suppressMessages({
    session$setInputs(target = rid, nav = "make", step = "data", content_nav = "content")
    for (o in c("tpl_card_head", "tpl_card_data", "tpl_card_ard", "tpl_card", "tpl_card_lf",
                "tpl_card_fig", "tpl_card_page")) try(output[[o]], silent = TRUE)
    for (a in names(args)) {
      do.call(session$setInputs, stats::setNames(list(args[[a]]),
                                                  paste0("tpl_", .tpl_id_part(tp$name), "__", .tpl_id_part(a))))
    }
  }))
  invisible(rid)
}

# The report left and opened again: its cards are drawn whole (a card the page
# has already is not sent again, so its output holds only the mark for that)
tpl_reopen <- function(session, rid) {
  session$userData$current(NULL)
  session$flushReact()
  session$userData$current(rid)
  session$flushReact()
  invisible(rid)
}
