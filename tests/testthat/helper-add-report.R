# What the tests of adding a report share (test-srv-add-report-*.R).
# what the server showed and where it went, instead of the screen: the notes,
# the dialogs (as text) and the tabs chosen
watch_add <- function(env = parent.frame()) {
  shown <- new.env()
  shown$notes <- list()
  shown$modals <- list()
  shown$removed <- 0L
  shown$navs <- list()
  local_mocked_bindings(
    showNotification = function(ui, ..., type = "default") {
      shown$notes[[length(shown$notes) + 1L]] <- list(text = paste(as.character(ui), collapse = " "),
                                                      type = type)
      invisible("id")
    },
    showModal = function(ui, session = NULL) {
      shown$modals[[length(shown$modals) + 1L]] <- as.character(ui)
      invisible()
    },
    removeModal = function(session = NULL) {
      shown$removed <- shown$removed + 1L
      invisible()
    },
    .package = "shiny", .env = env)
  local_mocked_bindings(
    nav_select = function(id, selected = NULL, ...) {
      shown$navs[[length(shown$navs) + 1L]] <- c(id = id, selected = selected)
      invisible()
    },
    .package = "bslib", .env = env)
  # (a dialog's required-field message: said inside the dialog, #1203 G8)
  local_mocked_bindings(
    .dlg_say = function(session, mark = character(), all = mark, msg = NULL) {
      if (!is.null(msg)) shown$notes[[length(shown$notes) + 1L]] <- list(text = msg, type = "warning")
      invisible()
    },
    .env = env)
  shown
}

add_notes <- function(shown) vapply(shown$notes, function(n) n$text, "")
add_modal <- function(shown) shown$modals[[length(shown$modals)]]
add_nav <- function(shown, id) {
  v <- vapply(shown$navs, function(x) if (identical(x[["id"]], id)) x[["selected"]] else NA_character_, "")
  v <- v[!is.na(v)]
  if (length(v)) v[length(v)] else NA_character_
}
# an output's HTML as one string (NULL: ""), and as its text
add_html <- function(x) paste(as.character(x), collapse = "")
add_text <- function(x) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", add_html(x)))
add_row <- function(p, id) p$outputs[p$outputs$output_id == id, , drop = FALSE]
add_args <- function(p, id) .tpl_of(p, id)$args
# the arguments but the datasets the dialog writes and the set (the report's)
own_args <- function(p, id) {
  a <- add_args(p, id)
  a[setdiff(names(a), c("from", "subject_from", "population"))]
}

# a copy of the sample study (not run; built once per R session, helper.R)
# with the test series, its ID
sample_for_add <- function() {
  s <- suppressMessages(sample_study_copy(local_home(parent.frame())))
  # (the study's copy of the whole series, as create_study() makes one: the
  # add dialog lists the study's copies only)
  invisible(tfl_copy_templates(s$path, series = test_series))
  s$meta$study_id
}

# The builder's one button ("Trial run") pressed, as far as its preview: the
# step taken after the button is drawn is run; the RTF's run, a step later,
# is left out (test-trial-button.R is its test)
press_preview <- function(session) {
  n <- (session$userData$trial_presses %||% 0L) + 1L
  session$userData$trial_presses <- n
  session$setInputs(trial_run = n)
  t0 <- Sys.time()
  while (as.numeric(difftime(Sys.time(), t0, units = "secs")) < 0.3) later::run_now(0.05)
  wait_made(session, t0)
}

# till what is being made behind (a press's, or the app's own preview) is on
# the screen
wait_made <- function(session, t0 = Sys.time()) {
  session$flushReact()
  while (length(shiny::isolate(session$userData$making()))) {
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > 300) stop("the preview's ARD did not come")
    Sys.sleep(0.1)
    session$elapse(200)
  }
  session$flushReact()
}

# A figure's preview worked out in this R, not in one of its own, so that a
# test's mock of what it calls reaches it (R/preview_behind.R)
figure_preview_here <- function(env = parent.frame()) {
  start <- .own_r_start
  finish <- .own_r_finish
  testthat::local_mocked_bindings(
    .own_r_start = function(fun, args, wd, ...) {
      if (!identical(fun, ".figure_preview")) return(start(fun, args, wd, ...))
      # (a job that is over already)
      list(w = list(p = list(is_alive = function() FALSE), until = Sys.time()), tmp = tempfile(),
           value = do.call(fun, args, envir = asNamespace("tflplanner")))
    },
    .own_r_finish = function(job, ...) if ("value" %in% names(job)) job$value else finish(job, ...),
    .env = env)
}
