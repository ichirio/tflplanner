# What a save refuses by a rule of the report's template is said on the card
# before it: in the head and at the arguments the rule names

refused_study <- function(home) {
  s <- suppressMessages(sample_study_copy(home))
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(
    "T-REF", "table", label = "AEs",
    template = list(name = "tflspec_v1/t_hierarchy", args = list(population = "SAF", by = "TRT01A"))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "AEs", population = "SAF")
  suppressWarnings(suppressMessages(save_study(s, home = home)))
}

test_that("a rule's refusal is on the card as soon as it holds, and goes with its reason", {
  skip_on_cran()
  home <- local_home()
  s <- refused_study(home)
  bad <- s$planner$spec$outputs[["T-REF"]]
  bad$template$args$compare <- "Drug A"
  e <- tryCatch(suppressWarnings(suppressMessages(tflspec::tfl_resolve_output(bad, s$planner$spec$study))),
                error = function(e) e)
  skip_if(!inherits(e, "tflspec_template_refused"), "a tflspec whose rules do not say so")
  expect_null(.tpl_refused(s$planner, "T-REF"))
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    session$setInputs(target = "T-REF", nav = "make", step = "ard", content_nav = "content")
    head <- function() paste(as.character(output$tpl_card_head$html), collapse = "")
    card <- function() paste(as.character(output$tpl_card_ard$html), collapse = "")
    expect_false(grepl("rp-tpl-refused", paste(head(), card())))
    session$setInputs(tpl_tflspec_v1_t_hierarchy__compare = "Drug A")
    expect_identical(as.character(unlist(.tpl_of(rv$p, "T-REF")$args$compare)), "Drug A")
    r <- .tpl_refused(rv$p, "T-REF")
    expect_true("compare" %in% r$args)
    expect_false(grepl("(): ", r$text, fixed = TRUE))
    say <- htmltools::htmlEscape(r$text)
    expect_match(head(), say, fixed = TRUE)
    expect_match(head(), "tpl_goto_missing", fixed = TRUE)
    # at the field, which is on top, not folded
    h <- card()
    expect_match(h, say, fixed = TRUE)
    expect_match(h, "rp-tpl-missing", fixed = TRUE)
    # it is no empty argument: the preview says the same words
    expect_length(.tpl_missing_report(rv$p, "T-REF"), 0L)
  }))
})

test_that("Trial run says the rule and runs nothing that could only fail", {
  skip_on_cran()
  home <- local_home()
  s <- refused_study(home)
  s$planner$spec$outputs[["T-REF"]]$template$args$compare <- "Drug A"
  skip_if(is.null(.tpl_refused(s$planner, "T-REF")), "a tflspec whose rules do not say so")
  said <- character()
  runs <- 0L
  note <- .error_note_ui
  not_run <- function(...) {
    runs <<- runs + 1L
    stop("not to be run")
  }
  testthat::local_mocked_bindings(
    .error_note_ui = function(msg, ...) {
      said <<- c(said, paste(as.character(msg), collapse = " "))
      note(msg, ...)
    },
    fetch_ard = not_run, .fetch_ard_start = not_run)
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    session$setInputs(target = "T-REF", nav = "make", step = "content", content_nav = "content")
    said <<- character()
    press_preview(session)
    expect_identical(runs, 0L)
    expect_identical(said, .tpl_refused(rv$p, "T-REF")$text)
  }))
})
