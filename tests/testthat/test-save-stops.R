# A save that would make programs stop which had no stop before: said first,
# with the reports and the reason, and nothing is saved until the user says so.

test_that(".program_stop() reads the stop a program always runs into, and no other", {
  expect_identical(.program_stop(c("x <- 1", "if (!nrow(x)) stop(\"no\")")), NA_character_)
  expect_identical(.program_stop(c("x <- 1", "  stop(\"inner\")")), NA_character_)
  expect_identical(.program_stop(c("x <- 1", "stop(\"{COMPANY} has no value\", call. = FALSE)", "y")),
                   "{COMPANY} has no value")
  expect_identical(.program_stop(c("stop(paste(\"a\",", "  \"b\"))")), "")
})

test_that("a save that would newly stop programs asks first, and saves nothing until told to", {
  skip_on_cran()
  home <- local_home()
  suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  suppressMessages(save_study(s, home = home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  root <- s$path
  id <- Filter(function(i) !is.null(.tpl_of(s$planner, i)), s$planner$outputs$output_id)[[1L]]
  prog <- file.path(root, study_layout()[["programs_tfl"]], report_info(s$planner, id)$program)
  # a page key tflspec does not take
  broken <- function(p) {
    p$spec$outputs[[id]]$page$rtf_header <- list(no_such_key = 1)
    p
  }
  asked <- NULL
  local_mocked_bindings(.save_stops_modal = function(stops, t = identity, ...) {
    asked <<- stops
    shiny::modalDialog("asked")
  })
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    files <- list.files(root, recursive = TRUE, full.names = TRUE, all.files = TRUE)
    was <- tools::md5sum(files)
    rv$p <- broken(rv$p)
    expect_no_warning(session$setInputs(save = 1))
    expect_identical(unique(asked$id), id)
    expect_match(asked$reason, "^a key it does not take:.*no_such_key")
    # nothing written, still unsaved
    expect_identical(tools::md5sum(files), was)
    expect_true(session$userData$dirty())
    # said yes: saved, and not asked again
    asked <<- NULL
    expect_no_warning(session$setInputs(save_stops_ok = 1))
    expect_null(asked)
    expect_false(session$userData$dirty())
    expect_match(.program_stop(readLines(prog, encoding = "UTF-8")), "no_such_key")
    session$setInputs(save = 2)
    expect_null(asked)
  })
  # asked by "Save and close": it closes once the answer is saved, not before,
  # and not by an answer to a later save of its own
  id <- Filter(function(i) !is.null(.tpl_of(s$planner, i)), s$planner$outputs$output_id)[[2L]]
  closed <- 0L
  real <- later::later
  local_mocked_bindings(later = function(func, ...) {
    if (any(grepl("stopApp", deparse(func), fixed = TRUE))) closed <<- closed + 1L else real(func, ...)
  }, .package = "later")
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    good <- rv$p
    broken <- function(p) {
      p$spec$outputs[[id]]$page$rtf_header <- list(no_such_key = 1)
      p
    }
    rv$p <- broken(rv$p)
    session$setInputs(close_app = 1)
    session$setInputs(close_save = 1)
    expect_identical(unique(asked$id), id)
    expect_identical(closed, 0L)
    session$setInputs(save_stops_ok = 1)
    expect_false(session$userData$dirty())
    expect_identical(closed, 1L)
    # "Save and close", the question cancelled; then Save: answered, still open
    rv$p <- good
    session$setInputs(save = 1)
    expect_false(session$userData$dirty())
    rv$p <- broken(rv$p)
    session$setInputs(close_save = 2)
    expect_true(session$userData$dirty())
    session$setInputs(save = 2)
    session$setInputs(save_stops_ok = 2)
    expect_false(session$userData$dirty())
    expect_identical(closed, 1L)
  })
  # a call of its own (save_study()) saves as ever
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  expect_no_error(suppressMessages(save_study(s, home = home)))
})

test_that("a reason says the same for each report it holds for", {
  why <- c("tflplanner: the definition of T-1 does not hold: {COMPANY} has no value (header line 1 of report T-1): give it",
           "report T-1: a key it does not take:\n  - `x`")
  expect_identical(.stop_reason(why[1L], "T-1"), "{COMPANY} has no value (header line 1): give it")
  expect_identical(.stop_reason(why[2L], "T-1"), "a key it does not take:\n  - `x`")
  expect_identical(.stop_reason("other", "T-1"), "other")
  ja <- .stop_reason_view(paste(c("{COMPANY} has no value (header line 1): give it in the report's `tokens:` (or `tokens =`), or under `tokens:` in study.yml or options.yml (`''` prints empty)", 2:5), collapse = "\n"),
                          function(x) tr(x, "ja"))
  expect_match(ja, "{COMPANY} \u306b\u5024\u304c\u3042\u308a\u307e\u305b\u3093", fixed = TRUE)
  expect_match(ja, "\n3\n...$")
})

test_that("the question names the reports by their reason, in the screen's language", {
  st <- data.frame(id = c(paste0("T-", 1:10), "F-1", "F-1"), program = "x",
                   reason = c(rep("{COMPANY} has no value", 10L), "other", "other"))
  h <- as.character(.save_stops_modal(st, function(x) tr(x, "ja")))
  expect_match(h, "11 \u4ef6\u306e\u5e33\u7968", fixed = TRUE)
  expect_match(h, "T-8", fixed = TRUE)
  expect_false(grepl("T-9", h, fixed = TRUE))
  expect_match(h, "\u307b\u304b 2 \u4ef6", fixed = TRUE)
  expect_match(h, "{COMPANY} has no value", fixed = TRUE)
  n <- lengths(regmatches(h, gregexpr("F-1<", h, fixed = TRUE)))
  expect_identical(n, 1L)
})
