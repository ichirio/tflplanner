# The list to choose a report from (R/report_picker.R) and the study of
# many reports it is tried on (R/sample_big.R)

test_that("a report's section, state and search", {
  expect_identical(.report_section(c("T-14-1-1", "L-16-2-7", "F-14-2-3", "T-14", "X"),
                                   c("table", "listing", "figure", "table", "listing")),
                   c("14.1", "16.2", "14.2", "14", "listing"))
  expect_identical(.section_order(c("14.4", "15.2", "14.10", "14.3", "listing", "9.1")),
                   c("9.1", "14.3", "14.4", "14.10", "15.2", "listing"))
  expect_identical(.report_state(c("built", "outdated", "not built", "error", NA, "built"),
                                 c("ok", "ok", "ok", "ok", "not run", "error")),
                   c("ok", "outdated", "not built", "error", "not built", "error"))
  rows <- data.frame(output_id = c("T-14-1-1", "T-14-3-1", "L-16-2-7"),
                     title = c("Demographics", "Adverse events by SOC", "Listing of adverse events"),
                     section = c("14.1", "14.3", "16.2"),
                     population = c("SAF", "SAF", ""), datasets = c("ADSL", "ADAE | ADSL", "ADAE"),
                     state = c("ok", "error", "not built"), stringsAsFactors = FALSE)
  # every word somewhere; the ID as typed, full width, any case
  expect_identical(.report_filter(rows, "adverse")$output_id, c("T-14-3-1", "L-16-2-7"))
  expect_identical(.report_filter(rows, "adverse listing")$output_id, "L-16-2-7")
  expect_identical(.report_filter(rows, "T-14-3")$output_id, "T-14-3-1")
  expect_identical(.report_filter(rows, "\uff34\uff0d\uff11\uff14\uff0d\uff11")$output_id, "T-14-1-1")
  expect_identical(.report_filter(rows, "adae")$output_id, c("T-14-3-1", "L-16-2-7"))
  expect_identical(.report_filter(rows, "", "error")$output_id, "T-14-3-1")
  expect_identical(.report_filter(rows, "adverse", "not built")$output_id, "L-16-2-7")
  expect_identical(nrow(.report_filter(rows, "xyz")), 0L)
  # the hidden column a table searches
  k <- .report_search_keys(rows, c("L-16-2-7", "NEW"))
  expect_match(k[1], "listingofadverseevents", fixed = TRUE)
  expect_identical(k[2], "new")
})

test_that("a study of many reports, in sections, its states mixed", {
  skip_on_cran()
  home <- local_home()
  s <- .make_big_study(60L, root = file.path(home, "ws"), home = home)
  r <- .report_rows(s$planner, ard_status(s, "run"), .report_run_light(s))
  expect_identical(nrow(r), 60L)
  # (the sample's reports and their sections, 14.0 the study information's)
  expect_identical(length(unique(r$section)), 11L)
  expect_true(all(c("ok", "outdated", "not built", "error") %in% r$state))
  expect_true(all(nzchar(r$title)))
  # the light run state reads what study_status() reads from the files
  full <- study_status(s)
  light <- .report_run_light(s)
  # (one that ran well, its ARD failed or outdated: study_status() says the
  # ARD's state, as the list does)
  ard <- ard_status(s, "run")
  ard <- ard$state[match(full$output_id, ard$output_id)]
  k <- light$status == "ok" & ard %in% c("error", "outdated")
  expect_identical(full$status[k], ard[k])
  expect_identical(r$state[match(full$output_id[k], r$output_id)], ard[k])
  same <- !k & full$status %in% c("ok", "error", "not run", "outdated")
  expect_identical(light$status[same], full$status[same])
  # the same each time
  s2 <- .make_big_study(60L, root = file.path(home, "ws2"), home = home, study_id = "BIG-B")
  expect_identical(ard_status(s2, "run")$state, ard_status(s, "run")$state)
})

test_that("the list chooses the report; the tables search the same way", {
  skip_on_cran()
  home <- local_home()
  .make_big_study(30L, root = file.path(home, "ws"), home = home, study_id = "BIG-30")
  shiny::testServer(server_for("BIG-30"), {
    session$setInputs(nav = "make", side = TRUE)
    h <- output$`rp-list`$html
    expect_match(h, "T-14-1-1", fixed = TRUE)
    expect_match(h, "Study standard", fixed = TRUE)
    expect_match(h, "14.1 (", fixed = TRUE)
    # a search
    session$setInputs(`rp-q` = "adverse")
    h <- output$`rp-list`$html
    expect_match(h, "T-14-3-1", fixed = TRUE)
    expect_false(grepl("T-14-1-2", h, fixed = TRUE))
    expect_match(h, "of 30 reports", fixed = TRUE)
    # a click chooses it (the chooser itself is the browser's: its value
    # comes back as input$target)
    expect_no_error(session$setInputs(`rp-pick` = "T-14-3-11"))
    session$setInputs(target = "T-14-3-11")
    # (marked in place, rp-now: the list is not drawn again, #1203)
    expect_identical(shiny::isolate(session$userData$current()), "T-14-3-11")
    # the folded chooser's choice is taken, also when the server doesn't know
    # yet that the list is folded
    asked <- character()
    session$sendInputMessage <- function(inputId, message) if (identical(inputId, "target")) asked <<- c(asked, message$value)
    session$setInputs(`rp-compact_pick` = list(value = "L-16-2-7", n = 1))
    expect_identical(asked, "L-16-2-7")
    # the report list's and the runs' searches
    expect_no_error(session$setInputs(outputs_q = "T-14-3 adverse", status_q = "adverse"))
  })
  expect_identical(.report_dt_search("T-14-3  \uff21dverse"), "t143 adverse")
  expect_identical(.report_dt_search(""), "")
})

test_that("the folded chooser sends a choice of the person only; the server sets it silently (#1469)", {
  rows <- shiny::reactiveVal(data.frame(output_id = c("A", "B"), title = c("a", "b")))
  now <- shiny::reactiveVal("A")
  again <- shiny::reactiveVal(0L)
  picked <- character()
  sent <- list()
  host <- function(input, output, session) {
    report_picker_server("rp", rows = rows, now = now, pick = function(v) picked <<- c(picked, v),
                         fixed = list(), again = again)
  }
  shiny::testServer(
    host,
    {
      session$sendCustomMessage <- function(type, message) {
        if (identical(type, "rp-compact-set")) sent[[length(sent) + 1L]] <<- message
      }
      choose <- function(v) { n <<- n + 1L; session$setInputs(`rp-compact_pick` = list(value = v, n = n)) }
      n <- 0L
      session$flushReact()
      # the server's value is shown with no choice sent back (the chooser's own
      # value, input$compact, is not a choice)
      session$setInputs(`rp-compact` = "A")
      expect_identical(picked, character())
      choose("B")
      expect_identical(picked, "B")
      # the app moves to B (set silently), then the person chooses A again: a choice
      now("B")
      session$flushReact()
      expect_identical(sent[[length(sent)]]$value, "B")
      choose("A")
      expect_identical(picked, c("B", "A"))
      # the value shown is the server's, set again and again: nothing is picked
      now("A"); session$flushReact(); now("B"); session$flushReact(); now("A"); session$flushReact()
      expect_identical(picked, c("B", "A"))
      expect_identical(sent[[length(sent)]]$value, "A")
      # a choice the server refused (the unsaved-changes question answered
      # Cancel): now() did not change, the chooser is given it again
      choose("B")
      session$flushReact()
      k <- length(sent)
      again(again() + 1L)
      session$flushReact()
      expect_length(sent, k + 1L)
      expect_identical(sent[[k + 1L]]$value, "A")
      # one choice after another before the first is open: the last one counts, also
      # when it is the report still open
      choose("B"); choose("A")
      expect_identical(picked, c("B", "A", "B", "B", "A"))
      picked <- picked[1:3]
      # the chosen report is gone, and the list has another number of reports
      rows(data.frame(output_id = c("B", "C"), title = c("b", "c")))
      now("B")
      session$flushReact()
      expect_identical(picked, c("B", "A", "B"))
      expect_identical(sent[[length(sent)]]$value, "B")
      expect_true(any(vapply(sent, function(m) !is.null(m$options), NA)))
    })
})

test_that("a section is the heading when there is one, else the ID's numbers", {
  expect_identical(.report_section(c("T-14-1-1", "T-14-2-1", "X"), c("table", "table", "listing"),
                                   c("14.1 Demographics", NA, NA)),
                   c("14.1 Demographics", "14.2", "listing"))
  # headings by the number they start with (14.2 before 14.10), then the others
  expect_identical(.section_order(c("14.10 Labs", "Other", "14.2 Vitals", "14.1")),
                   c("14.1", "14.2 Vitals", "14.10 Labs", "Other"))
  # an older study's report list (no section): from the IDs
  p <- add_output(new_planner(), "T-14-1-1")
  p$outputs$section <- NULL
  p <- .renamed_outputs(p)
  expect_true("section" %in% names(p$outputs))
  expect_identical(.report_rows(p)$section, "14.1")
})

test_that("a change of marks alone is put in place; anything else draws the list again (#1203)", {
  d <- data.frame(output_id = c("T-1", "T-2"), section = "14.1", title = c("a", "b"),
                  state = c("not built", "not built"), preview_error = FALSE,
                  stringsAsFactors = FALSE)
  k <- names(.report_state_marks)[1:2]
  d$state <- k[1]
  expect_null(.report_marks_only(NULL, d))
  expect_identical(.report_marks_only(d, d), character())
  e <- d; e$state[2] <- k[2]
  expect_identical(.report_marks_only(d, e), "T-2")
  e2 <- d; e2$preview_error[1] <- TRUE
  expect_identical(.report_marks_only(d, e2), "T-1")
  # (another title, another report, a mark taken away: drawn again)
  e3 <- d; e3$title[1] <- "c"
  expect_null(.report_marks_only(d, e3))
  expect_null(.report_marks_only(d, d[2:1, ]))
  e4 <- d; e4$state[1] <- NA
  expect_null(.report_marks_only(d, e4))
  # (the rows' own attributes, a seq, do not count)
  e5 <- d; attr(e5, "seq") <- 3
  expect_identical(.report_marks_only(d, e5), character())
  m <- .report_mark_msg(stats::setNames(e2$state, e2$output_id)["T-1"], errors = "T-1")
  expect_match(m[["T-1"]]$title, .preview_error_words, fixed = TRUE)
})

test_that("the check's counts are put in the rows in place; a list drawn for another reason has those of now", {
  d <- data.frame(output_id = c("T-1", "T-2"), section = "14.1", title = c("a", "b"), state = "ok",
                  preview_error = FALSE, stringsAsFactors = FALSE)
  d$state <- names(.report_state_marks)[1L]
  of <- function(n) data.frame(output_id = c("T-1", ".study"), error = c(n, 0L), check = c(0L, 9L), hand = 0L)
  rows <- shiny::reactiveVal(d)
  now <- shiny::reactiveVal("T-1")
  counts <- shiny::reactiveVal(NULL)
  drawn <- 0L
  sent <- list()
  filter <- .report_filter
  testthat::local_mocked_bindings(.report_filter = function(...) {
    drawn <<- drawn + 1L
    filter(...)
  })
  shiny::testServer(function(input, output, session) {
    report_picker_server("rp", rows = rows, now = now, pick = function(v) NULL,
                         fixed = list(.all = "(all)", .study = "(the study)"), counts = counts, goto = "to")
  }, {
    session$sendCustomMessage <- function(type, message) {
      if (identical(type, "rp-review")) sent[[length(sent) + 1L]] <<- message
    }
    html <- function() output$`rp-list`$html
    session$setInputs(`rp-q` = "", `rp-state` = "all")
    # not checked: a dash in every report's row and the study's, no way to it
    expect_length(gregexpr("rp-review-n", html(), fixed = TRUE)[[1L]], 3L)
    expect_length(gregexpr("\u2013", html(), fixed = TRUE)[[1L]], 3L)
    expect_no_match(html(), "data-goto", fixed = TRUE)
    expect_identical(drawn, 1L)
    # checked, an edit changes a count: the rows stay
    for (n in c(3L, 5L)) {
      sent <<- list()
      counts(of(n))
      session$flushReact()
      expect_length(sent, 1L)
      expect_identical(sent[[1L]]$box, "rp-list")
      expect_match(sent[[1L]]$none, "Not checked, or changed", fixed = TRUE)
      expect_named(sent[[1L]]$n, c("T-1", ".study"))
      expect_match(sent[[1L]]$n[["T-1"]], "data-goto=\"to\"", fixed = TRUE)
      # (0 is said as 0)
      expect_length(gregexpr(">0<", sent[[1L]]$n[["T-1"]], fixed = TRUE)[[1L]], 2L)
      expect_match(sent[[1L]]$n[["T-1"]], sprintf("%d errors, 0 to check", n), fixed = TRUE)
    }
    # the same counts, another report chosen: nothing
    sent <<- list()
    counts(of(5L))
    now("T-2")
    session$flushReact()
    expect_length(sent, 0L)
    expect_identical(drawn, 1L)
    # drawn for another reason: the counts of now, a dash for the one not known
    d$title[2L] <- "c"
    rows(d)
    session$flushReact()
    expect_identical(drawn, 2L)
    expect_match(html(), "5 errors, 0 to check", fixed = TRUE)
    expect_match(html(), "0 errors, 9 to check", fixed = TRUE)
    expect_length(gregexpr("\u2013", html(), fixed = TRUE)[[1L]], 1L)
    # ... and in the same flush as new counts
    d$title[2L] <- "e"
    rows(d)
    counts(of(7L))
    session$flushReact()
    expect_match(html(), "7 errors, 0 to check", fixed = TRUE)
    # none known any more (another study)
    counts(NULL)
    session$flushReact()
    expect_length(sent[[length(sent)]]$n, 0L)
    expect_identical(drawn, 3L)
  })
})

test_that("the report list is drawn once from the opening to a check's end, and has the counts after an edit and a switch", {
  skip_on_cran()
  local_home()
  # (two tables without analyses: a finding of each)
  p <- add_output(new_planner(), "T1", type = "table", description = "one")
  new_study("RV", planner = add_output(p, "T2", type = "table", description = "two"))
  drawn <- 0L
  filter <- .report_filter
  testthat::local_mocked_bindings(.report_filter = function(...) {
    drawn <<- drawn + 1L
    filter(...)
  })
  last <- NULL
  suppressMessages(shiny::testServer(server_for("RV"), {
    session$sendCustomMessage <- function(type, message) {
      if (identical(type, "rp-review") && identical(message$box, "rp-list")) last <<- message
    }
    rv <- session$userData$rv
    # (the Check tab's own list is drawn by testServer() too: not counted)
    session$.__enclos_env__$private$outs[["review-pick-list"]]$obs$suspend()
    session$setInputs(nav = "study")
    session$elapse(100)
    drawn <<- 0L
    session$setInputs(nav = "make", `rp-q` = "", `rp-state` = "all")
    was <- drawn
    session$setInputs(`review-light` = 1)
    session$elapse(3000)
    expect_identical(drawn, was)
    right <- function(ids = c("T1", "T2")) {
      n <- shiny::isolate(session$userData$review_counts())
      expect_setequal(setdiff(names(last$n), ".study"), ids)
      n <- n[n$output_id %in% ids, ]
      expect_setequal(n$output_id, ids)
      for (i in seq_len(nrow(n))) {
        expect_match(last$n[[n$output_id[i]]],
                     sprintf("%d errors, %d to check, %d to set by hand", n$error[i], n$check[i], n$hand[i]), fixed = TRUE)
      }
    }
    right()
    session$setInputs(target = "T2")
    session$elapse(3000)
    right()
    p <- rv$p
    p$ard$analyses <- .normalize_ard_sheet(data.frame(
      output_id = "T1", analysis_id = "AGE", method = "continuous", dataset = "ADSL", variables = "AGE"),
      "analyses")
    old <- last
    rv$p <- p
    session$elapse(5000)
    expect_false(identical(last, old))
    right("T2")
  }))
})

test_that("a template report whose template has no argument of role population has a dash for its set; one with it, its set (canon 12-21)", {
  home <- local_home()
  local_test_series()
  s <- suppressMessages(sample_study_copy(home))
  p <- s$planner
  base <- .report_rows(p)
  # (the test series' template has no such argument: no set, no error)
  o <- tflspec::tfl_output("T-NOSET", "table", template = list(name = "tflplanner_test/params", by = "TRT01A"))
  p2 <- .spec_add_template(p, o)
  rows <- .report_rows(p2)
  expect_identical(rows$population[rows$output_id == "T-NOSET"], "\u2014")
  expect_true(.report_tpl_no_set(p2, "T-NOSET"))
  # (the other reports as before: a report of no template keeps its logic)
  expect_identical(rows$population[match(base$output_id, rows$output_id)], base$population)
  expect_false(any(vapply(base$output_id, function(id) .report_tpl_no_set(p2, id), NA)))
  # (a template with it: the report's set)
  o2 <- tflspec::tfl_output("T-SET", "table",
                            template = list(name = "tflspec_v1/t_summary", population = "SAF", by = "TRT01A"))
  p3 <- .spec_add_template(p2, o2, population = "SAF")
  rows3 <- .report_rows(p3)
  expect_identical(rows3$population[rows3$output_id == "T-SET"], "SAF")
})

test_that("the list follows an edit a moment later, a report added at once; the save's own state does not wait", {
  skip_on_cran()
  home <- local_home()
  .make_big_study(12L, root = file.path(home, "ws"), home = home, study_id = "BIG-12")
  withr::local_options(tflplanner.list_late = 500)
  n <- 0L
  rows_of <- .report_rows
  testthat::local_mocked_bindings(.report_rows = function(...) {
    n <<- n + 1L
    rows_of(...)
  },
  # (testServer() draws the tables of the tabs not open too, which the page
  # does not: once the programs' states are known, sooner or later, they
  # would ask for the rows, for their search)
  .report_search_keys = function(rows, ids) rep("", length(ids)))
  shiny::testServer(server_for("BIG-12"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", side = TRUE, target = "T-14-1-1")
    html <- function() output$`rp-list`$html
    expect_match(html(), "T-14-1-1", fixed = TRUE)
    # an edit: the study is marked as changed, the list is as it was
    p <- rv$p
    k <- p$sheets$tokens$output_id %in% "T-14-1-1" & p$sheets$tokens$name %in% "OUTPUT_TITLE"
    expect_true(any(k))
    p$sheets$tokens$value[k] <- "Later words"
    session$elapse(600)
    n <<- 0L
    rv$p <- p
    session$flushReact()
    # (no report's row worked out in the edit's own turn)
    expect_identical(n, 0L)
    expect_false(grepl("Later words", html(), fixed = TRUE))
    expect_true(shiny::isolate(session$userData$dirty()))
    session$elapse(600)
    expect_match(html(), "Later words", fixed = TRUE)
    # a report taken out: at once
    rv$p <- remove_output(rv$p, "T-14-1-2")
    session$flushReact()
    expect_false(grepl("T-14-1-2", html(), fixed = TRUE))
  })
})
