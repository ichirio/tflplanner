# The Review tab (#288 phase 2): one review the app shares, its counts
# where the user is, the filters, a click going to the item, the data read
# on demand, the deep check moved here from the Runs tab.

# (slow: its tests write study folders or start the app -- run on CI
# and locally with NOT_CRAN=true, not in CRAN's check)
skip_on_cran()

.rv_ui_study <- function() {
  p <- add_output(new_planner(), "T1", type = "table", description = "one")
  p <- add_output(p, "T2", type = "table", description = "two")
  p <- add_output(p, "L1", type = "listing", description = "a listing", at = "end")
  p <- set_ard_rows(p, "datasets", "",
    data.frame(dataset = "ADSL", path = "data/adam/adsl.rds"))
  p <- set_ard_rows(p, "populations", "",
    data.frame(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\""))
  p <- set_ard_rows(p, "analyses", "T1", data.frame(
    output_id = "T1", analysis_id = c("AGE", "SEX"), method = c("continuous", "categorical"),
    dataset = "ADSL", population_id = "SAF", by = "TRT01A",
    variables = c("AGE", "SEX | TRT01A")))
  p <- set_report_population(p, "T1", "SAF")
  p <- .pgs_set_token(p, "T1", "OUTPUT_TITLE", "Age")
  p <- .spec_set_item(p, "T1", "table_plan", list(cols = "TRT01A"))
  p
}

test_that("one check for the app: the tab, the counts in the picker and the report head", {
  local_home()
  new_study("RV", planner = .rv_ui_study())
  shiny::testServer(server_for("RV"), {
    session$elapse(2100)
    # not checked: said, never "0"
    session$setInputs(nav = "make", target = "T1")
    h <- output$report_head$html
    expect_match(h, "Not checked", fixed = TRUE)
    expect_no_match(h, "review_goto", fixed = TRUE)
    # the Review tab: the levels with their counts, the table, the study's
    # rows chosen in its picker
    # (opened, nothing is checked: said, till its button is pressed, 4-2-1-2-3)
    session$setInputs(nav = "review")
    expect_null(session$userData$check_now())
    expect_match(output$`review-empty`$html, "Not checked yet", fixed = TRUE)
    session$setInputs(`review-light` = 1)
    r <- session$userData$check_now()
    expect_s3_class(r, "tfl_review")
    # T2: no analyses; L1: no columns; ADSL: no file (D01);
    # T1: SEX grouped by TRT01A and analysing it (A06)
    expect_true(all(c("R06", "D01", "A06") %in% r$rule))
    # the report head: T1's counts, each a way to the tab
    h <- output$report_head$html
    expect_match(h, "review_goto", fixed = TRUE)
    expect_match(h, "to check", fixed = TRUE)
    tb <- output$`review-table`
    expect_match(tb, "SEX", fixed = TRUE)
    session$setInputs(`review-levels` = "error")
    expect_false(grepl("SEX grouped", output$`review-table`, fixed = TRUE))
    # the head's link: the tab, that report and that level
    session$setInputs(review_goto = list(id = "T1", level = "check"))
    session$setInputs(`review-levels` = c("error", "check", "hand"))
    expect_match(output$`review-table`, "SEX", fixed = TRUE)
    # its picker: T1 only (L1's no columns not among them)
    expect_false(grepl("L1", output$`review-table`, fixed = TRUE))
  })
})

test_that("the Check tab keeps the last check with its time; an edit since is said, and checked when asked (4-2-1-2-3)", {
  local_home()
  new_study("RV", planner = .rv_ui_study())
  shiny::testServer(server_for("RV"), {
    rv <- session$userData$rv
    check_now <- session$userData$check_now
    session$setInputs(nav = "make", target = "T1")
    session$elapse(2100)
    session$setInputs(nav = "review")
    expect_match(output$`review-empty`$html, "Not checked yet", fixed = TRUE)
    session$setInputs(`review-light` = 1)
    a <- check_now()
    expect_true(all(c("A06", "D01") %in% a$rule))
    expect_match(output$`review-facts`$html, "Last check: [0-9]{4}-")
    expect_no_match(output$`review-facts`$html, "changed since")
    n <- session$userData$review_counts()
    expect_setequal(n$output_id, c("T1", "T2", "L1", ".study"))
    # mended: the last check stays, and says so; T1's count is not known now
    an <- rv$p$ard$analyses
    an$variables[an$analysis_id == "SEX"] <- "SEX"
    rv$p <- set_ard_rows(rv$p, "analyses", "", an)
    session$flushReact()
    session$elapse(2100)
    expect_identical(session$userData$review_counts(), n[n$output_id != "T1", ], ignore_attr = "row.names")
    session$setInputs(nav = "make")
    expect_match(output$report_head$html, "Not checked", fixed = TRUE)
    session$setInputs(nav = "review")
    expect_identical(check_now(), a)
    expect_match(output$`review-facts`$html, "changed since", fixed = TRUE)
    # (a count clicked: that report's items of the last check, of every level)
    session$setInputs(`review-levels` = "error", review_goto = list(id = "L1"))
    session$setInputs(`review-levels` = c("error", "check", "hand"))
    expect_identical(check_now(), a)
    expect_match(output$`review-table`, "L1", fixed = TRUE)
    expect_no_match(output$`review-table`, "SEX", fixed = TRUE)
    session$setInputs(`review-light` = 2)
    expect_false("A06" %in% check_now()$rule)
    expect_no_match(output$`review-facts`$html, "changed since")
  })
})

test_that("a click on an item goes to it: the report, the page, the tabs, the grid's row", {
  local_home()
  new_study("RV", planner = .rv_ui_study())
  shiny::testServer(server_for("RV"), {
    jump <- session$userData$review_jump
    sent <- list()
    session$sendCustomMessage <- function(type, message) {
      sent[[length(sent) + 1L]] <<- list(type = type, message = message)
    }
    # a table's cell
    row <- data.frame(output_id = "T1", sheet = "tables", row = "", field = "cols",
                      area = "table", stringsAsFactors = FALSE)
    tg <- .review_target(row, session$userData$rv$p)
    expect_identical(tg$go, "tables")
    # (its cards are there: no grid to flash)
    expect_null(tg$grid)
    # every sheet's finding goes to the step where its card or field stands
    for (sh in c(setdiff(table_sheets(), "codelists"), report_sheets())) {
      row$sheet <- sh
      tg <- .review_target(row, session$userData$rv$p)
      expect_identical(tg$go, if (sh %in% report_sheets()) "report_spec" else "tables", info = sh)
      expect_identical(list(tg$nav, tg$grid), list(list(), NULL), info = sh)
    }
    row$sheet <- "cells"
    # an analysis: its outline row picked
    tg <- .review_target(data.frame(output_id = "T1", sheet = "analyses", row = "SEX",
                                    field = "by", area = "ard", stringsAsFactors = FALSE),
                         session$userData$rv$p)
    expect_identical(tg$go, "ard")
    expect_identical(tg$inputs, list(ard_ol_pick = "SEX"))
    # a code list value: the card at the top of the data step, the column's grid
    # (the report's set has made its analysis data)
    p <- session$userData$rv$p
    tg <- .review_target(data.frame(output_id = "T1", sheet = "codelists", row = "SEX / U",
                                    field = "value", area = "codelists", stringsAsFactors = FALSE), p)
    expect_identical(tg$go, "adata")
    expect_identical(tg$inputs, list(rep_cl_pick = "SEX"))
    expect_identical(tg$grid, "rep_cl_hot")
    expect_identical(tg$key, "U")
    # a dataset with no file: the Data tab, the catalog's row
    tg <- .review_target(data.frame(output_id = NA_character_, sheet = "datasets", row = "ADSL",
                                    field = "path", area = "data", stringsAsFactors = FALSE), p)
    expect_identical(tg$nav, list(nav = "study_data", data_nav = "datasets"))
    expect_identical(tg$grid, "hot_ard_datasets")
    expect_identical(tg$keycols, "dataset")
    # a figure's piece: the content step
    tg <- .review_target(data.frame(output_id = "F1", sheet = "design", row = "data[2] derive",
                                    field = "expr", area = "figure", stringsAsFactors = FALSE), p)
    expect_identical(tg$go, "content")
    # the jump itself: the report chosen, and the focus sent once drawn
    jump(row)
    session$flushReact()
    # a click on the tab's item goes there (every click)
    session$setInputs(nav = "review", `review-light` = 1)
    session$setInputs(`review-table_cell_clicked` = list(row = 1L, col = 3L, value = "x"))
    session$setInputs(`review-table_cell_clicked` = list(row = 1L, col = 3L, value = "x"))
    expect_identical(session$userData$rv$p$outputs$output_id[1], "T1")
  })
})

test_that("the deep check is the Review tab's (the Runs tab has no check card)", {
  ui <- htmltools::renderTags(app_ui("en"))$html
  expect_false(grepl("check_result", ui, fixed = TRUE))
  expect_match(ui, "review-deep", fixed = TRUE)
  local_home()
  new_study("RV", planner = .rv_ui_study())
  shiny::testServer(server_for("RV"), {
    session$setInputs(`review-deep` = 1)
    expect_s3_class(session$userData$check_now(), "tfl_review")
  })
})

test_that("rules switched off in the company standards are left out, and said", {
  local_home()
  std <- company_standards()
  std$settings$value[std$settings$key == "review_off"] <- "A06 | D01"
  local_mocked_bindings(company_standards = function(...) std)
  r <- review_problems(.rv_ui_study(), lang = "en")
  expect_false(any(r$rule %in% c("A06", "D01")))
  expect_identical(attr(r, "off"), c("A06", "D01"))
})

# a study whose check has something to say of each report's form
.count_of <- function(session, id) {
  n <- shiny::isolate(session$userData$review_counts())
  n <- n[n$output_id %in% id, ]
  if (nrow(n)) sum(n$error, n$check, n$hand) else NA
}

test_that("nothing is checked, and no process started, by an opening, a switch, an edit or a save (4-2-1-2-1)", {
  local_home()
  withr::local_options(tflplanner.review_background = TRUE)
  s <- suppressMessages(sample_study_copy())
  n <- list(sent = 0L, made = 0L, started = 0L)
  real <- study_review
  start <- .review_bg_start
  send <- .review_bg_send
  local_mocked_bindings(
    study_review = function(...) {
      n$made <<- n$made + 1L
      real(...)
    },
    .review_bg_start = function(w) {
      n$started <<- n$started + 1L
      start(w)
    },
    .review_bg_send = function(...) {
      n$sent <<- n$sent + 1L
      send(...)
    })
  ids <- s$planner$outputs$output_id
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    for (nav in c("study", "outputs", "make")) {
      session$setInputs(nav = nav)
      session$elapse(2100)
    }
    for (id in ids[1:3]) {
      session$setInputs(target = id, step = "content")
      session$elapse(2100)
    }
    p <- rv$p
    p <- .set_report_label(p, p$outputs$output_id[1L], "Another title")
    rv$p <- p
    session$elapse(2100)
    session$setInputs(save = 1)
    session$elapse(2100)
    session$setInputs(nav = "review")
    session$elapse(2100)
    expect_identical(n, list(sent = 0L, made = 0L, started = 0L))
    expect_null(session$userData$review_counts())
    session$setInputs(`review-light` = 1)
    expect_identical(c(n$sent, n$started), c(1L, 1L))
  })
})

test_that("a count is of the report as it was checked: an edit of it, or of what it reads, makes it not known", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  ids <- s$planner$outputs$output_id
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    known <- function() setdiff(shiny::isolate(session$userData$review_counts())$output_id, ".study")
    session$setInputs(nav = "make", target = ids[1L])
    session$setInputs(`review-light` = 1)
    expect_setequal(known(), ids)
    was <- rv$p
    after <- function(edit) {
      rv$p <- edit(was)
      session$flushReact()
      k <- known()
      rv$p <- was
      session$flushReact()
      expect_setequal(known(), ids)
      k
    }
    # its own: a card, its title, its analysis set
    tab <- ids[vapply(ids, function(id) identical(report_info(was, id)$type, "table") &&
                        !inherits(was$spec$outputs[[id]]$content, "tfl_r"), NA)][1L]
    expect_setequal(after(function(p) .spec_set_item(p, tab, "plan_digits", list(AGE = 1L), below_args = "rounding")),
                    setdiff(ids, tab))
    expect_setequal(after(function(p) {
      .set_report_label(p, tab, "Another title")
    }), setdiff(ids, tab))
    expect_false(tab %in% after(function(p) set_report_population(
      p, tab, setdiff(p$ard$populations$population_id, report_population(p, tab))[1L])))
    # what they all read: a code list, the setup, an analysis set
    all <- list(
      codelist = function(p) {
        p$spec$study$codelists[[1L]] <- p$spec$study$codelists[[1L]][-1L]
        p
      },
      setup = function(p) {
        set_study_setup_text(p, "x <- 1")
      },
      populations = function(p) {
        d <- ard_rows(p, "populations", "")
        d$where[1L] <- "AGE > 0"
        set_ard_rows(p, "populations", "", d)
      })
    for (e in names(all)) expect_identical(after(all[[e]]), character(), info = e)
    # the copy of the series
    f <- list.files(.series_copy_root(s$path), "[.]yml$", recursive = TRUE, full.names = TRUE)[1L]
    cat("# a note\n", file = f, append = TRUE)
    rv$p <- NULL
    rv$p <- was
    session$flushReact()
    expect_identical(known(), character())
    # a check with the data is of those files too
    session$setInputs(`review-light` = 2)
    data <- file.path(s$path, s$planner$ard$datasets$path[1L])
    old <- file.mtime(data)
    Sys.setFileTime(data, old + 60)
    session$setInputs(nav = "outputs")
    expect_setequal(known(), ids)
    Sys.setFileTime(data, old)
    session$setInputs(`review-data` = 1)
    expect_setequal(known(), ids)
    Sys.setFileTime(data, old + 60)
    session$setInputs(nav = "make")
    expect_identical(known(), character())
  })
})

test_that("a report's own form says what the review's rules say of it, with no check asked for", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  review_facts(s)
  p <- s$planner
  a <- ard_rows(p, "analyses", "")
  # (a template report's rows are its template's: nobody types into them)
  a$variables[!is.na(a$variables) & !a$output_id %in% .tpl_report_ids(p)] <- "NOVAR"
  p <- set_ard_rows(p, "analyses", "", a)
  s$planner <- p
  all <- study_review(s, data = "cached", ard = FALSE, lang = "en")
  of <- function(r, id) {
    r <- r[r$output_id %in% id & r$area %in% "ard", c("output_id", "sheet", "row", "field", "level", "message")]
    r <- as.data.frame(r[do.call(order, unname(as.list(r))), ])
    rownames(r) <- NULL
    r
  }
  kept <- new.env()
  for (id in p$outputs$output_id) {
    expect_equal(of(.review_of_report(s, id, "en", kept), id), of(all, id), ignore_attr = TRUE, info = id)
  }
  id <- all$output_id[all$level %in% "error" & grepl("NOVAR", all$message, fixed = TRUE)][1L]
  expect_match(.review_ard_errors(.review_of_report(s, id, "en", kept), id), "NOVAR", fixed = TRUE, all = FALSE)
  # (kept while it is made from the same)
  local_mocked_bindings(.rules_ard_list = function(...) stop("made again"))
  expect_no_error(.review_of_report(s, id, "en", kept))
})

test_that("rows that come while a check goes on are put after those there; none above them moves", {
  row <- function(id, msg, level = "error") .rv_row("S01", output_id = id, args = msg, level = level, template = "%s")
  of <- function(...) .review_language(.review_bind(list(...)), "en")
  r <- shiny::reactiveVal(of(row("T2", "b"), row("T3", "z", "check")))
  rows <- shiny::reactiveVal(data.frame(output_id = c("T1", "T2", "T3"), section = "14", title = "", state = NA,
                                        preview_error = FALSE))
  went <- NULL
  put <- list()
  local_mocked_bindings(addRow = function(proxy, data, ...) put[[length(put) + 1L]] <<- data, .package = "DT")
  shiny::testServer(review_server, args = list(
    review = r, rows = rows, jump = function(x) went <<- x$output_id,
    run_light = identity, run_data = identity, run_deep = identity), {
      session$setInputs(levels = c("error", "check", "hand"), area = "all", q = "")
      first <- output$table
      r(of(row("T1", "a"), row("T2", "b"), row("T3", "z", "check")))
      session$flushReact()
      expect_identical(output$table, first)
      expect_length(put, 1L)
      expect_identical(put[[1L]][[2L]], "T1")
      session$setInputs(table_cell_clicked = list(row = 3L))
      expect_identical(went, "T1")
      # (a filter chosen: errors first again)
      session$setInputs(q = "a")
      session$setInputs(q = "")
      session$setInputs(table_cell_clicked = list(row = 1L, n = 2))
      expect_identical(went, "T1")
      # (a new check, with a row less)
      r(of(row("T1", "a")))
      session$flushReact()
      expect_length(put, 1L)
      expect_no_match(output$table, "T3", fixed = TRUE)
    })
})
