# From one report to another: what is made for the report opened is made
# once, and made again only when something it is made from is another

switch_study <- function(home) {
  s <- suppressMessages(sample_study_copy(home))
  for (id in c("T-SW-1", "T-SW-2")) {
    o <- tflspec::tfl_set_report_set(tflspec::tfl_output(
      id, "table", label = id,
      template = list(name = "tflspec_v1/t_shift", args = list(population = "SAF", by = "TRT01A"))), "SAF")
    s$planner <- .spec_add_output(s$planner, o, label = id, population = "SAF")
  }
  suppressWarnings(suppressMessages(save_study(s, home = home)))
}

# every function of the package counts its calls in `n`; `known`: made to do
# nothing.  Till the end of `env`, the test's own: asked for inside a
# testServer(), whose frame never ends, they stay for the files after this one
counted <- function(pkg, n, known = character(), env) {
  ns <- asNamespace(pkg)
  count <- function(k) n[[k]] <- 1L + if (is.null(n[[k]])) 0L else n[[k]]
  fns <- Filter(function(f) is.function(f) && identical(environment(f), ns), mget(ls(ns, all.names = TRUE), ns))
  for (k in names(fns)) {
    body(fns[[k]]) <- if (k %in% known) quote(character()) else
      bquote({.(count)(.(paste0(pkg, "::", k))); .(body(fns[[k]]))})
  }
  do.call(local_mocked_bindings, c(fns, .package = pkg, .env = env))
}

test_that("a report opened is resolved once for all that reads it; an edit resolves and draws it again", {
  skip_on_cran()
  home <- local_home()
  s <- switch_study(home)
  test <- environment()
  asked <- character()
  resolve <- tflspec::tfl_resolve_output
  local_mocked_bindings(tfl_resolve_output = function(output, study, ...) {
    if (!...length()) asked <<- c(asked, rlang::hash(list(output, study)))
    resolve(output, study, ...)
  }, .package = "tflspec")
  # (what is got ready behind an opened study comes by the clock: on a slow
  # machine in the middle of what is counted here)
  local_mocked_bindings(.behind_one = function(...) TRUE)
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    now <- function(id) sum(asked == rlang::hash(list(rv$p$spec$outputs[[id]], rv$p$spec$study)))
    .resolved_cache$kept <- NULL
    session$setInputs(target = "T-SW-1", nav = "make", step = "content", content_nav = "content")
    expect_match(output$tpl_card$html, "tpl_bound_content", fixed = TRUE)
    expect_identical(now("T-SW-1"), 1L)
    session$setInputs(target = "T-SW-2")
    expect_identical(now("T-SW-2"), 1L)
    session$setInputs(target = "T-SW-1")
    expect_identical(now("T-SW-1"), 1L)
    session$setInputs(tpl_tflspec_v1_t_shift__empty_text = "None here")
    expect_identical(now("T-SW-1"), 1L)
    # (the card typed in shows its value already: it stays on the page)
    expect_identical(as.character(output$tpl_card$html), "<!--rp-keep-->")
    # a switch does the same work in a study with more reports.  Known to go
    # through every report or every analysis data (the test draws what is
    # hidden too): the page step's report information (about 40 ms with 37
    # reports), the ARD sheet's grid and the ARD program's text
    n <- new.env()
    counted("tflplanner", n, c(".page_report_info_ui", ".tpl_report_ids"), env = test)
    counted("tflspec", n, ".rp_ard_code", env = test)
    # (nothing unsaved: a switch would be asked about first)
    saved <- function() {
      rv$saved <- rv$p
      for (i in 1:5) session$elapse(500)
    }
    switched <- function() {
      session$setInputs(target = "T-SW-1")
      session$elapse(500)
      rm(list = ls(n, all.names = TRUE), envir = n)
      session$setInputs(target = "T-SW-2")
      session$elapse(500)
      unlist(as.list(n, all.names = TRUE))
    }
    saved()
    few <- switched()
    expect_gt(length(few), 100L)
    p <- rv$p
    for (id in paste0("T-MORE-", 1:3)) {
      o <- p$spec$outputs[["T-SW-1"]]
      o$id <- o$label <- id
      p <- .spec_add_output(p, o, label = id, population = "SAF")
    }
    rv$p <- p
    saved()
    many <- switched()
    more <- many - ifelse(names(many) %in% names(few), few[names(many)], 0L)
    expect_identical(names(many)[more >= 3L], character())
  }))
})

test_that("a report kept resolved is made again for another report, study or copy of the series", {
  skip_on_cran()
  s <- switch_study(local_home())
  n <- 0L
  resolve <- tflspec::tfl_resolve_output
  local_mocked_bindings(tfl_resolve_output = function(...) {
    n <<- n + 1L
    resolve(...)
  }, .package = "tflspec")
  p <- s$planner
  .resolved_cache$kept <- NULL
  # (what the card, its rule, its data rows and the cards' scope ask)
  ask <- function() {
    was <- n
    .tpl_rule_missing(p, "T-SW-1")
    .tpl_filled(p, "T-SW-1")
    .dcard_tpl(p$spec$outputs[["T-SW-1"]], p$spec$study)
    .cards_scope_set(p$spec$outputs[["T-SW-1"]], p$spec$study)
    n - was
  }
  withr::defer(.cards_scope_set(NULL))
  expect_identical(ask(), 1L)
  expect_identical(ask(), 0L)
  p$spec$outputs[["T-SW-1"]]$template$args$by <- "TRT01P"
  expect_identical(ask(), 1L)
  p$spec$study$study$settings$note <- "another"
  expect_identical(ask(), 1L)
  f <- list.files(.series_copy_root(p$spec$study$dir), "^t_shift[.]yml$", recursive = TRUE, full.names = TRUE)
  expect_length(f, 1L)
  cat("\n# another\n", file = f, append = TRUE)
  expect_identical(ask(), 1L)
})

test_that("an argument edited in a step drawn after another step's card arrives, in each step", {
  skip_on_cran()
  s <- switch_study(local_home())
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    arg <- function(a) .tpl_of(rv$p, "T-SW-1")$args[[a]]
    edit <- function(a, v) do.call(session$setInputs, stats::setNames(list(v), paste0("tpl_tflspec_v1_t_shift__", a)))
    session$setInputs(target = "T-SW-1", nav = "make", step = "content", content_nav = "content")
    edit("empty_text", "None here")
    expect_identical(arg("empty_text"), "None here")
    session$setInputs(step = "ard")
    edit("missing_label", "Not done")
    expect_identical(arg("missing_label"), "Not done")
    session$setInputs(step = "data")
    edit("from", "ADLBX")
    expect_identical(arg("from"), "ADLBX")
    # back in the first, and the first two are as edited
    session$setInputs(step = "content")
    edit("total_label", "All")
    expect_identical(arg("total_label"), "All")
    expect_identical(arg("empty_text"), "None here")
    expect_identical(arg("missing_label"), "Not done")
  }))
})

test_that("the column header is read once for a report opened, again for its arguments, not for its title", {
  skip_on_cran()
  home <- local_home()
  s <- switch_study(home)
  read <- character()
  header <- .header_arg_read
  local_mocked_bindings(.header_arg_read = function(p, output_id, given) {
    read <<- c(read, output_id)
    header(p, output_id, given)
  })
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    settle <- function() for (i in 1:5) session$elapse(500)
    session$setInputs(target = "T-SW-1", nav = "make", step = "content", content_nav = "content")
    settle()
    read <<- character()
    session$setInputs(target = "T-SW-2")
    settle()
    expect_identical(read, "T-SW-2")
    p <- rv$p
    p$outputs$description[p$outputs$output_id == "T-SW-2"] <- "Another title"
    rv$p <- p
    settle()
    expect_identical(read, "T-SW-2")
    session$setInputs(tpl_tflspec_v1_t_shift__by = c("TRT01A", "SEX"))
    settle()
    expect_gt(length(read), 1L)
  }))
})

test_that("the column header is read only while its step is open: switched on another step, then opened", {
  skip_on_cran()
  s <- switch_study(local_home())
  withr::local_options(tflplanner.steps_late = TRUE)
  read <- character()
  header <- .header_arg_read
  local_mocked_bindings(.header_arg_read = function(p, output_id, given) {
    read <<- c(read, output_id)
    header(p, output_id, given)
  })
  step <- .tpl_arg_section("tflspec_v1/t_shift", "col_header")
  expect_identical(step, "content")
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    does <- function(...) {
      read <<- character()
      session$setInputs(...)
      for (i in 1:5) session$elapse(500)
      read
    }
    does(target = "T-SW-1", nav = "make", step = step, content_nav = "content")
    was <- rv$p$spec$outputs
    expect_identical(does(step = "data"), character())
    expect_identical(does(target = "T-SW-2"), character())
    expect_identical(does(tpl_tflspec_v1_t_shift__by = c("TRT01A", "SEX")), character())
    expect_identical(rv$p$spec$outputs[["T-SW-1"]], was[["T-SW-1"]])
    expect_identical(unique(does(step = step)), "T-SW-2")
    # (nothing new since: not read again)
    expect_identical(does(step = "data"), character())
    expect_identical(does(step = step), character())
  }))
})

test_that("a report whose card cannot be drawn takes the cover and the busy mark off too, with no preview", {
  skip_on_cran()
  s <- switch_study(local_home())
  told <- character()
  card <- function() stop("made up")
  groups <- .tpl_card_groups
  local_mocked_bindings(.tpl_card_groups = function(...) if (is.null(card)) groups(...) else card())
  suppressWarnings(suppressMessages(shiny::testServer(function(input, output, session) {
    session$sendCustomMessage <- function(type, message) told <<- c(told, type)
    app_server(input, output, session, s)
  }, {
    # (the first report, opened with the study)
    session$setInputs(nav = "make", step = "content", content_nav = "content")
    expect_identical(intersect(told, c("rp-tpl-mode", "rp-report-ready")), c("rp-tpl-mode", "rp-report-ready"))
    expect_error(output$tpl_card, "made up")
    of <- function(id, with) {
      told <<- character()
      card <<- with
      session$setInputs(target = id)
      intersect(told, c("rp-tpl-mode", "rp-report-ready"))
    }
    expect_identical(of("T-SW-2", function() stop("made up")), c("rp-tpl-mode", "rp-report-ready"))
    expect_error(output$tpl_card, "made up")
    # (one that waits for a value is not there yet: the cover stays till it is)
    expect_identical(of("T-SW-1", function() shiny::req(FALSE)), "rp-tpl-mode")
    card <<- NULL
    session$setInputs(tpl_switch_cancel = 1)
    expect_match(output$tpl_card$html, "tpl_bound_content", fixed = TRUE)
    expect_true("rp-report-ready" %in% told)
  })))
})

test_that("the busy mark may go once the preview is there; steps not opened do not hold it", {
  skip_on_cran()
  s <- switch_study(local_home())
  withr::local_options(tflplanner.steps_late = TRUE)
  told <- list()
  suppressMessages(shiny::testServer(function(input, output, session) {
    session$sendCustomMessage <- function(type, message) if (type == "rp-settled") told <<- c(told, message$n)
    app_server(input, output, session, s)
  }, {
    session$setInputs(target = "T-SW-1", nav = "make", step = "content", content_nav = "content")
    for (i in 1:5) session$elapse(500)
    session$setInputs(target = "T-SW-2")
    # (the preview's own wait is not over)
    session$setInputs(rp_settle = 1)
    expect_length(told, 0L)
    session$elapse(150)
    expect_identical(told, list(1))
    # (one R has yet to make: its place says so, and holds nothing)
    expect_match(output$builder_preview$html, "the button above makes this table's ARD", fixed = TRUE)
    # steps not opened, nothing in sight: answered at once
    session$setInputs(rp_settle = 2)
    expect_identical(told, list(1, 2))
    # on a step without the preview its wait holds nothing
    session$setInputs(step = "data", target = "T-SW-1")
    session$setInputs(rp_settle = 3)
    expect_identical(told, list(1, 2, 3))
  }))
})

test_that("reports chosen in the study's list draw no card; Make a report opened draws its open step once, of the last one", {
  skip_on_cran()
  s <- switch_study(local_home())
  withr::local_options(tflplanner.steps_late = TRUE)
  cards <- scopes <- character()
  filled <- .tpl_filled
  scope <- .cards_scope_set
  local_mocked_bindings(
    # (asked once by each card of a step)
    .tpl_filled = function(p, id, ...) {
      cards <<- c(cards, id)
      filled(p, id, ...)
    },
    .cards_scope_set = function(output = NULL, study = NULL) {
      scopes <<- c(scopes, output$id)
      scope(output, study)
    })
  modes <- list()
  suppressMessages(shiny::testServer(function(input, output, session) {
    session$sendCustomMessage <- function(type, message) if (type == "rp-tpl-mode") modes[[length(modes) + 1L]] <<- message
    app_server(input, output, session, s)
  }, {
    card <- function(o) paste(as.character(output[[o]]$html), collapse = "")
    # (another than the first of the list, which is open from the start)
    session$setInputs(nav = "outputs", step = "content", content_nav = "content", target = "T-SW-2")
    cards <<- scopes <<- character()
    modes <<- list()
    for (id in c("T-SW-1", "T-SW-2", "T-SW-1", "T-SW-2", "T-SW-1")) {
      session$setInputs(target = id)
      expect_match(card("tpl_card"), "Loading ...", fixed = TRUE)
      expect_match(card("tpl_card_head"), "Loading ...", fixed = TRUE)
    }
    expect_identical(cards, character())
    expect_identical(scopes, character())
    # (nor does the page wait for one)
    expect_length(modes, 5L)
    expect_false(any(vapply(modes, function(m) m$loading, NA)))
    # the tab: its step and the head whole, the page waiting; the others not yet
    session$setInputs(nav = "make")
    expect_identical(cards, "T-SW-1")
    expect_identical(scopes, "T-SW-1")
    expect_match(card("tpl_card"), "tpl_bound_content", fixed = TRUE)
    expect_false(grepl("Loading ...", card("tpl_card_head"), fixed = TRUE))
    expect_match(card("tpl_card_data"), "Loading ...", fixed = TRUE)
    expect_true(modes[[length(modes)]]$loading)
    # another step opened: its card, once; back and there again: none
    session$setInputs(step = "data")
    expect_match(card("tpl_card_data"), "tpl_bound_data", fixed = TRUE)
    session$setInputs(step = "content")
    session$setInputs(step = "data")
    expect_identical(cards, rep("T-SW-1", 2L))
    # a switch there: its card alone, however long the page then stands still
    cards <<- character()
    session$setInputs(target = "T-SW-2")
    for (i in 1:10) session$elapse(1000)
    expect_identical(cards, "T-SW-2")
    expect_match(card("tpl_card"), "Loading ...", fixed = TRUE)
    session$setInputs(target = "T-SW-1", step = "content")
    # away and back with nothing new: nothing drawn, nothing waited for
    cards <<- character()
    n <- length(modes)
    session$setInputs(nav = "outputs")
    session$setInputs(nav = "make")
    expect_identical(cards, character())
    expect_length(modes, n)
    # another report and the first one again, both from the list: drawn once more
    session$setInputs(nav = "outputs")
    session$setInputs(target = "T-SW-2")
    session$setInputs(target = "T-SW-1")
    expect_identical(cards, character())
    session$setInputs(nav = "make")
    expect_identical(cards, "T-SW-1")
    expect_match(card("tpl_card"), "tpl_bound_content", fixed = TRUE)
    # a button of the list that opens another step than the last one open: that
    # step's card, once, and not the last one's too
    session$setInputs(nav = "outputs")
    session$setInputs(target = "T-SW-2")
    cards <<- character()
    session$setInputs(report_move = "adata")
    session$setInputs(nav = "make")
    session$setInputs(step = "data")
    expect_identical(cards, "T-SW-2")
    expect_match(card("tpl_card_data"), "tpl_bound_data", fixed = TRUE)
    expect_match(card("tpl_card"), "Loading ...", fixed = TRUE)
  }))
})

test_that("a study opened makes no card and reads no header, with 8 reports or 37; Make a report makes them once", {
  skip_on_cran()
  # (the finished sample study: the tests' own has 19 reports)
  local_home()
  whole <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  # (the sample's first report names styles only, it has no template card)
  p <- remove_output(whole$planner, "14.1.1")
  ids <- p$outputs$output_id
  first <- ids[1L]
  expect_false(is.null(.tpl_of(p, first)))
  p <- .spec_add_output(p, tflspec::tfl_set_report_set(tflspec::tfl_output(
    "16.9.9", "table", label = "Last", template = list(name = "tflspec_v1/t_shift", args = list(by = "TRT01A"))), "SAF"),
    label = "Last", population = "SAF")
  expect_identical(nrow(p$outputs), 37L)
  withr::local_options(tflplanner.steps_late = TRUE)
  made <- list()
  note <- function(what, id) made[[length(made) + 1L]] <<- c(what, id)
  filled <- .tpl_filled
  scope <- .cards_scope_set
  header <- .header_arg_read
  local_mocked_bindings(
    # (asked once by each card of a step)
    .tpl_filled = function(p, id, ...) {
      note("card", id)
      filled(p, id, ...)
    },
    .cards_scope_set = function(output = NULL, study = NULL) {
      if (!is.null(output)) note("scope", output$id)
      scope(output, study)
    },
    .header_arg_read = function(p, output_id, ...) {
      note("header", output_id)
      header(p, output_id, ...)
    },
    # (no table: this session draws what is hidden too, the preview's place
    # among it, which the app leaves until it is in sight)
    .preview_by_content = function(...) TRUE, .table_dataset_lines = function(...) stop("no table"),
    .runs_state_bg_start = function(...) NULL, .runs_state_bg_running = function(...) FALSE)
  # (`step`: the one open, as another study may have left it)
  opened <- function(p, step = "content") {
    s <- whole
    s$planner <- p
    out <- list()
    sent <- character()
    suppressMessages(shiny::testServer(function(input, output, session) {
      session$sendCustomMessage <- function(type, message) sent <<- c(sent, type)
      app_server(input, output, session, s)
    }, {
      made <<- list()
      session$setInputs(nav = "study", step = step, content_nav = "content")
      session$setInputs(nav = "outputs")
      for (i in 1:10) {
        later::run_now(0.06)
        session$elapse(1000)
      }
      expect_identical(session$userData$current(), first)
      out$opening <<- made
      made <<- list()
      sent <<- character()
      session$setInputs(nav = "make")
      out$make <<- made
      # (the ring over the steps goes with this very draw, whichever step is
      # open: nothing else may come to take it away)
      out$ring <<- intersect(sent, c("rp-tpl-mode", "rp-report-ready"))
      card <- if (step == "content") "tpl_card" else paste0("tpl_card_", step)
      # (this report's template asks nothing of the page step: no card there)
      if (step != "page") expect_match(paste(output[[card]]$html, collapse = ""), paste0("tpl_bound_", step), fixed = TRUE)
      expect_false(grepl("Loading ...", paste(output$tpl_card_head$html, collapse = ""), fixed = TRUE))
      made <<- list()
      session$setInputs(nav = "outputs")
      session$setInputs(nav = "make")
      out$again <<- made
    }))
    out
  }
  p8 <- Reduce(remove_output, ids[-(1:8)], remove_output(p, "16.9.9"))
  few <- opened(p8)
  many <- opened(p)
  expect_identical(few$opening, list())
  of <- function(x, what) Filter(function(m) m[1L] == what, x)
  expect_identical(of(few$make, "card"), list(c("card", first)))
  expect_identical(of(few$make, "scope"), list(c("scope", first)))
  expect_identical(of(few$again, "card"), list())
  expect_identical(many, few)
  # (what is made for the content step alone waits for it)
  data <- opened(p8, "data")
  expect_identical(data$opening, list())
  for (step in c("data", "ard", "content", "page")) {
    got <- if (step == "data") data else if (step == "content") few else opened(p8, step)
    expect_identical(got$ring, c("rp-tpl-mode", "rp-report-ready"), label = step)
  }
  expect_identical(of(data$make, "card"), list(c("card", first)))
  expect_identical(of(data$make, "header"), list())
})

test_that("what this file made count or do nothing is itself again", {
  expect_false(identical(body(tflspec:::.rp_ard_code), quote(character())))
})
