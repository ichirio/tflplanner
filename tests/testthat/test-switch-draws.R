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

test_that("a report opened is resolved once for all that reads it; an edit resolves and draws it again", {
  skip_on_cran()
  home <- local_home()
  s <- switch_study(home)
  asked <- character()
  resolve <- tflspec::tfl_resolve_output
  local_mocked_bindings(tfl_resolve_output = function(output, study, ...) {
    if (!...length()) asked <<- c(asked, rlang::hash(list(output, study)))
    resolve(output, study, ...)
  }, .package = "tflspec")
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
    expect_match(output$tpl_card$html, 'value="None here"', fixed = TRUE)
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
  card <- NULL
  groups <- .tpl_card_groups
  local_mocked_bindings(.tpl_card_groups = function(...) if (is.null(card)) groups(...) else card())
  suppressWarnings(suppressMessages(shiny::testServer(function(input, output, session) {
    session$sendCustomMessage <- function(type, message) told <<- c(told, type)
    app_server(input, output, session, s)
  }, {
    session$setInputs(nav = "make", step = "content", content_nav = "content")
    of <- function(id, with) {
      told <<- character()
      card <<- with
      session$setInputs(target = id)
      intersect(told, c("rp-tpl-mode", "rp-report-ready"))
    }
    expect_identical(of("T-SW-1", function() stop("made up")), c("rp-tpl-mode", "rp-report-ready"))
    expect_error(output$tpl_card, "made up")
    # (one that waits for a value is not there yet: the cover stays till it is)
    expect_identical(of("T-SW-2", function() shiny::req(FALSE)), "rp-tpl-mode")
    card <<- NULL
    session$setInputs(tpl_switch_cancel = 1)
    expect_match(output$tpl_card$html, "tpl_bound_content", fixed = TRUE)
    expect_true("rp-report-ready" %in% told)
  })))
})

test_that("the busy mark may go once the preview is there; steps drawn behind do not hold it", {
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
    # hidden steps still to be drawn, nothing in sight: answered at once
    session$setInputs(rp_settle = 2)
    expect_identical(told, list(1, 2))
    session$setInputs(tpl_step_next = list(id = "T-SW-2", n = 1))
    session$setInputs(rp_settle = 3)
    expect_identical(told, list(1, 2, 3))
    # on a step without the preview its wait holds nothing
    session$setInputs(step = "data", target = "T-SW-1")
    session$setInputs(rp_settle = 4)
    expect_identical(told, list(1, 2, 3, 4))
  }))
})

test_that("a switch does the same work in a study with more reports", {
  skip_on_cran()
  s <- switch_study(local_home())
  # every function of the two packages counts its calls
  n <- new.env()
  count <- function(k) n[[k]] <- 1L + if (is.null(n[[k]])) 0L else n[[k]]
  counted <- function(pkg) {
    ns <- asNamespace(pkg)
    fns <- Filter(function(f) is.function(f) && identical(environment(f), ns), mget(ls(ns, all.names = TRUE), ns))
    for (k in names(fns)) body(fns[[k]]) <- bquote({.(count)(.(paste0(pkg, "::", k))); .(body(fns[[k]]))})
    fns
  }
  own <- counted("tflplanner")
  # known to go through every report or every analysis data (the test draws
  # what is hidden too): the page step's report information (about 40 ms with
  # 37 reports), the ARD sheet's grid and the ARD program's text
  own$.page_report_info_ui <- function(...) NULL
  own$.tpl_report_ids <- function(...) character()
  spec <- counted("tflspec")
  spec$.rp_ard_code <- function(...) character()
  do.call(local_mocked_bindings, c(own, .package = "tflplanner"))
  do.call(local_mocked_bindings, c(spec, .package = "tflspec"))
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    open <- function(id) {
      rm(list = ls(n, all.names = TRUE), envir = n)
      session$setInputs(target = id)
      for (i in 1:3) session$elapse(500)
      unlist(as.list(n, all.names = TRUE))
    }
    session$setInputs(nav = "make", step = "content", content_nav = "content")
    for (id in c("T-SW-1", "T-SW-2", "T-SW-1")) open(id)
    few <- open("T-SW-2")
    expect_gt(length(few), 100L)
    p <- rv$p
    for (i in 1:12) {
      id <- paste0("T-MORE-", i)
      o <- p$spec$outputs[["T-SW-1"]]
      o$id <- o$label <- id
      p <- .spec_add_output(p, o, label = id, population = "SAF")
    }
    rv$p <- p
    for (id in c("T-SW-1", "T-SW-2", "T-SW-1")) open(id)
    many <- open("T-SW-2")
    more <- many - ifelse(names(many) %in% names(few), few[names(many)], 0L)
    expect_identical(names(many)[more >= 12L], character())
  }))
})
