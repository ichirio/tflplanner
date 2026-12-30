# One edit of an argument (#1529): the card typed in is not drawn again, not
# for the first value of an argument either; its badge alone is sent

edit_study <- function(home) {
  s <- suppressMessages(sample_study_copy(home))
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(
    "T-EDIT", "table", label = "Demographics",
    template = list(name = "tflspec_v1/t_dm_baseline", args = list(
      population = "SAF", by = "TRT01A", continuous = "AGE", categorical = "SEX"))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "Demographics", population = "SAF")
  suppressWarnings(suppressMessages(save_study(s, home = home)))
}

test_that("an argument given for the first time draws no card again: its badge is sent", {
  skip_on_cran()
  home <- local_home()
  s <- edit_study(home)
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    marks <- list()
    if (bindingIsLocked("sendCustomMessage", session)) unlockBinding("sendCustomMessage", session)
    session$sendCustomMessage <- function(type, message) {
      if (identical(type, "rp-tpl-marks")) {
        # (the report it is for: the page drops a late one)
        expect_identical(message$id, "T-EDIT")
        marks <<- c(marks, message$marks)
      }
    }
    session$setInputs(target = "T-EDIT", nav = "make", step = "content", content_nav = "content")
    keep <- "<!--rp-keep-->"
    h <- output$tpl_card$html
    # (folded under "More settings", with the template's default)
    expect_match(h, "tpl_tflspec_v1_t_dm_baseline__total_label", fixed = TRUE)
    expect_false(grepl("'total_label'", h, fixed = TRUE))
    ver <- rv$bver
    session$setInputs(tpl_tflspec_v1_t_dm_baseline__total_label = "All subjects")
    expect_identical(as.character(output$tpl_card$html), keep)
    expect_identical(.tpl_of(rv$p, "T-EDIT")$args$total_label, "All subjects")
    expect_identical(rv$bver, ver + 1L)
    expect_identical(vapply(marks, `[[`, "", "key"), "rpm_tflspec_v1_t_dm_baseline__total_label")
    expect_match(marks[[1L]]$html, "tpl_revert", fixed = TRUE)
    # another value: nothing at all is sent for the card
    marks <- list()
    session$setInputs(tpl_tflspec_v1_t_dm_baseline__total_label = "Everyone")
    expect_identical(as.character(output$tpl_card$html), keep)
    expect_length(marks, 0L)
    # a save, or any change of the study that leaves the card as it is
    rv$ver <- rv$ver + 1L
    session$flushReact()
    expect_identical(as.character(output$tpl_card$html), keep)
    # a value set by another step: the card is drawn
    p <- rv$p
    p$spec$outputs[["T-EDIT"]]$template$args$total_label <- "From a draft"
    rv$p <- p
    rv$ver <- rv$ver + 1L
    session$flushReact()
    expect_match(output$tpl_card$html, "From a draft", fixed = TRUE)
    # Revert: drawn
    session$setInputs(tpl_revert = "total_label")
    expect_false(identical(as.character(output$tpl_card$html), keep))
    expect_null(.tpl_of(rv$p, "T-EDIT")$args$total_label)
    # a field emptied that had a value: drawn, to show the default
    session$setInputs(tpl_tflspec_v1_t_dm_baseline__total_label = "Again")
    expect_identical(as.character(output$tpl_card$html), keep)
    session$setInputs(tpl_tflspec_v1_t_dm_baseline__total_label = "")
    expect_false(identical(as.character(output$tpl_card$html), keep))
  }))
})

test_that("two fields typed one after the other, and a text kept otherwise than typed", {
  skip_on_cran()
  home <- local_home()
  s <- edit_study(home)
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    args <- function() .tpl_of(rv$p, "T-EDIT")$args
    put <- list()
    if (bindingIsLocked("sendCustomMessage", session)) unlockBinding("sendCustomMessage", session)
    session$sendCustomMessage <- function(type, message) {
      if (identical(type, "tfl-text-unless-typed")) put[[message$id]] <<- message[c("was", "value")]
    }
    session$setInputs(target = "T-EDIT", nav = "make", step = "content", content_nav = "content")
    keep <- "<!--rp-keep-->"
    invisible(output$tpl_card$html)
    # the second before the first one's card is back, in one flush and in two
    session$setInputs(tpl_tflspec_v1_t_dm_baseline__total_label = "A",
                      tpl_tflspec_v1_t_dm_baseline__missing_label = "B")
    expect_identical(as.character(output$tpl_card$html), keep)
    expect_identical(c(args()$total_label, args()$missing_label), c("A", "B"))
    session$setInputs(tpl_tflspec_v1_t_dm_baseline__missing_label = "D")
    session$setInputs(tpl_tflspec_v1_t_dm_baseline__total_label = "C")
    expect_identical(as.character(output$tpl_card$html), keep)
    expect_identical(c(args()$total_label, args()$missing_label), c("C", "D"))
    expect_length(put, 0L)
    # blanks at the edges: the field gets what the SPEC holds, no card drawn
    session$setInputs(tpl_tflspec_v1_t_dm_baseline__total_label = "  E  ")
    expect_identical(as.character(output$tpl_card$html), keep)
    expect_identical(args()$total_label, "E")
    # (only while the field still holds what was sent: a text typed since stays)
    expect_identical(put[[grep("total_label$", names(put))]], list(was = "  E  ", value = "E"))
    # ... which the field says back: no edit
    ver <- rv$bver
    session$setInputs(tpl_tflspec_v1_t_dm_baseline__total_label = "E")
    expect_identical(rv$bver, ver)
  }))
})

test_that("a card's mark is no part of its form, what is around it is", {
  card <- function(a, state = "x", miss = FALSE, other = "o") bslib::card(bslib::card_body(
    shiny::div(class = paste("rp-tpl-arg-row", if (miss) "rp-tpl-missing"),
               shiny::span(.tpl_mark("k", shiny::span(a))), shiny::span(state), shiny::span(other))))
  expect_true(.tpl_card_same(card("1"), card("2", miss = TRUE)))
  expect_false(.tpl_card_same(card("1"), card("1", state = "y")))
  html <- function(...) .tpl_card_but(as.character(shiny::tagList(card(...))))
  expect_identical(html("1"), html("2", miss = TRUE))
  expect_false(identical(html("1"), html("1", other = "p")))
})

test_that("the column header is drawn when what it reads changes or its card is drawn, else not", {
  skip_on_cran()
  home <- local_home()
  s <- edit_study(home)
  draws <- 0L
  server <- function(input, output, session) {
    # (each drawing of the header's output counted)
    orig <- session$defineOutput
    if (bindingIsLocked("defineOutput", session)) unlockBinding("defineOutput", session)
    session$defineOutput <- function(name, func, label) {
      if (is.function(func) && grepl("__col_header__hdr$", name)) {
        f <- func
        # (a drawing given up, shiny::req(cancelOutput = TRUE), is none)
        func <- function(...) {
          value <- f(...)
          draws <<- draws + 1L
          value
        }
      }
      orig(name, func, label)
    }
    app_server(input, output, session, s)
  }
  suppressMessages(shiny::testServer(server, {
    rv <- session$userData$rv
    # (the draws of one step, its flush done)
    drawn <- function(expr) {
      n <- draws
      force(expr)
      session$flushReact()
      invisible(output$tpl_card$html)
      draws - n
    }
    by <- function(v) {
      p <- rv$p
      p$spec$outputs[["T-EDIT"]]$template$args$by <- v
      rv$p <- p
      rv$ver <- rv$ver + 1L
    }
    session$setInputs(target = "T-EDIT", nav = "make", step = "content", content_nav = "content")
    invisible(output$tpl_card$html)
    session$elapse(1000)
    expect_gt(draws, 0L)
    # another report and back: drawn once (before an edit: the study saved,
    # so the switch is taken without a question)
    session$setInputs(target = "T-14-1-1")
    session$elapse(1000)
    invisible(output$tpl_card$html)
    expect_identical(session$userData$current(), "T-14-1-1")
    expect_identical(drawn(session$setInputs(target = "T-EDIT")), 1L)
    expect_identical(session$userData$current(), "T-EDIT")
    expect_identical(drawn(session$setInputs(tpl_tflspec_v1_t_dm_baseline__empty_text = "None")), 0L)
    expect_identical(drawn(session$setInputs(tpl_tflspec_v1_t_dm_baseline__by = c("TRT01A", "SEX"))), 1L)
    # set by another step: an undo, a draft adopted, a change of the study
    expect_identical(drawn(by("TRT01A")), 1L)
    expect_identical(drawn(session$setInputs(tpl_revert = "empty_text")), 1L)
  }))
})

test_that("another template's report opened draws the header of the one left no more", {
  skip_on_cran()
  home <- local_home()
  s <- edit_study(home)
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(
    "T-AE", "table", label = "Adverse events",
    template = list(name = "tflspec_v1/t_ae_soc_pt", args = list(population = "SAF", by = "TRT01A"))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "Adverse events", population = "SAF")
  s <- suppressWarnings(suppressMessages(save_study(s, home = home)))
  draws <- list()
  server <- function(input, output, session) {
    orig <- session$defineOutput
    if (bindingIsLocked("defineOutput", session)) unlockBinding("defineOutput", session)
    session$defineOutput <- function(name, func, label) {
      if (is.function(func) && grepl("__col_header__hdr$", name)) {
        f <- func
        func <- function(...) {
          value <- f(...)
          draws[[name]] <<- c(draws[[name]], 1L)
          value
        }
      }
      orig(name, func, label)
    }
    app_server(input, output, session, s)
  }
  suppressMessages(shiny::testServer(server, {
    settle <- function() for (i in 1:4) session$elapse(500)
    session$setInputs(target = "T-EDIT", nav = "make", step = "content", content_nav = "content")
    settle()
    expect_length(draws, 1L)
    first <- names(draws)
    n <- length(draws[[first]])
    session$setInputs(target = "T-AE")
    settle()
    expect_identical(session$userData$current(), "T-AE")
    expect_length(draws, 2L)
    expect_length(draws[[first]], n)
    # and back: drawn once
    other <- setdiff(names(draws), first)
    m <- length(draws[[other]])
    session$setInputs(target = "T-EDIT")
    settle()
    expect_length(draws[[first]], n + 1L)
    expect_length(draws[[other]], m)
  }))
})
