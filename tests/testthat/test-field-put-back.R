# A value changed on a template report's card and changed back is an edit,
# however soon; what a card drawn before the last write of a field says as it
# is bound is not.  The page says which is which: <id>__card, the number of
# the card, sent with a value said as the card is bound (.tpl_late_say())

put_back_study <- function(home) {
  s <- suppressMessages(sample_study_copy(home))
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(
    "T-BACK", "table", label = "Shift",
    template = list(name = "tflspec_v1/t_shift",
                    args = list(population = "SAF", by = "TRT01A", empty_text = "first"))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "Shift", population = "SAF")
  suppressWarnings(suppressMessages(save_study(s, home = home)))
}
put_back_cards <- function(output) {
  list(output$tpl_card$html, output$tpl_card_data$html, output$tpl_card_ard$html)
}

test_that("a text, a pick and a tick changed and changed back at once are saved as at first", {
  skip_on_cran()
  home <- local_home()
  s <- put_back_study(home)
  id <- s$meta$study_id
  suppressWarnings(suppressMessages(shiny::testServer(
    function(input, output, session) app_server(input, output, session, s), {
      rv <- session$userData$rv
      args <- function() .tpl_of(rv$p, "T-BACK")$args
      session$setInputs(target = "T-BACK", nav = "make", step = "content", content_nav = "content")
      invisible(put_back_cards(output))
      # a text
      session$setInputs(tpl_tflspec_v1_t_shift__empty_text = "other")
      expect_identical(args()$empty_text, "other")
      session$setInputs(tpl_tflspec_v1_t_shift__empty_text = "first")
      expect_identical(args()$empty_text, "first")
      # a pick
      session$setInputs(tpl_tflspec_v1_t_shift__baseline = "ANRIND")
      expect_identical(args()$baseline, "ANRIND")
      session$setInputs(tpl_tflspec_v1_t_shift__baseline = "BNRIND")
      expect_identical(args()$baseline %||% "BNRIND", "BNRIND")
      # a tick
      session$setInputs(tpl_tflspec_v1_t_shift__post_total = TRUE)
      expect_true(args()$post_total)
      session$setInputs(tpl_tflspec_v1_t_shift__post_total = FALSE)
      expect_false(args()$post_total %||% FALSE)
      session$setInputs(save = 1L)
    })))
  again <- suppressWarnings(suppressMessages(open_study(id, home = home)))
  args <- .tpl_of(again$planner, "T-BACK")$args
  expect_identical(args$empty_text, "first")
  expect_identical(args$baseline %||% "BNRIND", "BNRIND")
  expect_false(args$post_total %||% FALSE)
})

test_that("what a card older than a field's last write says as it is bound is not an edit", {
  skip_on_cran()
  home <- local_home()
  s <- put_back_study(home)
  suppressWarnings(suppressMessages(shiny::testServer(
    function(input, output, session) app_server(input, output, session, s), {
      rv <- session$userData$rv
      args <- function() .tpl_of(rv$p, "T-BACK")$args
      number <- function(html) sub('.*value="([0-9]+)"$', "\\1",
        regmatches(html, regexpr('id="tpl_bound_content"[^>]*value="[0-9]+"', html)))
      # (a field's say as its card is bound: with the card's number)
      bound <- function(value, card) session$setInputs(
        tpl_tflspec_v1_t_shift__empty_text__card = card, tpl_tflspec_v1_t_shift__empty_text = value)
      # (a person's: without)
      typed <- function(value) do.call(session$setInputs, list(
        tpl_tflspec_v1_t_shift__empty_text__card = NULL, tpl_tflspec_v1_t_shift__empty_text = value))
      session$setInputs(target = "T-BACK", nav = "make", step = "content", content_nav = "content")
      old <- number(put_back_cards(output)[[1L]])
      expect_length(old, 1L)
      typed("second")
      typed("third")
      # the card drawn before those writes says its value: nothing is written,
      # the card is drawn again, with the report's
      bound("first", old)
      expect_identical(args()$empty_text, "third")
      h <- output$tpl_card$html
      expect_match(h, 'value="third"', fixed = TRUE)
      new <- number(h)
      expect_gt(as.integer(new), as.integer(old))
      # that card says what it shows: nothing more happens
      bound("third", new)
      expect_identical(args()$empty_text, "third")
      # and a person takes a value back right after: written
      typed("second")
      expect_identical(args()$empty_text, "second")
    })))
})

test_that("a press on a switch's \"(none)\" is written, whatever card the switch last spoke from", {
  skip_on_cran()
  home <- local_home()
  s <- put_back_study(home)
  suppressWarnings(suppressMessages(shiny::testServer(
    function(input, output, session) app_server(input, output, session, s), {
      rv <- session$userData$rv
      args <- function() .tpl_of(rv$p, "T-BACK")$args
      session$setInputs(target = "T-BACK", nav = "make", step = "content", content_nav = "content")
      n <- sub('.*id="tpl_bound_content"[^>]*value="([0-9]+)".*', "\\1", gsub("\n", " ", put_back_cards(output)[[1L]]))
      # put on and off before the card is on the page, which then says "off" as it is bound
      session$setInputs(tpl_tflspec_v1_t_shift__post_total = TRUE)
      session$setInputs(tpl_tflspec_v1_t_shift__post_total = FALSE)
      session$setInputs(tpl_tflspec_v1_t_shift__post_total__card = n)
      session$setInputs(tpl_tflspec_v1_t_shift__post_total__none = TRUE)
      expect_true(.is_unset(args()$post_total))
      # a switch moved by hand once and "(none)" again: its card, bound, says FALSE; that is no edit
      session$setInputs(tpl_tflspec_v1_t_shift__post_total__none = FALSE,
                        tpl_tflspec_v1_t_shift__post_total__card = "1000", tpl_tflspec_v1_t_shift__post_total = TRUE)
      session$setInputs(tpl_tflspec_v1_t_shift__post_total__card = NULL)
      session$setInputs(tpl_tflspec_v1_t_shift__post_total__none = TRUE)
      expect_true(.is_unset(args()$post_total))
      session$setInputs(tpl_tflspec_v1_t_shift__post_total__none = FALSE)
      session$setInputs(tpl_tflspec_v1_t_shift__post_total__card = "1001", tpl_tflspec_v1_t_shift__post_total = FALSE)
      expect_true(.is_unset(args()$post_total))
    })))
})

test_that("what the card of the report shown before says is not written into the next report", {
  skip_on_cran()
  home <- local_home()
  s <- put_back_study(home)
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(
    "T-NEXT", "table", label = "Shift 2",
    template = list(name = "tflspec_v1/t_shift",
                    args = list(population = "SAF", by = "TRT01A", empty_text = "next's own"))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "Shift 2", population = "SAF")
  s <- suppressWarnings(suppressMessages(save_study(s, home = home)))
  suppressWarnings(suppressMessages(shiny::testServer(
    function(input, output, session) app_server(input, output, session, s), {
      rv <- session$userData$rv
      text <- function(id) .tpl_of(rv$p, id)$args$empty_text
      number <- function(html) sub('.*value="([0-9]+)"$', "\\1",
        regmatches(html, regexpr('id="tpl_bound_content"[^>]*value="[0-9]+"', html)))
      session$setInputs(target = "T-BACK", nav = "make", step = "content", content_nav = "content")
      old <- number(put_back_cards(output)[[1L]])
      session$setInputs(target = "T-NEXT")
      # the card of T-BACK is on the page only now
      session$setInputs(tpl_tflspec_v1_t_shift__empty_text__card = old, tpl_tflspec_v1_t_shift__empty_text = "first")
      expect_identical(text("T-NEXT"), "next's own")
      expect_identical(text("T-BACK"), "first")
    })))
})

test_that(".tpl_late_say: a card drawn no later than the field's last write", {
  expect_true(.tpl_late_say("3", 3L))
  expect_true(.tpl_late_say("2", 3L))
  expect_false(.tpl_late_say("4", 3L))
  # (a person's say, or a field never written)
  expect_false(.tpl_late_say(NULL, 3L))
  expect_false(.tpl_late_say("1", NULL))
})
