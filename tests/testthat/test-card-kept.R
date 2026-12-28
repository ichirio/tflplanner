# An edit of a template report's argument draws again only the cards it
# changes beside the edited field's own value (#1203); a value put back once
# the card is on the page is an edit

kept_study <- function(home) {
  s <- suppressMessages(sample_study_copy(home))
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(
    "T-KEPT", "table", label = "AEs",
    template = list(name = "tflspec_v1/t_shift", args = list(population = "SAF", by = "TRT01A"))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "AEs", population = "SAF")
  suppressWarnings(suppressMessages(save_study(s, home = home)))
}
kept_n <- function(html, part) {
  m <- regmatches(html, regexpr(sprintf('id="tpl_bound_%s"[^>]*value="[0-9]+"', part), html))
  sub('.*value="([0-9]+)"$', "\\1", m)
}

test_that(".tpl_card_but() leaves out one field and keeps what is around it", {
  card <- function(a, b, state = 1) as.character(shiny::tagList(
    shiny::h6("Card"), .tpl_arg_marked(shiny::tags$input(value = a), "x", "text", state),
    .tpl_arg_marked(shiny::tags$input(value = b), "x.y", "text", 1)))
  expect_identical(.tpl_card_but(card("1", "2"), "x"), .tpl_card_but(card("3", "2"), "x"))
  expect_false(identical(.tpl_card_but(card("1", "2"), "x"), .tpl_card_but(card("1", "3"), "x")))
  expect_false(identical(.tpl_card_but(card("1", "2"), "x"), .tpl_card_but(card("3", "2", state = 2), "x")))
  expect_identical(.tpl_card_but(card("1", "2"), "z"), card("1", "2"))
  # a fold the user opened is the page's own, not a change of the card
  fold <- function(open) as.character(shiny::tags$details(class = "mt-1", open = if (open) NA, shiny::tags$summary("open it")))
  expect_identical(.tpl_card_but(fold(TRUE)), .tpl_card_but(fold(FALSE)))
  # a kind of field not on the list is not marked: its card is compared whole
  expect_false(grepl("rpa:", as.character(.tpl_arg_marked(shiny::span("a"), "x", "table", 1))))
})

test_that("an edit keeps the cards it does not change, and a value put back is written", {
  skip_on_cran()
  home <- local_home()
  s <- kept_study(home)
  withr::local_options(tflplanner.tpl_stale_window = 3600)
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    args <- function() .tpl_of(rv$p, "T-KEPT")$args
    session$setInputs(target = "T-KEPT", nav = "make", step = "content", content_nav = "content")
    cards <- function() list(content = output$tpl_card$html, data = output$tpl_card_data$html,
                             ard = output$tpl_card_ard$html)
    keep <- "<!--rp-keep-->"
    h <- cards()
    part <- .tpl_arg_section("tflspec_v1/t_shift", "empty_text")
    n <- kept_n(h[[part]], part)
    expect_length(n, 1L)
    # the first value given: its own card has a badge to press now, the others stay
    session$setInputs(tpl_tflspec_v1_t_shift__empty_text = "A1")
    h <- cards()
    expect_match(h[[part]], "tpl_revert", fixed = TRUE)
    expect_match(h[[part]], 'value="A1"', fixed = TRUE)
    expect_true(all(unlist(h[setdiff(names(h), part)]) == keep))
    # another value: the page shows it already, nothing is drawn
    session$setInputs(tpl_tflspec_v1_t_shift__empty_text = "A2")
    expect_true(all(unlist(cards()) == keep))
    expect_identical(args()$empty_text, "A2")
    # an old card's say-back, before the last one drawn is on the page: no edit
    session$setInputs(tpl_tflspec_v1_t_shift__empty_text = "A1")
    expect_identical(args()$empty_text, "A2")
    h <- cards()
    expect_match(h[[part]], 'value="A2"', fixed = TRUE)
    # the card drawn last is on the page: the same value typed is an edit
    do.call(session$setInputs, stats::setNames(
      list("A2", kept_n(h[[part]], part)),
      c("tpl_tflspec_v1_t_shift__empty_text", paste0("tpl_bound_", part))))
    session$setInputs(tpl_tflspec_v1_t_shift__empty_text = "A1")
    expect_identical(args()$empty_text, "A1")
    expect_true(all(unlist(cards()) == keep))
    # ... and at once back again, the card kept on the page
    session$setInputs(tpl_tflspec_v1_t_shift__empty_text = "A2")
    expect_identical(args()$empty_text, "A2")
    # the analysis set chosen away: the report keeps the one it has, so the
    # card is drawn to say it
    pop <- .tpl_arg_section("tflspec_v1/t_shift", "population")
    session$setInputs(tpl_tflspec_v1_t_shift__population = "")
    expect_identical(args()$population, "SAF")
    expect_false(identical(cards()[[pop]], keep))
    # Revert is no edit of a field: drawn
    session$setInputs(tpl_revert = "empty_text")
    expect_false(any(unlist(cards()) == keep))
    # the field emptied that shows its default: nothing is written, and the
    # next draw puts the default back
    session$setInputs(tpl_tflspec_v1_t_shift__empty_text = "")
    expect_null(args()$empty_text)
    rv$ver <- rv$ver + 1L
    session$flushReact()
    expect_false(identical(cards()[[part]], keep))
    # another change of the study, the cards the same: they stay (a save)
    rv$ver <- rv$ver + 1L
    session$flushReact()
    expect_true(all(unlist(cards()) == keep))
    # no report open, then this one again: the page has no card left to keep
    session$userData$current(NULL)
    session$flushReact()
    session$userData$current("T-KEPT")
    session$flushReact()
    expect_false(any(unlist(cards()) == keep))
  }))
})

test_that(".tpl_card_same() says the same only of cards with the same HTML", {
  pick <- function(ch, sel) shiny::tags$select(lapply(ch, function(x) {
    shiny::tags$option(value = x, selected = if (x %in% sel) NA, x)
  }))
  # (bslib's card, as the real one: it holds functions made at each call)
  card <- function(a = "1", ch = c("F", "M"), sel = "F", state = 1, open = FALSE) bslib::card(
    bslib::card_header(shiny::h6("Card")),
    bslib::card_body(.tpl_arg_marked(shiny::tags$input(value = a), "x", "text", state),
                     shiny::tags$details(open = if (open) NA, .tpl_arg_marked(pick(ch, sel), "y", "pick", 1))))
  expect_true(.tpl_card_same(card(), card()))
  expect_true(.tpl_card_same(card(), card(open = TRUE)))
  # the field edited: its own value only
  expect_true(.tpl_card_same(card("1"), card("2"), "x"))
  expect_false(.tpl_card_same(card("1"), card("2")))
  expect_false(.tpl_card_same(card("1"), card("2", state = 2), "x"))
  # another field: its value, and the choices it offers
  expect_false(.tpl_card_same(card(), card(sel = "M"), "x"))
  expect_false(.tpl_card_same(card(), card(ch = c("F", "M", "U")), "x"))
})

test_that("a field that follows another argument, and a value changed elsewhere, are drawn at once", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(
    "T-KEPT", "table", label = "AEs",
    template = list(name = "tflspec_v1/t_hierarchy", args = list(population = "SAF", by = "TRT01A"))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "AEs", population = "SAF")
  s <- suppressWarnings(suppressMessages(save_study(s, home = home)))
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    session$setInputs(target = "T-KEPT", nav = "make", step = "ard")
    keep <- "<!--rp-keep-->"
    h <- output$tpl_card_ard$html
    # (the control group of the risk difference: the values of `by`)
    offers <- function(h) {
      at <- regexpr("tpl_tflspec_v1_t_hierarchy__ref_group", h, fixed = TRUE)
      substr(h, at, at + 2500L)
    }
    expect_match(offers(h), "<option value=\"Drug X\"", fixed = TRUE)
    session$setInputs(tpl_tflspec_v1_t_hierarchy__by = "SEX")
    expect_identical(unlist(.tpl_of(rv$p, "T-KEPT")$args$by), "SEX")
    h <- output$tpl_card_ard$html
    expect_false(identical(h, keep))
    expect_no_match(offers(h), "<option value=\"Drug X\"", fixed = TRUE)
    # a value not typed in its field (a file read in, another screen)
    p <- rv$p
    p$spec$outputs[["T-KEPT"]]$template$args$conf_level <- 0.9
    rv$p <- p
    rv$ver <- rv$ver + 1L
    session$flushReact()
    expect_match(output$tpl_card_ard$html, 'value="0.9"', fixed = TRUE)
  }))
})

test_that("a report's ARD fingerprint is tflspec's, and made again only for the report edited", {
  skip_on_cran()
  s <- suppressMessages(sample_study_copy(local_home()))
  p <- s$planner
  ids <- .ard_report_ids(p)
  cl <- .study_codelists(p)
  spec <- .ard_hand_over(p)
  whole <- vapply(ids, function(id) tflspec::tfl_ard_spec_hash(spec, id, dir = s$path, codelists = cl), "")
  .ard_hash_cache$of <- NULL
  expect_identical(.ard_hashes(spec, ids, s$path, cl), whole)
  made <- character()
  orig <- tflspec::tfl_ard_spec_hash
  local_mocked_bindings(tfl_ard_spec_hash = function(spec, id, ...) {
    made <<- c(made, id)
    orig(spec, id, ...)
  }, .package = "tflspec")
  expect_identical(.ard_hashes(spec, ids, s$path, cl), whole)
  expect_identical(made, character())
  a <- p$ard
  i <- which(a$analyses$output_id %in% ids)[1L]
  a$analyses$label[i] <- "another"
  q <- p
  q$ard <- a
  now <- .ard_hashes(.ard_hand_over(q), ids, s$path, cl)
  expect_identical(made, a$analyses$output_id[i])
  expect_false(identical(now[[made]], whole[[made]]))
  # a source file the definition names: edited, every report's made again
  made <- character()
  a$study <- a$study[!a$study$key %in% "source", , drop = FALSE]
  a$study <- rbind(a$study, a$study[1L, ])
  a$study$key[nrow(a$study)] <- "source"
  a$study$value[nrow(a$study)] <- "programs/own.R"
  f <- file.path(s$path, "programs", "own.R")
  writeLines("f <- 1", f)
  q$ard <- a
  x1 <- .ard_hashes(.ard_hand_over(q), ids[1:2], s$path, cl)
  expect_identical(.ard_hashes(.ard_hand_over(q), ids[1:2], s$path, cl), x1)
  expect_identical(made, ids[1:2])
  writeLines("f <- 2 # edited", f)
  x2 <- .ard_hashes(.ard_hand_over(q), ids[1:2], s$path, cl)
  expect_identical(made, rep(ids[1:2], 2L))
  expect_false(any(x1 == x2))
})
