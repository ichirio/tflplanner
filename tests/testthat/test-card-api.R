# 3-2-1-1, 3-2-1-2, 3-2-4-2: the card's arguments as R functions, with the
# one check of a value by the argument's definition

ca_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))$planner
}

test_that("3-2-1-1: a value the definition does not accept is a problem that says what the field takes; R code and a blank are not", {
  p <- .card_value_problem("plan_paginate_rows", "max_rows", "abc")
  expect_match(as.character(p), "takes a whole number", fixed = TRUE)
  expect_match(.card_problem_text(p), "Takes a whole number, not \"abc\"", fixed = TRUE)
  expect_match(.card_problem_text(p, function(x) if (x == "a whole number") "整数" else x), "整数", fixed = TRUE)
  expect_match(as.character(.card_value_problem("plan_paginate_rows", "max_rows", 2.5)), "whole number", fixed = TRUE)
  e <- .card_value_problem("plan_paginate_rows", "split", "zzz")
  expect_match(as.character(e), "one of none, rows, group_safe, group_force, by_value", fixed = TRUE)
  expect_null(.card_value_problem("plan_paginate_rows", "max_rows", 40))
  expect_null(.card_value_problem("plan_paginate_rows", "split", "rows"))
  expect_null(.card_value_problem("plan_paginate_rows", "max_rows", tflspec::tfl_r("n_max")))
  expect_null(.card_value_problem("plan_paginate_rows", "max_rows", ""))
  expect_null(.card_value_problem("plan_paginate_rows", "max_rows", NA))
})

test_that("3-2-4-2, 3-2-1-2: add_card() and set_card_arg() write the card as the screen does; a refused value changes nothing", {
  skip_on_cran()
  p <- ca_sample()
  id <- "T-14-1-1"
  at <- function(x, path) .builder_item_at(builder_items(x, id), path)
  # the report has one plan_paginate_rows (max_rows 26): a card added takes
  # the arguments given, as the screen's switch writes it
  expect_identical(at(p, "plan_paginate_rows")$args$max_rows, 26L)
  q <- add_card(p, id, "plan_paginate_rows", list(max_rows = 40L))
  expect_identical(at(q, "plan_paginate_rows")$args$max_rows, 40L)
  w <- .builder_item_write(p, id, "plan_paginate_rows", list(max_rows = 40L), 1L)
  expect_identical(w$spec$text, q$spec$text)
  # one argument set, as text typed or a number: the others stay
  q2 <- set_card_arg(p, id, "plan_paginate_rows", "max_rows", "30")
  expect_identical(at(q2, "plan_paginate_rows")$args$max_rows, 30L)
  expect_identical(at(q2, "plan_paginate_rows")$args$split, "group_safe")
  q4 <- set_card_arg(p, id, "plan_paginate_rows", "max_rows", 30)
  expect_identical(q4$spec$text, q2$spec$text)
  # the screen's write of the same argument: the same
  w2 <- .builder_item_write(p, id, "plan_paginate_rows", list(max_rows = 30L, split = "group_safe"), 1L)
  expect_identical(w2$spec$text, q2$spec$text)
  # blank takes the argument away
  q3 <- set_card_arg(q2, id, "plan_paginate_rows", "max_rows", NULL)
  expect_false("max_rows" %in% names(at(q3, "plan_paginate_rows")$own_args))
  # refused: the message says what the argument takes
  expect_error(set_card_arg(q, id, "plan_paginate_rows", "max_rows", "abc"), "takes a whole number")
  expect_error(set_card_arg(q, id, "plan_paginate_rows", "split", "zzz"), "one of none, rows")
  expect_error(set_card_arg(q, id, "plan_paginate_rows", "nope", 1), "has no argument")
  expect_error(add_card(q, id, "not_a_card"), "not a card function")
  expect_error(add_card(q, id, "plan_paginate_rows", list(max_rows = "abc")), "takes a whole number")
})

test_that("3-2-1-1: the card read back keeps a refused field out and names it; a number field the browser cannot read is said without the text", {
  inp <- list(c1__max_rows = 2.5, c1__split = "rows")
  r <- spec_card_read(inp, "c1", "plan_paginate_rows")
  expect_identical(names(attr(r, "problems")), "max_rows")
  expect_false("max_rows" %in% names(r))
  expect_identical(r$split, "rows")
  expect_match(.card_problem_text(attr(r, "problems")$max_rows), "Takes a whole number, not \"2.5\"", fixed = TRUE)
  # the browser's blank for text it cannot read, and its flag
  inp <- list(c1__max_rows = "", c1__split = "rows", c1__max_rows__bad = TRUE)
  r <- spec_card_read(inp, "c1", "plan_paginate_rows")
  expect_identical(.card_problem_text(attr(r, "problems")$max_rows), "Takes a whole number.")
  # a field right: no problem; R switched on: not judged
  inp <- list(c1__max_rows = 40, c1__split = "rows", c1__max_rows__bad = FALSE)
  expect_null(attr(spec_card_read(inp, "c1", "plan_paginate_rows"), "problems"))
  inp <- list(c1__max_rows = "", c1__max_rows__r = "n_max", c1__max_rows__isr = TRUE, c1__split = "rows")
  expect_null(attr(spec_card_read(inp, "c1", "plan_paginate_rows"), "problems"))
})

# values typed in a card's fields on the figure's screen (the browser sends
# every field: those the card starts with are typed too)
fc_type <- function(session, html, path, ...) {
  m <- regmatches(html, regexpr(sprintf("id=\"g[0-9]+_card_%s\"", gsub("[^A-Za-z0-9_]", "_", path)), html))
  v <- list(...)
  do.call(session$setInputs, stats::setNames(v, paste0(sub("^id=\"(.*)\"$", "\\1", m), "__", names(v))))
  session$elapse(400)
}

test_that("add_card() and set_card_arg() write a KM figure's cards as the screen does", {
  skip_on_cran()
  fc <- fc_study()
  shiny::testServer(server_for(fc$study$meta$study_id), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", target = fc$KM, step = "data", content_nav = "content")
    output$fig_cards_form$html
    p <- rv$p
    session$setInputs(fig_add_pick = "geom_vline")
    fc_type(session, output$fig_cards_form$html, "fig:geom_vline_1", xintercept = "6", linetype = "dashed")
    q <- add_card(p, fc$KM, "geom_vline", list(xintercept = 6))
    expect_identical(q$spec$outputs[[fc$KM]]$content, rv$p$spec$outputs[[fc$KM]]$content)
    expect_identical(q$spec$text, rv$p$spec$text)
    fc_type(session, output$fig_cards_form$html, "fig:geom_vline_1", colour = "red")
    q <- set_card_arg(q, fc$KM, "geom_vline", "colour", "red")
    expect_identical(q$spec$outputs[[fc$KM]]$content, rv$p$spec$outputs[[fc$KM]]$content)

    # a second one is another card, and is set by k
    q <- add_card(q, fc$KM, "geom_vline", list(xintercept = 12))
    q <- set_card_arg(q, fc$KM, "geom_vline", "xintercept", 18, k = 2)
    now <- q$spec$outputs[[fc$KM]]$content
    expect_identical(.fig_ids(now), c("geom_vline_1", "geom_vline_2"))
    expect_equal(c(now[[1L]]$args$xintercept, now[[2L]]$args$xintercept), c(6, 18))

    expect_error(add_card(p, fc$KM, "geom_vline"), "xintercept")
    expect_error(set_card_arg(q, fc$KM, "geom_vline", "xintercept", NULL), "xintercept")
    expect_error(set_card_arg(p, fc$KM, "geom_vline", "colour", "red"), "add_card()", fixed = TRUE)
    expect_error(add_card(p, fc$KM, "plan_cells"), "not a card function of a figure")
    expect_error(add_card(p, fc$KM, "geom_vline", list(nope = 1)), "has no argument")
    expect_error(set_card_arg(q, fc$KM, "geom_vline", "lineend", "zzz"), "one of butt")
    expect_error(add_card(p, fc$KM, "geom_vline", list(xintercept = 6), plot = "box"), "no plot")
    expect_error(add_card(p, fc$FOREST, "geom_vline", list(xintercept = 6)), "no cards")
  })
})

test_that("... and those of a named plot and of the arrangement of the plots", {
  skip_on_cran()
  fc <- fc_study(plots = TRUE)
  shiny::testServer(server_for(fc$study$meta$study_id), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", target = fc$BOX, step = "data", content_nav = "content")
    output$fig_cards_form$html
    p <- rv$p
    session$setInputs(fig_add_pick = "geom_hline")
    fc_type(session, output$fig_cards_form$html, "fig:geom_hline_1", yintercept = "120", linetype = "dashed")
    q <- add_card(p, fc$BOX, "geom_hline", list(yintercept = 120))
    expect_identical(q$spec$outputs[[fc$BOX]]$content, rv$p$spec$outputs[[fc$BOX]]$content)
    expect_identical(add_card(p, fc$BOX, "geom_hline", list(yintercept = 120), plot = "box")$spec$text, q$spec$text)
    n <- add_card(p, fc$BOX, "theme_bw", plot = "n_plot")$spec$outputs[[fc$BOX]]$content
    expect_identical(n[[1L]]$fn, "n_plot")

    session$setInputs(fig_part = .fig_whole)
    fc_type(session, output$fig_cards_form$html, "fig:wrap_plots", plots = c("box", "n_plot"), ncol = 1L, heights = c("1", "5"))
    q <- set_card_arg(q, fc$BOX, "wrap_plots", "heights", c(1, 5))
    expect_identical(q$spec$outputs[[fc$BOX]]$content, rv$p$spec$outputs[[fc$BOX]]$content)

    expect_error(add_card(p, fc$BOX, "theme_bw", plot = "zzz"), "box, n_plot")
    expect_error(set_card_arg(p, fc$BOX, "wrap_plots", "plots", "zzz"), "box, n_plot")
    expect_error(add_card(p, "T-14-1-1", "plan_paginate_rows", plot = "box"), "figure")
  })
})
