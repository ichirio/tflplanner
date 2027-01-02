# The cards a report adds to its figure (spec 3-11-6): items of its own content,
# after the template's.

fc_content <- function(p, id) p$spec$outputs[[id]]$content

test_that("the functions found, by name and by meaning in both languages", {
  expect_true(all(.fig_usual %in% .fig_fns()$fn))
  expect_false(any(c("plan_cells", "rtfplot", "wrap_plots", "ggsurvfit") %in% .fig_fns()$fn))
  expect_identical(.fig_find("vline")[1L], "geom_vline")
  expect_identical(.fig_find("xintercept")[1L], "geom_vline")
  expect_identical(.fig_find("point")[1L], "geom_point")
  expect_true("geom_vline" %in% .fig_find("vertical line"))
  expect_true("geom_vline" %in% .fig_find("\u5782\u76f4"))
  expect_identical(.fig_find("  "), character())
  expect_match(as.character(.fig_hits_ui("geom")), "more: type more", fixed = TRUE)
  expect_match(as.character(.fig_hits_ui("zzz")), "None found", fixed = TRUE)
  # by an argument's label: the axes first, whose main arguments these are
  for (x in c("\u76ee\u76db", "tick", "breaks")) expect_identical(.fig_find(x)[1:2], c("scale_x_continuous", "scale_y_continuous"))
  expect_true("annotation_logticks" %in% .fig_find("\u76ee\u76db"))
  # what the template has and can have only once: said, not offered
  risk <- as.character(.fig_hits_ui("risktable", once = c("add_risktable", "add_risktable_strata_symbol")))
  expect_match(risk, "has it already: add_risktable()", fixed = TRUE)
  expect_no_match(risk, "data-fn", fixed = TRUE)
})

test_that("a layer's needed aesthetics are the first fields of its card", {
  first <- function(fn) spec_card_fields(fn)$name[1L]
  expect_identical(first("geom_vline"), "xintercept")
  expect_identical(first("geom_hline"), "yintercept")
  expect_identical(spec_card_fields("geom_abline")$name[1:2], c("slope", "intercept"))
})

test_that("items put, moved and named; what a card does not show stays", {
  base <- list(ids = c("labels", "y_scale"), fns = "labs")
  x <- .fig_put(list(), "geom_vline_1", "geom_vline", list(xintercept = 6))
  x <- .fig_put(x, "theme_1", "theme", list(legend.position = "top"))
  x <- c(x, list(tflspec::tfl_item("geom_hline", list(yintercept = 0.5))))
  x <- .fig_named(x, base)
  expect_identical(.fig_ids(x), c("geom_vline_1", "theme_1", "geom_hline_1"))
  # an item that changes the template's is no card of its own, and keeps its place
  x <- append(x, list(c(tflspec::tfl_item("labs", list(x = "Months")), id = "labels")), after = 1L)
  class(x[[2L]]) <- "tfl_item"
  expect_identical(.fig_added(x, base), c(1L, 3L, 4L))
  expect_identical(.fig_ids(.fig_move(x, "theme_1", -1L, base)), c("theme_1", "labels", "geom_vline_1", "geom_hline_1"))
  expect_identical(.fig_move(x, "geom_hline_1", 1L, base), x)
  x[[1L]]$when <- "a"
  expect_identical(.fig_put(x, "geom_vline_1", "geom_vline", list(xintercept = 12))[[1L]]$when, "a")
  expect_identical(.fig_new_id("theme", .fig_ids(x)), "theme_2")
})

test_that("a card is not written before it has what it needs", {
  expect_match(.fig_missing("geom_vline", list(linetype = "dashed")), "xintercept")
  expect_null(.fig_missing("geom_vline", list(xintercept = 6)))
  expect_match(.fig_missing("annotate", list(geom = "text", x = 1, y = 1)), "label")
  expect_null(.fig_missing("annotate", list(geom = "rect", xmin = 1, ymin = 1)))
  expect_match(.fig_missing("scale_y_continuous", list()), "at least one")
  expect_null(.fig_missing("theme_bw", list()))
  expect_null(.fig_missing("geom_point", list()))
})

test_that("cards are added, written once filled, moved, removed and put back", {
  skip_on_cran()
  fc <- fc_study()
  shiny::testServer(server_for(fc$study$meta$study_id), {
    rv <- session$userData$rv
    press <- function(...) session$setInputs(...)
    press(nav = "make", target = fc$KM, step = "data", content_nav = "content")
    html <- function() output$fig_cards_form$html
    first <- html()
    expect_match(first, "rp-fig-cards", fixed = TRUE)
    # of the template's functions, those one more takes the place of; no second table or mark
    expect_match(first, "data-fn=\"scale_x_continuous\"", fixed = TRUE)
    expect_no_match(first, "data-fn=\"(add_risktable|tfl_km_summary|add_censor_mark)\"")
    card <- function(path) {
      m <- regmatches(html(), regexpr(sprintf("id=\"g[0-9]+_card_%s\"", gsub("[^A-Za-z0-9_]", "_", path)), html()))
      sub("^id=\"(.*)\"$", "\\1", m)
    }
    put <- function(path, ...) {
      v <- list(...)
      do.call(session$setInputs, stats::setNames(v, paste0(card(path), "__", names(v))))
      session$elapse(400)
    }
    press(fig_add_pick = "geom_vline")
    expect_match(html(), "Not written yet", fixed = TRUE)
    expect_length(fc_content(rv$p, fc$KM), 0L)
    put("fig:geom_vline_1", xintercept = "6", linetype = "dashed")
    now <- fc_content(rv$p, fc$KM)
    expect_identical(.fig_ids(now), "geom_vline_1")
    expect_equal(now[[1L]]$args$xintercept, 6)
    # (the field keeps its focus: the cards are not drawn again by what is typed)
    drawn <- html()
    put("fig:geom_vline_1", xintercept = "12")
    expect_equal(fc_content(rv$p, fc$KM)[[1L]]$args$xintercept, 12)
    expect_identical(html(), drawn)
    # the program has it after the template's layers
    code <- program_code(rv$p, fc$KM)
    expect_gt(grep("geom_vline(", code, fixed = TRUE)[1L], grep("ggsurvfit(", code, fixed = TRUE)[1L])

    press(fig_add_pick = "theme")
    put("fig:theme_1", legend.position = "top")
    expect_identical(.fig_ids(fc_content(rv$p, fc$KM)), c("geom_vline_1", "theme_1"))
    press(fig_card_move = list(path = "fig:theme_1", by = "up"))
    expect_identical(.fig_ids(fc_content(rv$p, fc$KM)), c("theme_1", "geom_vline_1"))
    before <- fc_content(rv$p, fc$KM)
    press(b_card_remove = list(path = "fig:theme_1", t = 1))
    expect_identical(.fig_ids(fc_content(rv$p, fc$KM)), "geom_vline_1")
    press(b_card_undo = 1)
    expect_identical(fc_content(rv$p, fc$KM), before)
    expect_match(html(), "fig:theme_1", fixed = TRUE)
    # as R
    press(b_card_r = list(path = "fig:geom_vline_1", t = 2))
    press(b_r_text = "xintercept = c(6, 12)", b_r_ok = 1)
    expect_equal(unlist(fc_content(rv$p, fc$KM)[[2L]]$args$xintercept), c(6, 12))
    # what it needs taken away: out of the report, the card still there
    press(b_card_r = list(path = "fig:geom_vline_1", t = 3))
    press(b_r_text = "linetype = \"dotted\"", b_r_ok = 2)
    expect_identical(.fig_ids(fc_content(rv$p, fc$KM)), "theme_1")
    expect_match(html(), "fig:geom_vline_1", fixed = TRUE)
    # a figure that one function draws: no cards
    open_report(session, fc$FOREST)
    expect_null(html())
  })
})

test_that("a layer's own data is a field of its card: reading the card leaves it", {
  defs <- spec_card_defs("geom_point")
  expect_true("data" %in% setdiff(defs$formals, .data_args_of(defs)))
  own <- list(data = structure("adsl[1:3, ]", class = "tfl_r"), size = 2)
  page <- as.character(spec_card("c", "geom_point", list(fn = "geom_point", args = own), ctx = list()))
  expect_match(page, "adsl[1:3, ]", fixed = TRUE)
})

test_that("an item put back keeps its when", {
  x <- .fig_put(list(), "v", "geom_vline", list(xintercept = 6), 1, structure("has_ref", class = "tfl_r"))
  expect_identical(as.character(x[[1L]]$when), "has_ref")
})

test_that("an unfinished card: kept as typed, asked about, let go with its study; the template's change draws the cards again", {
  skip_on_cran()
  fc <- fc_study()
  shiny::testServer(server_for(fc$study$meta$study_id), {
    rv <- session$userData$rv
    press <- function(...) session$setInputs(...)
    press(nav = "make", target = fc$KM, step = "data", content_nav = "content")
    html <- function() output$fig_cards_form$html
    loses <- function() shiny::isolate(session$userData$leaving_loses())
    html()
    press(fig_add_pick = "geom_vline")
    expect_length(loses(), 0L)
    # as R on a card not written yet: the card says it
    press(b_card_r = list(path = "fig:geom_vline_1", t = 1))
    press(b_r_text = "linetype = \"dotted\", colour = \"red\"", b_r_ok = 1)
    expect_length(fc_content(rv$p, fc$KM), 0L)
    expect_match(html(), "dotted", fixed = TRUE)
    expect_match(loses(), "not in the report yet")
    press(b_card_r = list(path = "fig:geom_vline_1", t = 2))
    press(b_r_text = "xintercept = 6, colour = \"red\"", b_r_ok = 2)
    expect_identical(fc_content(rv$p, fc$KM)[[1L]]$args$colour, "red")
    expect_length(loses(), 0L)
    # each card can be moved as soon as it is there
    expect_match(html(), "rp-tool-up", fixed = TRUE)
    expect_match(html(), "rp-tool-down", fixed = TRUE)
    # removed, one of the same kind added, Undo: two cards with an id each
    press(b_card_remove = list(path = "fig:geom_vline_1", t = 3))
    press(fig_add_pick = "geom_vline", b_card_undo = 1)
    expect_identical(.fig_ids(fc_content(rv$p, fc$KM)), "geom_vline_1")
    expect_match(html(), "fig:geom_vline_1", fixed = TRUE)
    expect_match(html(), "fig:geom_vline_2", fixed = TRUE)
    # the risk table off in the template: it can be added
    expect_no_match(html(), "data-fn=\"add_risktable\"", fixed = TRUE)
    # another template: none of the KM's cards
    p <- rv$p
    p$spec$outputs[[fc$KM]]$template <- p$spec$outputs[[fc$FOREST]]$template
    rv$p <- p
    session$flushReact()
    expect_null(html())
    # let go with the changes
    rv$discard_ver <- (rv$discard_ver %||% 0L) + 1L
    session$flushReact()
    expect_length(loses(), 0L)
  })
})

test_that("the items of a template's named plot: read, written in place, and moved to another template's plot", {
  skip_on_cran()
  fc <- fc_study(plots = TRUE)
  p <- shiny::isolate(fc$study$planner)
  out <- p$spec$outputs
  base <- function(id) .fig_base(out[[id]], p$spec$study)
  expect_null(base(fc$KM)$plot)
  expect_identical(vapply(c(fc$BOX, fc$TREND, fc$SCATTER), function(i) base(i)$plot, "", USE.NAMES = FALSE), c("box", "trend", "scatter"))
  expect_true("scale_x_discrete" %in% base(fc$BOX)$fns)
  expect_null(base(fc$FOREST))
  # written into the plot; the other plot's own items stay; none left, its entry goes
  b <- base(fc$BOX)
  line <- tflspec::tfl_item("geom_hline", list(yintercept = 5))
  line$id <- "geom_hline_1"
  other <- tflspec::tfl_plot("n_plot", list(tflspec::tfl_item("theme", list(legend.position = "none"))))
  x <- .fig_with(list(other), b, list(line))
  expect_identical(x[[1L]], other)
  expect_identical(.fig_ids(.fig_items(x, b)), "geom_hline_1")
  expect_identical(.fig_with(x, b, list()), list(other))
  # another template: the cards come along, from a plot without a name to one with, and back
  o <- out[[fc$BOX]]
  o$content <- list(line)
  there <- .fig_refit(o, p$spec$study)$o
  expect_identical(vapply(there$content, function(i) i$fn, ""), "box")
  expect_identical(.fig_ids(there$content[[1L]]$items), "geom_hline_1")
  expect_identical(.fig_refit(there, p$spec$study, "box")$o, there)
  k <- out[[fc$KM]]
  k$content <- c(there$content, list(other, tflspec::tfl_item("wrap_plots", list(heights = list(1, 2)))))
  to_km <- .fig_refit(k, p$spec$study, "box")$o$content
  expect_true("geom_hline_1" %in% .fig_ids(to_km))
  # (what has no place there stays in the report, and is named)
  expect_setequal(vapply(to_km[.fig_left(to_km, base(fc$KM))], function(i) i$fn, ""), c("n_plot", "wrap_plots"))
  tr <- out[[fc$TREND]]
  tr$content <- k$content
  to_trend <- .fig_refit(tr, p$spec$study, "box")$o$content
  expect_setequal(vapply(to_trend, function(i) i$fn, ""), c("trend", "n_plot", "wrap_plots"))
  expect_length(.fig_left(to_trend, base(fc$TREND)), 0L)
  tr$content[[3L]]$args <- list(plots = list("n_plot", "box"))
  expect_identical(.fig_left(tr$content, base(fc$TREND)), c(1L, 3L))
  f <- out[[fc$FOREST]]
  f$content <- list(line)
  expect_null(.fig_refit(f, p$spec$study))
})

test_that("a card on a box plot is written into the plot's items, and the program has it there", {
  skip_on_cran()
  fc <- fc_study(plots = TRUE)
  shiny::testServer(server_for(fc$study$meta$study_id), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", target = fc$BOX, step = "data", content_nav = "content")
    html <- output$fig_cards_form$html
    expect_match(html, "rp-fig-cards", fixed = TRUE)
    session$setInputs(fig_add_pick = "geom_hline")
    html <- output$fig_cards_form$html
    cid <- sub("^id=\"(.*)\"$", "\\1", regmatches(html, regexpr("id=\"g[0-9]+_card_fig_geom_hline_1\"", html)))
    do.call(session$setInputs, stats::setNames(list("120"), paste0(cid, "__yintercept")))
    session$elapse(400)
    x <- fc_content(rv$p, fc$BOX)
    expect_identical(x[[1L]]$fn, "box")
    expect_equal(x[[1L]]$items[[1L]]$args$yintercept, 120)
    code <- program_code(rv$p, fc$BOX)
    at <- function(x) grep(x, code, fixed = TRUE)[1L]
    expect_gt(at("geom_hline("), at("p_box <- "))
    expect_lt(at("geom_hline("), at("p_n_plot <- "))
  })
})

test_that("the arrangement: what is another than the template's is kept, and nothing else", {
  layout <- list(plots = list("box", "n_plot"), ncol = 1L, heights = list(1, 0.2))
  w <- function(content, args) .fig_layout_with(content, layout, args)
  expect_length(w(NULL, layout), 0L)
  args <- layout
  args$heights <- list(1, 0.5)
  args$guides <- "collect"
  x <- w(NULL, args)
  expect_identical(names(x[[1L]]$args), c("heights", "guides"))
  it <- .fig_layout_item(x, layout)
  expect_equal(unlist(it$args$heights), c(1, 0.5))
  expect_identical(it$arg_from$ncol, "template")
  expect_identical(it$arg_from$guides, "own")
  # one taken away is taken from the template's; the plots never are
  y <- w(x, layout["heights"])
  expect_s3_class(y[[1L]]$args$ncol, "tfl_unset")
  expect_null(y[[1L]]$args$plots)
  expect_null(.fig_layout_item(y, layout)$args$ncol)
  # what the card does not show stays
  x[[1L]]$when <- "has_n"
  expect_identical(w(x, layout["heights"])[[1L]]$when, "has_n")
  # as the template's again: gone, the other items where they were
  rest <- list(tflspec::tfl_plot("box", list(tflspec::tfl_item("geom_hline", list(yintercept = 1)))))
  expect_identical(w(c(y, rest), layout), rest)
})

test_that("the whole figure's card is written, in the program, and put back; each plot has its own cards", {
  skip_on_cran()
  fc <- fc_study(plots = TRUE)
  shiny::testServer(server_for(fc$study$meta$study_id), {
    rv <- session$userData$rv
    press <- function(...) session$setInputs(...)
    press(nav = "make", target = fc$BOX, step = "data", content_nav = "content")
    html <- function() output$fig_cards_form$html
    expect_match(html(), "data-part=\".whole\"", fixed = TRUE)
    press(fig_part = .fig_whole)
    expect_match(html(), "fig:wrap_plots", fixed = TRUE)
    expect_no_match(html(), "fig_add_pick", fixed = TRUE)
    press(b_card_r = list(path = "fig:wrap_plots", t = 1))
    press(b_r_text = "plots = c(\"n_plot\", \"box\"), ncol = 1, heights = c(1, 5)", b_r_ok = 1)
    x <- fc_content(rv$p, fc$BOX)
    expect_identical(x[[1L]]$fn, "wrap_plots")
    expect_setequal(names(x[[1L]]$args), c("plots", "heights"))
    expect_match(paste(program_code(rv$p, fc$BOX), collapse = "\n"), "wrap_plots(p_n_plot, p_box, ncol = 1, heights = c(1, 5))", fixed = TRUE)
    expect_match(html(), "rp-revert", fixed = TRUE)
    # the table of n's own cards
    press(fig_part = "n_plot")
    expect_no_match(html(), "fig:wrap_plots", fixed = TRUE)
    press(fig_add_pick = "theme_bw")
    expect_setequal(vapply(fc_content(rv$p, fc$BOX), function(i) i$fn, ""), c("wrap_plots", "n_plot"))
    press(fig_part = "box")
    expect_no_match(html(), "fig:theme_bw_1", fixed = TRUE)
    press(fig_part = .fig_whole)
    press(b_card_revert = list(path = "fig:wrap_plots", t = 2))
    expect_identical(vapply(fc_content(rv$p, fc$BOX), function(i) i$fn, ""), "n_plot")
    # another report opens with its first plot
    open_report(session, fc$TREND)
    expect_match(html(), "fig_add_pick", fixed = TRUE)
  })
})

test_that("a list of a whole number and one that is not is shown, and read back is no change", {
  expect_match(as.character(arg_field("c", "heights", "list<number>", value = list(1L, 0.2))), "value=\"0.2\" selected")
  expect_true(.same_value(c(1, 0.2), list(1L, 0.2)))
  expect_false(.same_value(c(0.2, 1), list(1L, 0.2)))
  expect_false(.same_value("a", list(a = "a")))
  # a card's list of numbers is read as numbers
  expect_identical(.form_list_value(c("1", "0.2"), "list<number>"), c(1, 0.2))
  expect_identical(.form_list_value(c("1", "b"), "list<number>"), c("1", "b"))
  expect_identical(.form_list_value("1", "list<column>|list<number>"), "1")
  layout <- list(plots = c("box", "n_plot"), heights = list(1L, 0.2))
  read <- spec_card_read(list(c__plots = c("box", "n_plot"), c__heights = c("1", "0.2")), "c", "wrap_plots")
  expect_length(.fig_layout_with(NULL, layout, spec_card_args(read, .fig_layout_item(NULL, layout), "wrap_plots")), 0L)
  marks <- .fig_field_marks(.fig_layout_item(list(tflspec::tfl_item("wrap_plots", list(heights = list(1, 2)))),
                                             list(plots = c("a", "b"), heights = list(1, 1))))
  expect_match(marks$heights, "data-from=\"own\"")
  expect_match(marks$plots, "data-from=\"template\"")
  expect_identical(marks$guides, "")
})

test_that("a KM figure changed to a box plot on the screen: its cards come along once the box plot has its arguments", {
  skip_on_cran()
  fc <- fc_study(plots = TRUE)
  shiny::testServer(server_for(fc$study$meta$study_id), {
    rv <- session$userData$rv
    press <- function(...) suppressWarnings(suppressMessages(session$setInputs(...)))
    html <- function() output$fig_cards_form$html
    press(nav = "make", target = fc$KM, step = "data", content_nav = "content")
    html()
    press(fig_add_pick = "geom_hline")
    press(b_card_r = list(path = "fig:geom_hline_1", t = 1))
    press(b_r_text = "yintercept = 120", b_r_ok = 1)
    # ... and one that still waits for its place
    press(fig_add_pick = "geom_vline")
    press(tpl_switch = "tflspec_v1/f_box")
    press(tpl_switch_ok = 1)
    expect_identical(basename(.tpl_of(rv$p, fc$KM)$name), "f_box")
    p <- rv$p
    expect_null(.fig_base(p$spec$outputs[[fc$KM]], p$spec$study))
    expect_identical(vapply(fc_content(p, fc$KM), function(i) i$fn, ""), "geom_hline")
    fill <- function(...) {
      for (o in c("tpl_card_data", "tpl_card_ard", "tpl_card_fig")) try(output[[o]], silent = TRUE)
      v <- list(...)
      do.call(press, stats::setNames(v, paste0("tpl_tflspec_v1_f_box__", names(v))))
      session$elapse(400)
    }
    fill(from = "ADVS")
    fill(param = "SYSBP")
    fill(value = "AVAL")
    expect_identical(vapply(fc_content(rv$p, fc$KM), function(i) i$fn, ""), "box")
    expect_match(html(), "fig:geom_hline_1", fixed = TRUE)
    expect_match(html(), "fig:geom_vline_1", fixed = TRUE)
    # the table of n off: what the report has for it is named, and taken out on request
    press(fig_part = .fig_whole)
    press(b_card_r = list(path = "fig:wrap_plots", t = 2))
    press(b_r_text = "plots = c(\"n_plot\", \"box\"), ncol = 1, heights = c(1, 5)", b_r_ok = 2)
    expect_no_match(html(), "fig_left_out", fixed = TRUE)
    fill(n_table = FALSE)
    expect_match(html(), "fig_left_out", fixed = TRUE)
    press(fig_left_out = 1)
    expect_identical(vapply(fc_content(rv$p, fc$KM), function(i) i$fn, ""), "box")
    expect_no_match(html(), "fig_left_out", fixed = TRUE)
  })
})

test_that("a card in the place of the template's: it starts with the template's values, and Remove gives the template's back", {
  skip_on_cran()
  fc <- fc_study()
  shiny::testServer(server_for(fc$study$meta$study_id), {
    rv <- session$userData$rv
    press <- function(...) suppressWarnings(suppressMessages(session$setInputs(...)))
    html <- function() output$fig_cards_form$html
    drawn <- function() {
      r <- suppressWarnings(.resolved_last(rv$p$spec$outputs[[fc$KM]], rv$p$spec$study))$content
      list(ids = .fig_ids(r), y = Find(function(i) identical(i$id, "y_scale"), r)$args)
    }
    press(nav = "make", target = fc$KM, step = "data", content_nav = "content")
    expect_match(html(), "data-id=\"y_scale\"", fixed = TRUE)
    was <- drawn()
    press(fig_over_pick = "y_scale")
    expect_identical(.fig_ids(fc_content(rv$p, fc$KM)), "y_scale")
    # the figure is the same one: the values, and the card's place among the template's
    expect_identical(drawn(), was)
    expect_match(html(), "fig:y_scale", fixed = TRUE)
    expect_no_match(html(), "data-id=\"y_scale\"", fixed = TRUE)
    press(b_card_r = list(path = "fig:y_scale", t = 1))
    press(b_r_text = "breaks = c(0, 0.5, 1)", b_r_ok = 1)
    expect_identical(drawn()$ids, was$ids)
    expect_identical(as.numeric(unlist(drawn()$y$breaks)), c(0, 0.5, 1))
    # one more card beside it, then the template's again
    press(fig_add_pick = "labs")
    press(b_card_remove = list(path = "fig:y_scale", t = 2))
    expect_identical(drawn(), was)
    expect_match(html(), "data-id=\"y_scale\"", fixed = TRUE)
    press(b_card_undo = 1)
    expect_identical(as.numeric(unlist(drawn()$y$breaks)), c(0, 0.5, 1))
    # its template's card switched off by a field: still a replaced one, and said so
    p <- rv$p$spec
    o <- p$outputs[[fc$KM]]
    o$content <- list(tflspec::tfl_item("add_censor_mark", list(size = 5)))
    o$content[[1L]]$id <- "censor"
    expect_identical(.fig_over(o$content, .fig_base(o, p$study)), 1L)
    expect_false("censor" %in% names(.fig_base(o, p$study)$off))
    o$template$args$censor_mark <- FALSE
    b <- .fig_base(o, p$study)
    expect_identical(b$off[["censor"]], "add_censor_mark")
    expect_identical(.fig_over(o$content, b), 1L)
    expect_length(.fig_added(o$content, b), 0L)
    it <- list(id = "censor", fn = "add_censor_mark", args = list(size = 5), path = "fig:censor", present = TRUE, over = TRUE)
    page <- as.character(.fig_cards_ui(list(it), list(NULL), function(x) "c1", b))
    expect_match(page, "Switched off in the template's fields", fixed = TRUE)
    # no id that the template's figure has not
    press(fig_over_pick = "no_such")
    expect_identical(.fig_ids(fc_content(rv$p, fc$KM)), "y_scale")
  })
})

test_that("a template's card inside a named plot is replaced in that plot; a switched off one is not offered", {
  skip_on_cran()
  fc <- fc_study(plots = TRUE)
  # (by report: the plot's own card, one of its table of numbers)
  for (k in list(c(fc$BOX, "boxes", "n_text"), c(fc$TREND, "line", "n_text"), c(fc$SCATTER, "points"))) {
    shiny::testServer(server_for(fc$study$meta$study_id), {
      rv <- session$userData$rv
      press <- function(...) suppressWarnings(suppressMessages(session$setInputs(...)))
      html <- function() output$fig_cards_form$html
      drawn <- function() suppressWarnings(.resolved_last(rv$p$spec$outputs[[k[1L]]], rv$p$spec$study))$content
      press(nav = "make", target = k[1L], step = "data", content_nav = "content")
      was <- drawn()
      for (id in k[-1L]) {
        if (startsWith(id, "n_")) press(fig_part = "n_plot")
        expect_match(html(), paste0("data-id=\"", id, "\""), fixed = TRUE)
        expect_no_match(html(), "data-id=\"(n_)?colour\"")
        press(fig_over_pick = id)
        expect_match(html(), paste0("fig:", id), fixed = TRUE)
        # the same figure, until a value is changed
        expect_identical(drawn(), was)
      }
      own <- fc_content(rv$p, k[1L])
      expect_identical(unname(unlist(lapply(own, function(p) .fig_ids(p$items)))), k[-1L])
    })
  }
})
