# The cards a report adds to its figure (spec 3-11-6): items of its own content,
# after the template's.

# (the sample study with its KM figure as "KM", its forest plot as "FOREST", and
# with `plots` a box plot, a trend and a scatter added to it)
fc_study <- function(plots = FALSE, env = parent.frame()) {
  s <- suppressMessages(sample_study_copy(local_home(env)))
  if (plots) {
    args <- list(f_box = c("param: SYSBP", "value: AVAL"), f_trend = c("param: SYSBP", "value: AVAL"),
                 f_scatter_ref = c("where: !r PARAMCD == \"SYSBP\" & AVISITN == 2", "x: BASE", "y: AVAL"))
    for (n in names(args)) {
      writeLines(c("spec_version: 3", paste0("id: X-", n), "kind: figure", paste("label:", n), "template:",
                   paste0("  ", c(paste0("name: tflspec_v1/", n), "population: SAF", "from: ADVS", "by: TRT01A", args[[n]]))),
                 file.path(s$path, "spec", "outputs", paste0("X-", n, ".yml")))
    }
    s <- suppressMessages(open_study(s$path))
  }
  out <- s$planner$spec$outputs
  of <- function(tpl) names(Filter(function(o) identical(basename(o$template$name %||% ""), tpl), out))[1L]
  list(study = s, KM = of("f_km"), FOREST = of("f_forest_hr"), BOX = of("f_box"), TREND = of("f_trend"), SCATTER = of("f_scatter_ref"))
}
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
  there <- .fig_refit(o, p$spec$study)
  expect_identical(vapply(there$content, function(i) i$fn, ""), "box")
  expect_identical(.fig_ids(there$content[[1L]]$items), "geom_hline_1")
  expect_identical(.fig_refit(there, p$spec$study), there)
  k <- out[[fc$KM]]
  k$content <- there$content
  expect_identical(.fig_ids(.fig_refit(k, p$spec$study)$content), "geom_hline_1")
  f <- out[[fc$FOREST]]
  f$content <- list(line)
  expect_identical(.fig_refit(f, p$spec$study), f)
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
