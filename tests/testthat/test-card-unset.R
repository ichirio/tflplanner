# "(none)" (`!unset`) on the template cards and the code SPEC cards: shown for
# a value that is tfl_unset(), chosen on any optional argument, written as
# `!unset` and read back as it.  The Page tab's pattern (page_form.R,
# page_spec.R), on the other two kinds of card.

U <- function() tflspec::tfl_unset()

# the template's parameters as a mock gives them: unset defaults on a select,
# a many-valued select, a text, a number and a flag
.unset_prm <- function(listing_params) {
  prm <- listing_params
  p1 <- function(name, type, ...) structure(utils::modifyList(
    list(name = name, default = U(), required = FALSE, doc = name, type = type, multiple = FALSE),
    list(...)), class = "tfl_param")
  prm$by_break$default <- U()
  prm$by$default <- U()
  prm$txtx <- p1("txtx", "text")
  prm$numx <- p1("numx", "number")
  prm$flagx <- p1("flagx", "flag")
  prm$txty <- p1("txty", "text", default = "keep")
  # (the columns as a list field, the columns widget's: the dialog's text)
  prm$columns <- structure(list(name = "columns", type = "list", multiple = TRUE, required = TRUE,
                                doc = "columns", fields = c("vars", "label", "width", "collapse_repeats")),
                           class = "tfl_param")
  prm
}

# a study with a template listing (the sample's, fictional data)
.unset_study <- function(id = "L-TPL") {
  home <- local_home(parent.frame())
  s <- suppressMessages(sample_study_copy(home))
  args <- list(from = "ADAE",
               columns = list(list(vars = "USUBJID", label = "Subject"),
                              list(vars = "AEDECOD", label = "Term", width = 30L)))
  o <- tflspec::tfl_output(id, "listing", label = "AE listing",
                           template = list(name = "tflspec_v1/l_records", args = args))
  s$planner <- .spec_add_output(s$planner, o, label = "AE listing")
  suppressWarnings(suppressMessages(save_study(s, home = home)))
}
.tag_of <- function(html, id, tag) {
  regmatches(html, regexpr(sprintf('<%s[^>]*id="%s"[^>]*>', tag, id), html))
}
.select_of <- function(html, id) {
  regmatches(html, regexpr(sprintf('(?s)<select[^>]*id="%s".*?</select>', id), html, perl = TRUE))
}

test_that("a flag's (none) stays when the card is drawn again, its default TRUE or unset", {
  skip_on_cran()
  # the switch drawn off for a "(none)" says FALSE: no edit, unless moved by hand
  expect_true(.tpl_flag_off_drawn("flag", FALSE, U(), NULL))
  expect_true(.tpl_flag_off_drawn("flag", FALSE, U(), TRUE))
  expect_false(.tpl_flag_off_drawn("flag", FALSE, U(), FALSE))
  expect_false(.tpl_flag_off_drawn("flag", TRUE, U(), NULL))
  expect_false(.tpl_flag_off_drawn("flag", FALSE, TRUE, NULL))
  expect_false(.tpl_flag_off_drawn("text", FALSE, U(), NULL))
  # t_summary's missing_row and total (flags)
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output("T-TPL", "table", label = "AEs",
                           template = list(name = "tflspec_v1/t_summary", args = list(population = "SAF", by = "TRT01A", continuous = "AGE"))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "AEs", population = "SAF")
  s <- suppressWarnings(suppressMessages(save_study(s, home = home)))
  # (the edits come quicker than any window in which an old card's value
  # said back is held back, .tpl_stale_say(): the test is as fast as a
  # machine can run it -- a switch moved by hand is an edit all the same)
  withr::local_options(tflplanner.tpl_stale_window = 3600)
  # (each write says the template's flags override the study standard's)
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    args <- function() .tpl_of(rv$p, "T-TPL")$args
    session$setInputs(target = "T-TPL", nav = "make", step = "content", content_nav = "content")
    expect_match(tpl_cards_html(output), "tpl_tflspec_v1_t_summary__missing_row", fixed = TRUE)
    session$setInputs(tpl_tflspec_v1_t_summary__missing_row = TRUE, tpl_tflspec_v1_t_summary__total = FALSE)
    expect_null(args()$missing_row)
    # missing_row's (none), then the card drawn again says the switch off
    session$setInputs(tpl_tflspec_v1_t_summary__missing_row__none = TRUE)
    expect_s3_class(args()$missing_row, "tfl_unset")
    session$setInputs(tpl_tflspec_v1_t_summary__missing_row = FALSE)
    expect_s3_class(args()$missing_row, "tfl_unset")
    # total's (none): missing_row, drawn again, is still (none)
    session$setInputs(tpl_tflspec_v1_t_summary__total__none = TRUE)
    session$setInputs(tpl_tflspec_v1_t_summary__total = FALSE, tpl_tflspec_v1_t_summary__missing_row = FALSE)
    expect_s3_class(args()$missing_row, "tfl_unset")
    expect_s3_class(args()$total, "tfl_unset")
    # moved by hand: on, then off, are values
    session$setInputs(tpl_tflspec_v1_t_summary__missing_row__none = FALSE, tpl_tflspec_v1_t_summary__missing_row = TRUE)
    expect_true(isTRUE(args()$missing_row %||% TRUE))
    session$setInputs(tpl_tflspec_v1_t_summary__missing_row = FALSE)
    expect_identical(args()$missing_row, FALSE)
  }))
})

test_that("a template param whose default is unset shows (none), one per widget type", {
  skip_on_cran()
  orig <- .tpl_params
  prm <- .unset_prm(orig("tflspec_v1/l_records"))
  local_mocked_bindings(.tpl_params = function(name) prm, .package = "tflplanner")
  s <- .unset_study()
  shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    session$setInputs(target = "L-TPL", nav = "make", step = "content", content_nav = "content")
    h <- tpl_cards_html(output, "tpl_card_lf")
    # a select: "(none)" first and selected, the blank "(default)" no longer,
    # and the same button as every field (one way to choose it)
    sel <- .select_of(h, "tpl_tflspec_v1_l_records__by_break")
    expect_match(sel, '<option value="(none)" selected>(none)</option>', fixed = TRUE)
    expect_false(grepl('<option value="" selected', sel, fixed = TRUE))
    expect_match(h, "tplNone(&#39;tpl_tflspec_v1_l_records__by_break&#39;, this)", fixed = TRUE)
    # a selectize with several: the same
    expect_match(.select_of(h, "tpl_tflspec_v1_l_records__by"), '<option value="(none)" selected>(none)</option>', fixed = TRUE)
    # a text: "(none)" as its value, and the button
    expect_match(.tag_of(h, "tpl_tflspec_v1_l_records__txtx", "input"), 'value="(none)"', fixed = TRUE)
    expect_match(h, "tplNone(&#39;tpl_tflspec_v1_l_records__txtx&#39;, this)", fixed = TRUE)
    # a number: the text "(none)" (a number input cannot hold it)
    num <- .tag_of(h, "tpl_tflspec_v1_l_records__numx", "input")
    expect_match(num, 'value="(none)"', fixed = TRUE)
    expect_match(num, 'type="text"', fixed = TRUE)
    # a flag: off, with the note
    expect_false(grepl("checked", .tag_of(h, "tpl_tflspec_v1_l_records__flagx", "input"), fixed = TRUE))
    expect_match(h, "none-note none-on", fixed = TRUE)
    # a text with a default of its value: its value, and the button still offered
    expect_match(.tag_of(h, "tpl_tflspec_v1_l_records__txty", "input"), 'value="keep"', fixed = TRUE)
    expect_match(h, "tplNone(&#39;tpl_tflspec_v1_l_records__txty&#39;, this)", fixed = TRUE)
  })
})

test_that("choosing (none) writes tfl_unset into template.args; another value or clearing replaces it", {
  skip_on_cran()
  # (each value here is typed by hand, one after another: none is an old
  # card's say-back, which testServer never sends -- .tpl_stale_say() held
  # back the clearing when it came within its window, on a quick machine)
  withr::local_options(tflplanner.tpl_stale_window = 0)
  s <- .unset_study()
  shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    session$setInputs(target = "L-TPL", nav = "make", step = "content", content_nav = "content")
    # a select (by_break: default "page")
    expect_match(.select_of(tpl_cards_html(output, "tpl_card_lf"), "tpl_tflspec_v1_l_records__by_break"), 'value="page" selected', fixed = TRUE)
    session$setInputs(tpl_tflspec_v1_l_records__by_break = "(none)")
    expect_s3_class(.tpl_of(rv$p, "L-TPL")$args$by_break, "tfl_unset")
    expect_match(.select_of(tpl_cards_html(output, "tpl_card_lf"), "tpl_tflspec_v1_l_records__by_break"),
                 '<option value="(none)" selected>(none)</option>', fixed = TRUE)
    # a text (by_heading: no default)
    session$setInputs(tpl_tflspec_v1_l_records__by_heading = "(none)")
    expect_s3_class(.tpl_of(rv$p, "L-TPL")$args$by_heading, "tfl_unset")
    # another value is written as it is
    session$setInputs(tpl_tflspec_v1_l_records__by_break = "block")
    expect_identical(.tpl_of(rv$p, "L-TPL")$args$by_break, "block")
    session$setInputs(tpl_tflspec_v1_l_records__by_heading = "Heading {by}")
    expect_identical(.tpl_of(rv$p, "L-TPL")$args$by_heading, "Heading {by}")
    # cleared: the argument is taken out, the template's default applies again
    session$setInputs(tpl_tflspec_v1_l_records__by_heading = "(none)")
    session$setInputs(tpl_tflspec_v1_l_records__by_heading = "")
    expect_false("by_heading" %in% names(.tpl_of(rv$p, "L-TPL")$args))
    session$setInputs(tpl_tflspec_v1_l_records__by_break = "(none)")
    session$setInputs(tpl_tflspec_v1_l_records__by_break = "")
    expect_false("by_break" %in% names(.tpl_of(rv$p, "L-TPL")$args))
  })
})

test_that("a template argument that is unset is passed as !unset, and kept so in the SPEC YAML", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output("T-TPL", "table", label = "Demographics",
                           template = list(name = "tflspec_v1/t_summary",
                                         args = list(by = "TRT01A", continuous = "AGE",
                                                     categorical = "SEX", total_label = U()))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "Demographics", population = "SAF")
  expect_s3_class(.tpl_of(s$planner, "T-TPL")$args$total_label, "tfl_unset")
  # the SPEC YAML keeps it
  s <- suppressMessages(save_study(s, home = home))
  y <- readLines(file.path(s$path, "spec", "outputs", "T-TPL.yml"), warn = FALSE)
  expect_true(any(grepl("total_label: !unset", y, fixed = TRUE)))
  # the program is written from it, with no tflspec call
  code <- paste(program_code(s$planner, "T-TPL"), collapse = "\n")
  expect_match(code, "plan_cells(", fixed = TRUE)
  expect_no_match(code, "tflspec::", fixed = TRUE)
})

test_that("a flag's (none) button is its own input; the switch turned on is a value", {
  skip_on_cran()
  orig <- .tpl_params
  prm <- .unset_prm(orig("tflspec_v1/l_records"))
  prm$flagx$default <- FALSE
  local_mocked_bindings(.tpl_params = function(name) prm, .package = "tflplanner")
  s <- .unset_study()
  shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    session$setInputs(target = "L-TPL", nav = "make", step = "content", content_nav = "content")
    expect_false(grepl("none-note none-on", tpl_cards_html(output, "tpl_card_lf"), fixed = TRUE))
    session$setInputs(tpl_tflspec_v1_l_records__flagx__none = TRUE)
    expect_s3_class(.tpl_of(rv$p, "L-TPL")$args$flagx, "tfl_unset")
    expect_match(tpl_cards_html(output, "tpl_card_lf"), "none-note none-on", fixed = TRUE)
    session$setInputs(tpl_tflspec_v1_l_records__flagx__none = FALSE, tpl_tflspec_v1_l_records__flagx = TRUE)
    expect_identical(.tpl_of(rv$p, "L-TPL")$args$flagx, TRUE)
  })
})

test_that("the dialog: an optional argument offers (none), a required one does not", {
  skip_on_cran()
  orig <- .tpl_params
  prm <- .unset_prm(orig("tflspec_v1/l_records"))
  local_mocked_bindings(.tpl_params = function(name) prm, .package = "tflplanner")
  local_home()
  new_study("U1")
  shiny::testServer(server_for("U1"), {
    session$setInputs(add = 1, modal_type = "listing", modal_how = "template", modal_tpl_listing = "tflspec_v1/l_records",
                      modal_id = "L-AE", modal_desc = "AEs")
    # (the required ones, data and columns, are drawn with the dialog, apart from the others below:
    # a required field has no (none), as the wrapper's own test shows)
    # the others: the item and the button
    more <- as.character(output$tpl_modal_more$html)
    expect_match(.select_of(more, "mtpl_tflspec_v1_l_records__by_break"), '<option value="(none)" selected>(none)</option>', fixed = TRUE)
    expect_match(more, "tplNone(&#39;mtpl_tflspec_v1_l_records__txtx&#39;, this)", fixed = TRUE)
    expect_match(more, "tplNone(&#39;mtpl_tflspec_v1_l_records__flagx&#39;, this)", fixed = TRUE)
    expect_false(grepl("mtpl_tflspec_v1_l_records__from", more, fixed = TRUE))
    expect_false(grepl("mtpl_tflspec_v1_l_records__columns", more, fixed = TRUE))
    # chosen in the dialog: written as !unset where the start was a value; a start that is unset is no change
    session$setInputs(mtpl_tflspec_v1_l_records__from = "ADAE", mtpl_tflspec_v1_l_records__columns = "USUBJID | Subject",
                      mtpl_tflspec_v1_l_records__txty = "(none)", mtpl_tflspec_v1_l_records__txtx = "(none)",
                      mtpl_tflspec_v1_l_records__flagx__none = TRUE)
    session$setInputs(add_ok = 1)
    args <- .tpl_of(session$userData$rv$p, "L-AE")$args
    expect_s3_class(args$txty, "tfl_unset")
    expect_false("txtx" %in% names(args))
    expect_false("flagx" %in% names(args))
  })
})

test_that("(none) text is read as unset on an optional argument only; among items it is not one", {
  opt <- list(name = "x", default = "a", required = FALSE)
  req <- list(name = "x", default = NULL, required = TRUE)
  expect_s3_class(.tpl_value("(none)", "text", opt), "tfl_unset")
  expect_s3_class(.tpl_value(" (none) ", "number", opt), "tfl_unset")
  expect_s3_class(.tpl_value("(none)", "choice", opt), "tfl_unset")
  expect_s3_class(.tpl_value("(none)", "flag", opt), "tfl_unset")
  expect_s3_class(.tpl_value("(none)", "list", opt), "tfl_unset")
  expect_s3_class(.tpl_value("(none)", "vars", opt), "tfl_unset")
  expect_identical(.tpl_value(c("(none)", "AGE"), "vars", opt), "AGE")
  expect_identical(.tpl_value("(none)", "text", req), "(none)")
  # an unset is never "the default itself" or "the same as" a value
  expect_s3_class(.tpl_set_arg(list(), opt, U())$x, "tfl_unset")
  expect_null(.tpl_set_arg(list(x = U()), opt, "a")$x)
  expect_identical(.tpl_set_arg(list(), list(name = "x", default = "", required = FALSE), "z")$x, "z")
  expect_s3_class(.tpl_set_arg(list(), list(name = "x", default = "", required = FALSE), U())$x, "tfl_unset")
  expect_identical(.same_unset(U(), U()), TRUE)
  expect_identical(.same_unset(U(), ""), FALSE)
  expect_true(is.na(.same_unset("a", "a")))
  expect_identical(.tpl_show(U()), "(none)")
})

test_that("fields without an unset render as before; a required one has no (none)", {
  prm_opt <- list(name = "x", default = NULL, required = FALSE)
  prm_req <- list(name = "x", default = NULL, required = TRUE)
  widgets <- list(
    text = shiny::textInput("w", "W", value = "abc"),
    number = shiny::numericInput("w", "W", value = 3),
    flag = bslib::input_switch("w", "W", value = TRUE),
    choice = shiny::selectInput("w", "W", c("", "a", "b"), selected = "a"),
    vars = shiny::selectizeInput("w", "W", c("A", "B"), selected = "A", multiple = TRUE),
    list = shiny::textAreaInput("w", "W", value = "a | b"))
  for (ty in names(widgets)) {
    w <- widgets[[ty]]
    base <- as.character(w)
    # (required: the field as it was, to the byte)
    expect_identical(as.character(.tpl_none_wrap(w, "w", ty, prm_req, FALSE)), base, info = ty)
    # (optional: the same field, with the item / the button added)
    r <- .tpl_none_wrap(w, "w", ty, prm_opt, FALSE)
    h <- as.character(r)
    expect_match(h, "(none)", fixed = TRUE, info = ty)
    if (ty %in% c("text", "number", "list")) {
      expect_identical(as.character(r[[1L]]), base, info = ty)
    } else if (identical(ty, "flag")) {
      expect_identical(sub(" tpl-flag-field", "", as.character(r[[1L]]), fixed = TRUE), base)
    } else {
      # (a select: the button only; no item while it has a value)
      expect_false(grepl('<option value="(none)"', h, fixed = TRUE), info = ty)
      expect_identical(sub(" tpl-none-sel", "", as.character(r[[1L]]), fixed = TRUE), base, info = ty)
    }
  }
  # (the columns field has its own table: none)
  expect_identical(.tpl_none_wrap(widgets$text, "w", "columns", prm_opt, FALSE), widgets$text)
  # (tflspec's `unset`: "stop" cannot be left unset, so no (none); "omit", "step_off" and NA offer it)
  for (ty in c("text", "choice")) {
    w <- widgets[[ty]]
    stop_prm <- c(prm_opt, list(unset = "stop"))
    expect_identical(as.character(.tpl_none_wrap(w, "w", ty, stop_prm, FALSE)), as.character(w), info = ty)
    for (u in list("omit", "step_off", NA_character_)) {
      expect_match(as.character(.tpl_none_wrap(w, "w", ty, c(prm_opt, list(unset = u)), FALSE)), "(none)",
                   fixed = TRUE, info = paste(ty, u))
    }
  }
})

test_that("a template's defs: (none) only where !unset is allowed (not unset: stop, not required)", {
  # (tflspec's tfl_arg_defs() as f_km's `param` gives it: optional, but
  # `unset: stop`; tflspec gives every required argument "stop" too)
  defs <- data.frame(name = c("param", "by", "note"), step = "call", input = "text",
                     type = "string", required = c(FALSE, TRUE, FALSE),
                     unset = c("stop", "stop", "omit"))
  prm <- .tpl_params_from_defs(defs)
  expect_identical(prm$param$unset, "stop")
  expect_identical(prm$note$unset, "omit")
  w <- shiny::textInput("w", "W", value = "abc")
  base <- as.character(w)
  # (an `unset: stop` argument and a required one: the field as it was, no (none))
  for (n in c("param", "by")) {
    expect_false(.tpl_none_ok(prm[[n]]), info = n)
    expect_identical(as.character(.tpl_none_wrap(w, "w", "text", prm[[n]], FALSE)), base, info = n)
    expect_identical(.tpl_value("(none)", "text", prm[[n]]), "(none)", info = n)
    expect_false(inherits(.tpl_field_arg("(none)", "text", prm[[n]]), "tfl_unset"), info = n)
  }
  # (an optional argument with no `unset: stop`: (none) kept, and read back as !unset)
  expect_true(.tpl_none_ok(prm$note))
  expect_match(as.character(.tpl_none_wrap(w, "w", "text", prm$note, FALSE)), "(none)", fixed = TRUE)
  expect_s3_class(.tpl_value("(none)", "text", prm$note), "tfl_unset")
  # (a tflspec whose defs do not say `unset`: the optional ones keep (none), a required one has none)
  prm0 <- .tpl_params_from_defs(defs[setdiff(names(defs), "unset")])
  expect_null(prm0$param$unset)
  expect_true(.tpl_none_ok(prm0$param))
  expect_true(.tpl_none_ok(prm0$note))
  expect_false(.tpl_none_ok(prm0$by))
  expect_true(.tpl_none_ok(list(name = "x", unset = NA_character_)))
})

test_that("a code SPEC card: !unset shows (none), is chosen, kept in the SPEC YAML and out of the program", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  id <- "T-14-1-2"
  it0 <- Filter(function(i) i$fn == "plan_blanks", builder_items(s$planner, id))[[1L]]
  # the card before: the argument a value of the study standard, no (none) chosen
  h0 <- as.character(.plan_form_body("c1", "plan_blanks", it0))
  expect_false(grepl("rp-field-none", h0, fixed = TRUE))
  expect_match(h0, 'id="c1__first__none"', fixed = TRUE)
  # chosen on the card: its fields read back as unset
  r <- builder_card_read(list(c1__first__none = TRUE, c1__last = TRUE), "c1", .plan_form_schema("plan_blanks"),
                         args = c("first", "last"), logical_false = TRUE)
  expect_s3_class(r$first, "tfl_unset")
  expect_true(r$last)
  args <- c(it0$args[c("where", "last", "counted")], list(first = r$first))
  s$planner <- .builder_item_write(s$planner, id, "plan_blanks", args, 1L)
  it1 <- Filter(function(i) i$fn == "plan_blanks", builder_items(s$planner, id))[[1L]]
  expect_s3_class(it1$args$first, "tfl_unset")
  h1 <- as.character(.plan_form_body("c1", "plan_blanks", it1))
  expect_match(h1, 'class="rp-field rp-field-logical rp-field-none rp-has-value" data-arg="first"', fixed = TRUE)
  expect_match(h1, '<div class="rp-none-show">(none)</div>', fixed = TRUE)
  expect_match(h1, 'id="c1__first__none" class="rp-isnone" data-init="1" checked', fixed = TRUE)
  # the SPEC YAML keeps it, and a fresh open shows it again
  s <- suppressMessages(save_study(s, home = home))
  y <- readLines(file.path(s$path, "spec", "outputs", paste0(id, ".yml")), warn = FALSE)
  expect_true(any(grepl("first: !unset", y, fixed = TRUE)))
  s2 <- suppressMessages(open_study(basename(s$path), home = home))
  it2 <- Filter(function(i) i$fn == "plan_blanks", builder_items(s2$planner, id))[[1L]]
  expect_s3_class(it2$args$first, "tfl_unset")
  expect_match(as.character(.plan_form_body("c1", "plan_blanks", it2)), "rp-field-none", fixed = TRUE)
  # the program leaves it out
  code <- paste(program_code(s2$planner, id), collapse = "\n")
  expect_match(code, "plan_blanks(where", fixed = TRUE)
  expect_false(grepl("first =", code, fixed = TRUE))
  # (none) taken off: the argument is the study standard's again
  s2$planner <- .builder_item_write(s2$planner, id, "plan_blanks", it0$args[c("where", "last", "counted")], 1L)
  it3 <- Filter(function(i) i$fn == "plan_blanks", builder_items(s2$planner, id))[[1L]]
  expect_false(.is_unset(it3$args$first))
})

test_that("a code SPEC card's required argument has no (none); one kind after another has the same toggle", {
  req <- as.character(arg_field("c", "x", "string", required = TRUE))
  expect_false(grepl("rp-none|rp-isnone|\\(none\\)", req))
  opt <- as.character(arg_field("c", "x", "string", value = "a"))
  expect_match(opt, 'id="c__x__none" class="rp-isnone"', fixed = TRUE)
  expect_false(grepl("rp-field-none", opt, fixed = TRUE))
  for (ty in c("string", "number", "logical", "column", "enum[a|b]", "list<column>", "r")) {
    h <- as.character(arg_field("c", "x", ty, value = U(), choices = c("a", "b")))
    expect_match(h, "rp-field-none", fixed = TRUE, info = ty)
    expect_match(h, 'class="rp-isnone" data-init="1" checked', fixed = TRUE, info = ty)
  }
  # read back
  sch <- list(args = list(x = list(type = "string")), formals = "x")
  expect_s3_class(builder_card_read(list(c__x__none = TRUE, c__x = "a"), "c", sch)$x, "tfl_unset")
  expect_identical(builder_card_read(list(c__x__none = FALSE, c__x = "a"), "c", sch)$x, "a")
})

test_that("a special card's other arguments: the (none) toggle is written as !unset", {
  skip_on_cran()
  # read back: the toggle alone (its field not there) is seen, and is an unset, not "the default"
  r <- .special_read(list(c__show_keys__none = TRUE), "c", "table_plan")
  expect_s3_class(r$set$show_keys, "tfl_unset")
  expect_false("show_keys" %in% r$unset)
  r2 <- .special_read(list(c__show_keys__none = TRUE, c__show_keys = "AGE"), "c", "table_plan")
  expect_s3_class(r2$set$show_keys, "tfl_unset")
  # toggled off and emptied: taken out again
  r3 <- .special_read(list(c__show_keys__none = FALSE, c__show_keys = NULL), "c", "table_plan")
  expect_identical(r3$unset, "show_keys")
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  id <- "T-14-1-2"
  it0 <- Filter(function(i) i$fn == "table_plan", builder_items(s$planner, id))[[1L]]
  args <- .special_args_put(it0$args, r)
  expect_s3_class(args$show_keys, "tfl_unset")
  s$planner <- .builder_item_write(s$planner, id, "table_plan", args, 1L)
  it1 <- Filter(function(i) i$fn == "table_plan", builder_items(s$planner, id))[[1L]]
  expect_s3_class(it1$args$show_keys, "tfl_unset")
  # the card shows it, and the SPEC YAML keeps it
  expect_match(as.character(.special_more("c1", "table_plan", it1)),
               'class="rp-field rp-field-list rp-field-none', fixed = TRUE)
  s <- suppressMessages(save_study(s, home = home))
  y <- readLines(file.path(s$path, "spec", "outputs", paste0(id, ".yml")), warn = FALSE)
  expect_true(any(grepl("show_keys: !unset", y, fixed = TRUE)))
  # (the program: tflspec drops an unset where it merges the item with the
  # study standard's; an item the standard does not have -- table_plan here
  # -- keeps it, and tflspec stops.  tflspec's follow-up, not checked here)
  # on the screen: the toggle goes through the form's observer, which tells
  # the item changed although its R text is the same (an unset is no argument)
  expect_identical(args_to_r("table_plan", args), args_to_r("table_plan", it0$args))
  expect_false(.args_same_r("table_plan", args, it0$args))
  expect_true(.args_same_r("table_plan", args, args))
  local_home()
  suppressMessages(sample_study_copy())
  shiny::testServer(server_for("SAMPLE-01"), {
    session$setInputs(target = id, nav = "make", step = "content", content_nav = "content",
                      table_nav = "builder")
    # (the ARD the builder reads: made by the preview, as in test-builder-cards.R)
    session$setInputs(b_preview = 1)
    session$elapse(2000)
    # (the form drawn: its fields are read from then on; show_keys is in
    # its card's "More settings", drawn when the fold opens -- #1203 G2)
    folds <- session$userData$bform$folds
    more <- vapply(ls(folds), function(k) as.character(shiny::tagList(folds[[k]]())), "")
    expect_true(any(grepl("show_keys__none", more, fixed = TRUE)))
    session$elapse(2000)
    rv <- session$userData$rv
    n <- session$userData$bform$n
    expect_false(session$userData$dirty())
    do.call(session$setInputs, stats::setNames(list(TRUE), paste0("b", n, "_card_table_plan__show_keys__none")))
    session$elapse(2000)
    it <- Filter(function(i) i$fn == "table_plan", builder_items(rv$p, id))[[1L]]
    expect_s3_class(it$args$show_keys, "tfl_unset")
    expect_true(session$userData$dirty())
  })
})

test_that("(none) is shown in the screen's language and read back in either", {
  ja <- function(x) tr(x, "ja")
  w <- tr("(none)", "ja")
  expect_false(identical(w, "(none)"))
  expect_true(all(c("(none)", w) %in% .none_texts()))
  opt <- list(name = "x", default = "a", required = FALSE)
  # read: either word, alone or among items; not on a required argument
  for (v in c("(none)", w, paste0(" ", w, " "))) {
    expect_s3_class(.tpl_value(v, "text", opt), "tfl_unset")
    expect_s3_class(.tpl_value(v, "number", opt), "tfl_unset")
    expect_true(.is_none_text(v))
  }
  expect_identical(.tpl_value(c(w, "AGE"), "vars", opt), "AGE")
  expect_identical(.tpl_value(w, "text", list(name = "x", required = TRUE)), w)
  expect_s3_class(.pgs_value(w, "text"), "tfl_unset")
  # shown: the field's value, the button, the flag's note; a select's item, the same word
  h <- as.character(.tpl_none_wrap(shiny::textInput("w", "W"), "w", "text", opt, TRUE, ja))
  expect_match(h, sprintf('value="%s"', w), fixed = TRUE)
  expect_match(h, sprintf('this)">%s</button>', w), fixed = TRUE)
  expect_false(grepl(">(none)<", h, fixed = TRUE))
  f <- as.character(.tpl_none_wrap(bslib::input_switch("w", "W"), "w", "flag", opt, TRUE, ja))
  expect_match(f, sprintf('<span class="none-note none-on">%s</span>', w), fixed = TRUE)
  s <- as.character(.tpl_none_wrap(shiny::selectInput("w", "W", c("set", "none")), "w", "choice", opt, TRUE, ja))
  expect_match(s, sprintf('<option value="(none)" selected>%s</option>', w), fixed = TRUE)
  expect_match(s, '<option value="none">none</option>', fixed = TRUE)
  # the code SPEC card's toggle says the same word
  expect_match(as.character(arg_field("c", "x", "string", value = U(), lang = "ja")),
               sprintf("<span>%s</span>", w), fixed = TRUE)
  # (the button is hidden while a flag's note says (none))
  expect_match(.none_css, ".none-row:has(.none-note.none-on) > .none-btn { display: none; }", fixed = TRUE)
})

test_that("a whole number typed into a count's field is an integer", {
  cnt <- list(name = "max_rows", default = U(), required = FALSE)
  expect_identical(.tpl_value("25", "number", cnt), 25L)
  expect_identical(.tpl_value("2.5", "number", cnt), 2.5)
  expect_identical(.tpl_value("2", "number", list(name = "legend_median_digits", default = 1L)), 2L)
  expect_identical(.tpl_value("25", "number", list(name = "per", default = 100)), 25)
  expect_identical(.tpl_value(3, "number", list(name = "conf_level", default = 0.95)), 3)
})

test_that("the review reads a page value's (none), in either language, as no value", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  p <- .pgs_set_arg(s$planner, "T-14-3-1", "rtf_page", "margin_top_in", U())
  pg <- p$sheets$page
  expect_identical(pg$margin_top_in[pg$output_id %in% "T-14-3-1"], "(none)")
  bad <- function(r) r$message[grepl("must be a number", r$message, fixed = TRUE)]
  expect_length(bad(review_problems(p)), 0L)
  # (the word as typed on a Japanese screen)
  p$sheets$page$margin_top_in[p$sheets$page$output_id %in% "T-14-3-1"] <- tr("(none)", "ja")
  expect_length(bad(review_problems(p)), 0L)
  # a value that is no number is still said
  p$sheets$page$margin_top_in[p$sheets$page$output_id %in% "T-14-3-1"] <- "wide"
  expect_length(bad(review_problems(p)), 1L)
})

test_that("a token's text typed as (none), in either language, is the token left out", {
  expect_s3_class(.pgs_token_value("(none)"), "tfl_unset")
  expect_s3_class(.pgs_token_value(paste0(" ", tr("(none)", "ja"), " ")), "tfl_unset")
  expect_identical(.pgs_token_value(" Data cut-off 2026 "), "Data cut-off 2026")
  expect_identical(.pgs_token_value(NULL), "")
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  p <- .pgs_set_token(s$planner, "T-14-3-1", "CUTOFF", .pgs_token_value(tr("(none)", "ja")))
  expect_s3_class(p$spec$outputs[["T-14-3-1"]]$tokens$CUTOFF, "tfl_unset")
})

test_that("a switch moved by hand off its (none) is an edit, never an old card's say-back", {
  # (moved by hand: its __none input FALSE; the report's value the (none))
  expect_true(.tpl_flag_moved_off_none("flag", tflspec::tfl_unset(), FALSE))
  # (drawn off for its (none), never moved: no)
  expect_false(.tpl_flag_moved_off_none("flag", tflspec::tfl_unset(), NULL))
  expect_false(.tpl_flag_moved_off_none("flag", tflspec::tfl_unset(), TRUE))
  # (a value, not the (none); another type)
  expect_false(.tpl_flag_moved_off_none("flag", TRUE, FALSE))
  expect_false(.tpl_flag_moved_off_none("text", tflspec::tfl_unset(), FALSE))
})
