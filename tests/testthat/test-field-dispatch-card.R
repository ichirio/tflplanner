# Every argument of every function in tflspec's schema draws as a card's
# field (arg_field(), the card surface of field_ui(), R/field_ui.R), alone
# and inside a call's small form.  One value each: that each kind of value
# is shown, read back and saved is test-card-all-fields.R.

test_that("every argument of every function draws as a card's field, and nested", {
  skip_on_cran()
  fns <- sort(names(tflspec::tfl_schema()))
  expect_gt(length(fns), 20L)
  n <- 0L
  failed <- character()
  for (fn in fns) {
    defs <- tryCatch(spec_card_defs(fn), error = function(e) NULL)
    for (a in setdiff(defs$formals, .data_args)) {
      d <- defs$args[[a]]
      v <- utils::head(tryCatch(field_samples(d, fn, a), error = function(e) list()), 1L)
      for (nested in c(FALSE, TRUE)) {
        n <- n + 1L
        h <- tryCatch(
          as.character(htmltools::doRenderTags(arg_field(
            "c", a, d$type, label = d$label, value = if (length(v)) v[[1L]], default = d$default,
            help = .arg_help(fn, a, defs, "en"), def = d, nested = nested))),
          error = function(e) paste("<error>", conditionMessage(e)))
        if (startsWith(h, "<error>") || !grepl("rp-field", h, fixed = TRUE)) {
          failed <- c(failed, sprintf("%s(%s)%s: %s", fn, a, if (nested) " nested" else "", substr(h, 1L, 200L)))
        }
      }
    }
  }
  expect_gt(n, 200L)
  expect_identical(failed, character())
})

# each kind of field (field_kind()): the first argument of the generated
# cards that has it
.kind_cases <- function() {
  out <- list()
  for (fn in setdiff(.plan_form_fns, names(.special_covered))) {
    defs <- spec_card_defs(fn)
    for (a in setdiff(defs$formals, .data_args)) {
      k <- field_kind(defs$args[[a]])
      if (is.null(out[[k]])) out[[k]] <- list(fn = fn, arg = a, defs = defs)
    }
  }
  out
}

test_that("each kind of field: the value drawn, and the same value read back", {
  skip_on_cran()
  cases <- .kind_cases()
  expect_gt(length(cases), 7L)
  for (k in names(cases)) {
    e <- cases[[k]]
    d <- e$defs$args[[e$arg]]
    trip <- function(v) {
      it <- list(fn = e$fn, args = stats::setNames(list(v), e$arg))
      it$own_args <- it$args
      h <- as.character(htmltools::doRenderTags(spec_card(
        "c", e$fn, it, ctx = list(choices = c("row_label", ".values", "AGE", "SEX", "RACE", "TRT01A")),
        defs = e$defs, only = unique(c(e$arg, e$defs$visible)))))
      list(html = h, got = spec_card_args(spec_card_read(sent_inputs(h), "c", e$fn, defs = e$defs),
                                          it, e$fn, defs = e$defs)[[e$arg]])
    }
    say <- function(what) sprintf("%s, %s(%s): %s", k, e$fn, e$arg, what)
    sm <- field_samples(d, e$fn, e$arg)
    expect_gt(length(sm), 0L)
    for (v in sm) {
      x <- trip(v)
      expect_match(x$html, paste0("rp-field rp-field-", field_class(k)), fixed = TRUE, info = say("its class"))
      expect_identical(value_key(x$got), value_key(v), info = say("a value"))
    }
    # its R, and "(none)" where the argument may be left out
    r <- tflspec::tfl_r("toupper(x)")
    expect_identical(value_key(trip(r)$got), value_key(r), info = say("R"))
    if (!isTRUE(d$required) && !identical(d$unset, "stop")) {
      expect_true(.is_unset(trip(tflspec::tfl_unset())$got), info = say("(none)"))
    }
  }
})

test_that("a field's frame: required, where its value is from, the hint, the help link, Japanese", {
  draw <- function(...) {
    as.character(htmltools::doRenderTags(arg_field("c", "max_rows", "integer", label = "Rows", value = 3L, ...)))
  }
  plain <- draw()
  expect_no_match(plain, "rp-req", fixed = TRUE)
  h <- draw(required = TRUE, from = "defaults", own = "This table", nav = "A hint for the field.",
            help_link = shiny::tags$a(href = "#", "The help"))
  expect_match(h, "rp-field-required", fixed = TRUE)
  expect_match(h, "class=\"rp-req\"", fixed = TRUE)
  expect_match(h, "A hint for the field.", fixed = TRUE)
  expect_match(h, ">The help</a>", fixed = TRUE)
  # (a required field has no "(none)", nor has one in a call's small form)
  expect_match(plain, "c__max_rows__none", fixed = TRUE)
  expect_no_match(h, "c__max_rows__none", fixed = TRUE)
  expect_no_match(draw(nested = TRUE), "c__max_rows__none", fixed = TRUE)
  expect_match(draw(lang = "ja"), tr("(none)", "ja"), fixed = TRUE)
})

test_that("the dispatcher's card surface and its word", {
  # (field_look(): the kind arg_field() draws, the class it gives)
  d <- list(type = "list<column>", input = "pick", ordered = TRUE)
  expect_identical(field_look(d), "pick_many")
  h <- as.character(htmltools::doRenderTags(arg_field("c", "keep", d$type, def = d)))
  expect_match(h, "rp-field rp-field-list", fixed = TRUE)
  expect_match(h, "rp-ordered-hint", fixed = TRUE)
  # (a field's notes are small and grey under its control, not a line that
  # reads as the next field's heading)
  css <- .builder_cards_css
  expect_match(css, ".rp-field-hint { font-size: 11px; color: #6b7280;", fixed = TRUE)
  expect_identical(field_look(list(type = "string", input = "pick", choices = "populations")), "string")
  expect_identical(field_look(list(type = "map<column,r>", input = "table")), "table")
  expect_identical(field_look(NULL), "r")
  # (field_ui() with a field_ctx() is arg_field())
  fc <- field_ctx("card", type = "integer", default = 26L, label = "Rows")
  expect_identical(as.character(htmltools::doRenderTags(field_ui("c", "max_rows", NULL, 3L, fc))),
                   as.character(htmltools::doRenderTags(arg_field("c", "max_rows", "integer", label = "Rows",
                                                                  value = 3L, default = 26L))))
  # (the template surface, step 2: its look .tpl_type()'s, its field drawn
  # with no server -- plain values in its field_ctx(); the walk of every
  # template field is test-field-dispatch-template.R)
  prm <- list(name = "title", type = "text", default = "Table 1")
  fc <- field_ctx("template", label = "Title")
  expect_identical(field_look(prm, fc = fc), "text")
  h <- as.character(htmltools::doRenderTags(field_ui("tpl_x__title", "title", prm, NULL, fc)))
  expect_match(h, 'id="tpl_x__title"', fixed = TRUE)
  expect_match(h, 'value="Table 1"', fixed = TRUE)
  expect_match(h, "none-btn", fixed = TRUE)
})

test_that("every field of a card, a template's argument's too, is laid out by one rule (#1234)", {
  css <- gsub("[[:space:]]+", " ", .builder_cards_css)
  # the same space between fields, and the template's argument rows with them
  expect_match(css, ".rp-field, .rp-tpl-arg-row { margin: 0 0 .5rem; padding: 0;", fixed = TRUE)
  # the folded fields are not indented
  expect_match(css, ".rp-more-body { padding-left: 0;", fixed = TRUE)
  # a select as wide as a text box, in a card and in the template's card
  expect_match(css, ".rp-field-row > .rp-form-input .selectize-control,", fixed = TRUE)
  expect_match(css, ".rp-tpl-arg-row .selectize-control, .rp-tpl-arg-row .form-control, .rp-tpl-arg-row .form-select { width: 100% !important;", fixed = TRUE)
  # the switches in two columns: R on the right edge, (none) just left of it
  expect_match(css, ".rp-field-switches { display: grid; grid-template-columns: auto 1.6rem;", fixed = TRUE)
  expect_match(css, ".rp-field-switches > .rp-r-toggle { grid-column: 2; }", fixed = TRUE)
  # one label size, one control size for both
  expect_match(css, ".rp-field-label, .rp-tpl-arg-row .control-label, .rp-tpl-arg-row .form-label {", fixed = TRUE)
  expect_match(css, ".rp-tpl-arg-row .form-control, .rp-tpl-arg-row .form-select, .rp-tpl-arg-row .selectize-input { padding: 2px 6px;", fixed = TRUE)
  # the template's argument rows carry the class; the value's badge takes it back (3-3-5)
  src <- paste(deparse(.srv_add_report), collapse = " ")
  expect_match(src, "rp-tpl-arg-row", fixed = TRUE)
  expect_match(src, ".badge_press", fixed = TRUE)
  expect_false(grepl("rp-tpl-revert", src, fixed = TRUE))
  expect_false(grepl("btn-outline-secondary mt-4", src, fixed = TRUE))
})
test_that("a template argument's (none) and marks are on its label's line, for every kind of field (#1234)", {
  head <- function() shiny::span(class = "rp-tpl-arg-head", shiny::span("Lab"),
                                 shiny::span(class = "rp-tpl-arg-marks", .tpl_from_badge("Default", "default", "The function's default")))
  prm <- list(name = "x", required = FALSE)
  kinds <- list(
    text = shiny::textInput("x", head()),
    lines = shiny::textAreaInput("x", head()),
    flag = shiny::checkboxInput("x", head()),
    pick = shiny::selectInput("x", head(), c("a", "b")))
  for (k in names(kinds)) {
    w <- .tpl_none_wrap(kinds[[k]], "x", k, prm, none = FALSE)
    h <- as.character(htmltools::doRenderTags(.tpl_arg_marks_line(w)))
    from <- regexpr('class="rp-tpl-arg-marks"', h, fixed = TRUE)
    to <- regexpr("</label>", h, fixed = TRUE)
    expect_true(from > 0 && to > from, info = k)
    # (the label's line holds the marks, and (none) when the field has one)
    marks <- substr(h, from, to)
    if (grepl("none-btn", h, fixed = TRUE)) expect_match(marks, "none-btn", fixed = TRUE, info = k)
    # (nothing of them after the label: under it is the control alone)
    after <- substring(h, regexpr("</label>", h, fixed = TRUE))
    expect_false(grepl("none-row|rp-tpl-badge", after), info = k)
  }
  # (a value set here: its badge is what takes it out)
  b <- as.character(.badge_press(.tpl_from_badge("This table", "own", "over the default"), identity, onclick = "x()"))
  expect_match(b, "^<button ")
  expect_match(b, "rp-badge-press", fixed = TRUE)
  expect_match(b, 'title="over the default \u2014 Press to take this value out', fixed = TRUE)
  expect_match(b, 'onclick="x()"', fixed = TRUE)
  # (where the value is from: one short badge, its words in the title)
  b <- as.character(.tpl_from_badge("Default", "default", "The function's default"))
  expect_match(b, ">Default</span>", fixed = TRUE)
  expect_match(b, "title=\"The function&#39;s default\"", fixed = TRUE)
  # (one line: the label cut, the marks never wrapped)
  css <- gsub("[[:space:]]+", " ", .builder_cards_css)
  expect_match(css, ".rp-tpl-arg-marks { margin-left: auto; display: inline-flex; align-items: center; gap: .3rem; flex: 0 0 auto; white-space: nowrap; }", fixed = TRUE)
})
