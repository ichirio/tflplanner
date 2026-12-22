# The one field dispatcher draws every card field as before (step 1 of
# s1-tools one-dispatcher-plan-2026-11-25.md: no visible change).  A walk,
# not cases: every argument of every function in tflspec's schema, drawn
# by arg_field() -- now the card surface of field_ui() (R/field_ui.R) --
# and by .legacy_arg_field(), the verbatim copy of arg_field() before the
# move (helper-legacy-fields.R), with the arguments a card gives
# (.spec_field()).  The two HTML strings must be the same.  Values: none,
# "(none)" where the argument may be left out, R, a list of two texts and
# the values field_samples() (helper-card-fields.R) gives its kind; English
# for all, Japanese for a few functions; a field with every frame mark
# (required, badge, nav, help link, the card's sources); a field inside a
# call's small form (nested).

# the functions of the schema
.dispatch_fns <- local({
  sch <- tryCatch(tflspec::tfl_schema(), error = function(e) NULL)
  sort(names(sch))
})
# the columns a card offers, and what it knows for the choice words
.dispatch_cols <- c("row_label", ".values", "AGE", "SEX", "RACE", "TRT01A")
.dispatch_sources <- list(
  vars = c("AGE", "SEX", "RACE", "TRT01A"), levels = c("Placebo", "Drug A"),
  codelist = c("C1", "C2"), columns = c("COL1", "COL2"), populations = c("SAF", "ITT"),
  objects = list(data = c("adsl", "adae"), ard = c("ard_1")), study_data = c("ADSL", "ADAE"),
  tokens = c("{n}", "{p}"), stats = c("n", "mean", "sd"),
  styles = c("default"))
# the functions drawn in Japanese too
.dispatch_ja <- c("plan_style", "plan_filter", "plan_columns", "plan_titles", "normalize_ard",
                  "rtf_border")

# a field's HTML (an error: its message -- both must fail alike); an id
# drawn at random by a widget, if any, made the same in both
.dispatch_html <- function(f, args) {
  h <- tryCatch(as.character(htmltools::doRenderTags(do.call(f, args))),
                error = function(e) paste("<error>", conditionMessage(e)))
  .dispatch_r_switch_as_before(gsub("(bslib-[a-z]+-)[0-9]+", "\\1N", h))
}

# The R switch's frame changed on purpose after the GUI review of #855 (its
# rule, R/field_ui.R .r_carry(): the field's data-carry, data-r-fns,
# data-r-inner and data-r-num; the switch's tooltip and notes; the R box's placeholder): left
# out of both, so that the rest is still compared with the copy
.dispatch_r_switch_as_before <- function(h) {
  h <- gsub(' data-(carry|r-fns|r-inner|r-num)="[^"]*"', "", h)
  h <- gsub('<label class="rp-r-toggle"[^>]*>', '<label class="rp-r-toggle">', h)
  gsub('(rp-r-input" value="[^"]*") placeholder="[^"]*"', "\\1", h)
}

# a value in a failure's message
.dispatch_show <- function(v) paste(deparse(v, width.cutoff = 200L), collapse = " ")

# the values an argument is drawn with
.dispatch_values <- function(d, fn, a) {
  sm <- tryCatch(field_samples(d, fn, a), error = function(e) list())
  no_unset <- isTRUE(d$required) || identical(d$unset, "stop")
  c(list(NULL), if (!no_unset) list(tflspec::tfl_unset()), list(tflspec::tfl_r("toupper(x)")),
    list(list("Text A", "Text B")), sm)
}

# arg_field()'s arguments as a card gives them (.spec_field()); `help`:
# .arg_help()'s
.dispatch_args <- function(fn, a, d, v, help, lang = "en") {
  if (isTRUE(d$dots)) v <- .spec_dots_text(fn, a, v)
  cols <- if (.type_has_column(d$def_type %||% d$type) || identical(.def_input(d), "condition")) {
    .dispatch_cols
  }
  list(id = "c", arg = a, type = d$type, label = d$label, value = v, default = d$default,
       choices = cols, from = "own", help = help, lang = lang, def = d)
}

# the same HTML from both; `what` names the case
.dispatch_same <- function(args, what) {
  old <- .dispatch_html(.legacy_arg_field, args)
  new <- .dispatch_html(arg_field, args)
  expect_identical(new, old, info = what)
}

for (fn in .dispatch_fns) local({
  fn <- fn
  test_that(sprintf("%s(): every card field draws as before the dispatcher", fn), {
    skip_on_cran()
    defs <- tryCatch(spec_card_defs(fn), error = function(e) NULL)
    if (is.null(defs)) skip(sprintf("%s: no card definitions", fn))
    langs <- if (fn %in% .dispatch_ja) c("en", "ja") else "en"
    for (a in setdiff(defs$formals, .data_args)) {
      d <- defs$args[[a]]
      vs <- .dispatch_values(d, fn, a)
      help <- .arg_help(fn, a, defs, "en")
      for (lang in langs) {
        hl <- if (identical(lang, "en")) help else .arg_help(fn, a, defs, lang)
        for (v in vs) {
          .dispatch_same(.dispatch_args(fn, a, d, v, hl, lang),
                         sprintf("%s(%s = %s) [%s]", fn, a, .dispatch_show(v), lang))
        }
      }
      # (every mark of the frame, and the card's sources for the choice words)
      v1 <- vs[[length(vs)]]
      rich <- utils::modifyList(.dispatch_args(fn, a, d, v1, help),
                                list(required = TRUE, from = "defaults", own = "This table",
                                     nav = "A hint for the field.",
                                     help_link = shiny::tags$a(href = "#", "Help"),
                                     ctx = .dispatch_sources))
      .dispatch_same(rich, sprintf("%s(%s = %s) [frame marks, sources]", fn, a, .dispatch_show(v1)))
      # (inside a call's small form; the R switch said by the caller)
      for (r_ok in list(NULL, TRUE, FALSE)) {
        nest <- c(.dispatch_args(fn, a, d, v1, help), list(nested = TRUE, r_ok = r_ok))
        .dispatch_same(nest, sprintf("%s(%s = %s) [nested, r_ok = %s]", fn, a, .dispatch_show(v1),
                                     .dispatch_show(r_ok)))
      }
    }
    succeed()
  })
})

test_that("the fields of a call's small form draw as before the dispatcher (nested)", {
  skip_on_cran()
  # (the functions a call<fn> type names, as .field_call() draws them:
  # each argument nested, its help the schema's)
  types <- unlist(lapply(.dispatch_fns, function(fn) {
    lapply(.schema_of(fn)$args, function(x) x$type)
  }))
  call_fns <- unique(unlist(lapply(types, .type_call_fn)))
  expect_true("rtf_border" %in% call_fns)
  for (cf in call_fns) {
    ent <- .schema_of(cf)
    if (is.null(ent)) next
    for (a in names(ent$args)) {
      d <- ent$args[[a]]
      for (v in .dispatch_values(d, cf, a)) {
        for (lang in c("en", "ja")) {
          args <- list(id = "c__border", arg = a, type = d$type, label = d$label, value = v,
                       default = d$default, help = .schema_help(cf, a), lang = lang, nested = TRUE,
                       def = d)
          .dispatch_same(args, sprintf("%s(%s = %s) [nested, %s]", cf, a, .dispatch_show(v), lang))
        }
      }
    }
  }
  # (a call<rtf_border> field with a call as its value: its small form, or
  # its R while rtf_border() has no main argument)
  b <- tflspec::tfl_call("rtf_border", list(top = "single", all = TRUE))
  for (ty in c("call<rtf_border>", "string|call<rtf_border>|r")) {
    args <- list(id = "c", arg = "border", type = ty, value = b, def = list(type = ty, input = "text"))
    .dispatch_same(args, sprintf("border (%s) = rtf_border(...)", ty))
  }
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
  # the template's argument rows carry the class, Revert on the label's line
  src <- paste(deparse(.srv_add_report), collapse = " ")
  expect_match(src, "rp-tpl-arg-row", fixed = TRUE)
  expect_match(src, "rp-tpl-revert", fixed = TRUE)
  expect_false(grepl("btn-outline-secondary mt-4", src, fixed = TRUE))
})
test_that("a template argument's (none), Revert and marks are on its label's line, for every kind of field (#1234)", {
  head <- function() shiny::span(class = "rp-tpl-arg-head", shiny::span("Lab"),
                                 shiny::span(class = "rp-tpl-arg-marks", .tpl_from_badge("Default", "default", "The function's default")))
  prm <- list(name = "x", required = FALSE)
  back <- shiny::tags$button(class = "rp-tpl-revert", "Revert")
  kinds <- list(
    text = shiny::textInput("x", head()),
    lines = shiny::textAreaInput("x", head()),
    flag = shiny::checkboxInput("x", head()),
    pick = shiny::selectInput("x", head(), c("a", "b")))
  for (k in names(kinds)) {
    w <- .tpl_none_wrap(kinds[[k]], "x", k, prm, none = FALSE)
    h <- as.character(htmltools::doRenderTags(.tpl_arg_marks_line(w, back)))
    from <- regexpr('class="rp-tpl-arg-marks"', h, fixed = TRUE)
    to <- regexpr("</label>", h, fixed = TRUE)
    expect_true(from > 0 && to > from, info = k)
    # (the label's line holds the marks and Revert, and (none) when the field has one)
    marks <- substr(h, from, to)
    expect_match(marks, "rp-tpl-revert", fixed = TRUE, info = k)
    if (grepl("none-btn", h, fixed = TRUE)) expect_match(marks, "none-btn", fixed = TRUE, info = k)
    # (nothing of them after the label: under it is the control alone)
    after <- substring(h, regexpr("</label>", h, fixed = TRUE))
    expect_false(grepl("none-row|rp-tpl-revert", after), info = k)
  }
  # (where the value is from: one short badge, its words in the title)
  b <- as.character(.tpl_from_badge("Default", "default", "The function's default"))
  expect_match(b, ">Default</span>", fixed = TRUE)
  expect_match(b, "title=\"The function&#39;s default\"", fixed = TRUE)
  # (one line: the label cut, the marks never wrapped)
  css <- gsub("[[:space:]]+", " ", .builder_cards_css)
  expect_match(css, ".rp-tpl-arg-marks { margin-left: auto; display: inline-flex; align-items: center; gap: .3rem; flex: 0 0 auto; white-space: nowrap; }", fixed = TRUE)
})
