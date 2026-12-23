# Template SPEC reports (#440): the inputs of a template's arguments, and
# the builder's card rules

skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

test_that("an argument's input follows the type tflspec declares", {
  p <- function(...) utils::modifyList(list(name = "x", default = NULL, required = FALSE), list(...))
  expect_identical(.tpl_type(p(type = "vars", multiple = TRUE)), "vars")
  expect_identical(.tpl_type(p(type = "vars", multiple = FALSE)), "var")
  expect_identical(.tpl_type(p(type = "levels", of = "by")), "levels")
  expect_identical(.tpl_type(p(type = "flag")), "flag")
  expect_identical(.tpl_type(p(type = "text", multiple = TRUE)), "chips")
  expect_identical(.tpl_type(p(type = "choice", choices = c("a", "b"))), "choice")
  expect_identical(.tpl_type(p(type = "list", fields = c("name", "text"))), "list")
  # (a name is no look of its own: `population`, `data` -- the def's type
  # says it, canon 12-21)
  expect_identical(.tpl_type(p(name = "population", type = "text")), "text")
  expect_identical(.tpl_type(p(name = "data", type = "text")), "text")
  expect_identical(.tpl_type(p(name = "data", type = "pick")), "pick")
  # no type declared: guessed from the default
  expect_identical(.tpl_type(p(default = TRUE)), "flag")
  expect_identical(.tpl_type(p(default = 2)), "number")
})

test_that("a levels argument's variable is another argument's value, or a name", {
  params <- list(by = list(name = "by", default = "TRT01A"))
  expect_identical(.tpl_levels_of(list(of = "by"), params, list()), "TRT01A")
  expect_identical(.tpl_levels_of(list(of = "by"), params, list(by = "ARM")), "ARM")
  expect_identical(.tpl_levels_of(list(of = "PARAMCD"), params, list()), "PARAMCD")
  d <- list(ADSL = data.frame(TRT01A = c("B", "A", "B")))
  expect_identical(.tpl_levels(d, "TRT01A"), c("A", "B"))
})

test_that("a list argument reads and writes as lines of a small table", {
  named <- list(name = "labels", type = "list", fields = c("name", "text"))
  x <- c(AGE = "Age (years)", SEX = "Sex, n (%)")
  txt <- .tpl_list_text(x, named)
  expect_identical(txt, "AGE | Age (years)\nSEX | Sex, n (%)")
  expect_identical(.tpl_list_parse(txt, named), x)
  rec <- list(name = "columns", type = "list", multiple = TRUE,
              fields = c("vars", "label", "width"))
  v <- list(list(vars = "USUBJID", label = "Subject", width = 12L),
            list(vars = c("AETERM", "AEDECOD"), label = "Term"))
  txt <- .tpl_list_text(v, rec)
  expect_identical(txt, "USUBJID | Subject | 12\nAETERM, AEDECOD | Term")
  expect_identical(.tpl_list_parse(txt, rec), v)
  # nested deeper: read only (NULL)
  expect_null(.tpl_list_text(list(a = list(b = 1)), named))
})

test_that("an argument's origin: the report's, the study standard's, the default", {
  # (a study reference: sd_missing; the rounding is no reference but the
  # study's forced rounding, canon 1.33)
  study <- list(defaults = list(content = list(
    list(fn = "plan_cells", args = list(sd_missing = "-")))))
  prm <- list(name = "sd_missing", study = "plan_cells.sd_missing")
  expect_identical(.tpl_arg_origin(study, prm, list())$from, "study")
  expect_identical(.tpl_arg_origin(study, prm, list(sd_missing = "NE"))$from, "own")
  expect_identical(.tpl_arg_origin(study, list(name = "x"), list())$from, "default")
})

test_that("the cards: required + the items in effect + added; no switches", {
  it <- function(fn, from = "own", below = NULL, revert = FALSE) {
    list(fn = fn, args = list(), from = from, path = fn, below = below, revert = revert,
         present = TRUE)
  }
  items <- list(it("normalize_ard", "defaults"), it("table_plan"), it("plan_cells", "defaults"),
                it("plan_stub", "defaults"), it("plan_filter"))
  cards <- .builder_items_cards(items)
  fns <- vapply(cards, function(x) x$fn, "")
  expect_setequal(fns, c("normalize_ard", "table_plan", "plan_cells", "plan_stub", "plan_filter"))
  expect_false(any(vapply(cards, function(x) isTRUE(x$switch), NA)))
  rm <- stats::setNames(vapply(cards, function(x) isTRUE(x$removable), NA), fns)
  # only the report's own item can be removed; the study standard's cannot
  expect_true(rm[["plan_filter"]])
  expect_false(rm[["plan_stub"]])
  expect_false(rm[["table_plan"]])
  # a new report not saved: the usual ones too, empty (not written)
  fresh <- .builder_items_cards(items, fresh = TRUE)
  fns2 <- vapply(fresh, function(x) x$fn, "")
  expect_true(all(.plan_tier_fns("usual") %in% fns2))
  expect_false(any(vapply(fresh[fns2 == "plan_levels"], function(x) isTRUE(x$present), NA)))
})

test_that("a template report shows only the cards it overrides or adds", {
  it <- function(fn, from, below = NULL) {
    list(fn = fn, args = list(), from = from, path = fn, below = below,
         revert = identical(from, "own") && !is.null(below), present = TRUE)
  }
  items <- list(it("table_plan", "template:demog"), it("normalize_ard", "template:demog"),
                it("plan_cells", "defaults"), it("plan_sort", "own", below = list()),
                it("plan_labels", "own"))
  cards <- .builder_items_cards(items, template = TRUE)
  expect_identical(vapply(cards, function(x) x$fn, ""), c("plan_sort", "plan_labels"))
  # no required card in a template report
  expect_false(any(vapply(cards, function(x) "required" %in% names(x) && isTRUE(x$required), NA)))
  # + Add a card: the template's pipe first, never its call's own verbs
  menu <- .plan_add_menu(cards, made = c("table_plan", "normalize_ard", "plan_cells", "plan_sort"),
                         template = TRUE)
  fns <- vapply(menu, function(m) m$fn, "")
  expect_false(any(c("normalize_ard", "table_plan") %in% fns))
  expect_identical(menu[[1L]]$group, "made")
  expect_true("plan_cells" %in% fns)
  expect_false(menu[[which(fns == "plan_sort")]]$ok)
})

test_that("a template report: one card a line after its call -- the study standard's too", {
  it <- function(fn, from, arg_from = from) {
    list(fn = fn, args = list(), from = from, arg_from = list(x = arg_from), path = fn,
         below = list(), revert = FALSE, present = TRUE)
  }
  items <- list(it("table_plan", "template:demog"), it("plan_cells", "template:demog",
                                                       c("defaults", "template:demog")),
                it("plan_labels", "template:demog"), it("plan_digits", "defaults"))
  cards <- .builder_items_cards(items, template = TRUE, code_fns = c("plan_cells", "plan_digits"))
  expect_identical(vapply(cards, function(x) x$fn, ""), c("plan_cells", "plan_digits"))
  # the study standard's mark, and no Remove
  expect_true(all(vapply(cards, function(x) identical(x$from, "defaults"), NA)))
  expect_false(any(vapply(cards, function(x) isTRUE(x$removable), NA)))
})

test_that("a study standard's card edited in a template report: the report's own, in its YAML", {
  skip_on_cran()
  # (t_summary: its plan_style is the study standard's card; its stub and the rest are the template's arguments)
  p <- .spec_rebase(.planner_from_yaml(system.file("sample", "SAMPLE-01", package = "tflplanner")), list())
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output("T-99", "table",
                           template = list(name = "tflspec_v1/t_summary",
                                         args = list(by = "TRT01A", continuous = "AGE", categorical = "SEX"))), "SAF")
  p <- .spec_add_output(p, o, population = "SAF")
  it <- Filter(function(x) identical(x$fn, "plan_style"), builder_items(p, "T-99"))[[1L]]
  expect_identical(it$from, "defaults")
  q <- .builder_item_write(p, "T-99", "plan_style", utils::modifyList(it$args, list(align_count_pct = FALSE)))
  own <- q$spec$outputs[["T-99"]]$content
  expect_true("plan_style" %in% vapply(own, function(x) x$fn, ""))
  expect_identical(q$spec$outputs[["T-99"]]$template$name, "tflspec_v1/t_summary")
  it2 <- Filter(function(x) identical(x$fn, "plan_style"), builder_items(q, "T-99"))[[1L]]
  expect_identical(it2$from, "own")
  expect_true(any(grepl("align_count_pct: false", unlist(q$spec$text), fixed = TRUE)))
  # the file written for it: the template, its arguments and the card
  txt <- paste(q$spec$text[[q$spec$where[["T-99"]]]], collapse = "\n")
  expect_match(txt, "template:", fixed = TRUE)
  expect_match(txt, "plan_style", fixed = TRUE)
})

test_that("an argument tflspec filled from the study is the study standard's, with its source", {
  prm <- list(name = "population", study = "output.population")
  og <- .tpl_arg_origin(list(), prm, list(), filled = list(study = "population",
                                                           args = list(population = "SAF")))
  expect_identical(og$from, "study")
  expect_identical(og$study, "SAF")
  expect_identical(og$source, "output.population")
  expect_identical(.tpl_arg_origin(list(), prm, list(population = "FAS"))$from, "own")
})

test_that("plan_digits in a template report: a variable's decimals the report's own, the rounding every report's", {
  skip_on_cran()
  # (t_summary: no plan_digits of the study standard's -- the study's rounding
  # is its options.yml rounding:, not a card)
  p <- .spec_rebase(.planner_from_yaml(system.file("sample", "SAMPLE-01", package = "tflplanner")), list())
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output("T-99", "table",
                           template = list(name = "tflspec_v1/t_summary",
                                         args = list(by = "TRT01A", continuous = "AGE", categorical = "SEX"))), "SAF")
  p <- .spec_add_output(p, o, population = "SAF")
  expect_length(Filter(function(x) identical(x$fn, "plan_digits"), builder_items(p, "T-99")), 0L)
  # a variable's decimals: this table's (a rounding given stays the study's)
  q <- .spec_set_item(p, "T-99", "plan_digits", list(AGE = 1L, rounding = "r"), below_args = "rounding")
  own <- Filter(function(x) identical(x$fn, "plan_digits"), q$spec$outputs[["T-99"]]$content)
  expect_length(own, 1L)
  expect_identical(own[[1L]]$args$AGE, 1L)
  expect_null(own[[1L]]$args$rounding)
  expect_identical(Filter(function(x) identical(x$fn, "plan_digits"), builder_items(q, "T-99"))[[1L]]$from, "own")
  # the rounding: the study's options.yml rounding:, every report's -- not the report's file
  r <- .spec_set_rounding(q, "r")
  expect_true(any(grepl("rounding: r", r$spec$text[["spec/options.yml"]], fixed = TRUE)))
  expect_identical(r$spec$study$options$rounding, "r")
  expect_false(any(grepl("rounding", r$spec$text[[r$spec$where[["T-99"]]]], fixed = TRUE)))
})

test_that("a template report converted to code: its items on the usual cards, its program without the template", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output("T-TPL", "table", label = "Demographics",
                           template = list(name = "tflspec_v1/t_summary",
                                         args = list(by = "TRT01A", continuous = "AGE", categorical = "SEX"))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "Demographics", population = "SAF")
  expect_false(is.null(.tpl_of(s$planner, "T-TPL")))
  p <- .tpl_to_code(s$planner, "T-TPL")
  expect_null(.tpl_of(p, "T-TPL"))
  b <- p$spec$outputs[["T-TPL"]]
  # (its template is its kind's style now, PR-3b: no template report)
  expect_false(.names_template(b, p$spec$study$dir))
  expect_gt(length(b$content), 0L)
  expect_identical(b$label, "Demographics")
  # saved: the file and the program say the items, no template call
  s$planner <- p
  s <- suppressMessages(save_study(s, home = home))
  expect_false(.names_template(tflspec::tfl_read_output(file.path(s$path, "spec", "outputs", "T-TPL.yml")),
                               s$path))
  prog <- readLines(file.path(s$path, report_info(s$planner, "T-TPL")$program_path %||%
                                file.path("programs", "tfl", "T-TPL.R")), warn = FALSE)
  expect_false(any(grepl("tfl_template_resolve(", prog, fixed = TRUE)))
  expect_true(any(grepl("plan_cells", prog, fixed = TRUE)))
  # (not a template report: said)
  expect_error(.tpl_to_code(p, "T-TPL"), "not a template report")
})

test_that("the step an argument is drawn in: its definition's step, else ARD (#514, 12-21)", {
  # a series template's definition says the step
  expect_identical(.tpl_arg_section("tflspec_v1/t_summary", "population"), "data")
  expect_identical(.tpl_arg_section("tflspec_v1/t_summary", "from"), "data")
  expect_identical(.tpl_arg_section("tflspec_v1/t_summary", "by"), "ard")
  # with no definition: the ARD, whatever the name (no step by a name)
  for (a in c("subset", "where", "data", "param", "population", "labels", "heading",
              "total_label", "title", "page_by", "statistics", "a_new_argument")) {
    expect_identical(.tpl_arg_section("company_tpl", a), "ard", info = a)
  }
})

test_that("a code report's steps and a template report's: the arguments drawn once (#514)", {
  ui <- as.character(app_ui())
  at <- function(id) regexpr(sprintf('id="%s"', id), ui, fixed = TRUE)[[1L]]
  # the analysis data before the ARD; the template's arguments in their steps
  step_at <- function(v) regexpr(sprintf('data-value="%s"', v), ui, fixed = TRUE)[[1L]]
  expect_true(step_at("data") < step_at("ard") && step_at("ard") < step_at("content") &&
                step_at("content") < step_at("page"))
  for (id in c("ard_adata", "ard_report_pop", "adata_detail", "tpl_card_data", "tpl_card_ard",
               "tpl_card_page", "tpl_card_head", "ard_outline")) {
    expect_equal(lengths(gregexpr(sprintf('id="%s"', id), ui, fixed = TRUE)), 1L, info = id)
  }
  # the analysis data is the first step's, the analyses the ARD step's
  expect_true(at("ard_adata") < at("ard_outline"))
  expect_true(at("tpl_card_data") < at("ard_outline"))
  # the template's own card above the steps; the analysis step's card in it
  expect_true(at("tpl_card_head") < at("tpl_card_data"))
  expect_true(at("tpl_card_ard") > at("tpl_card_data") && at("tpl_card_ard") < at("tpl_card"))
  expect_true(at("tpl_card_page") > at("ard_outline"))
})

test_that("a table's rework is at the top of the Content step, once", {
  ui <- as.character(app_ui())
  at <- function(id) regexpr(sprintf('id="%s"', id), ui, fixed = TRUE)[[1L]]
  expect_equal(lengths(gregexpr('id="rework_table"', ui, fixed = TRUE)), 1L)
  expect_true(at("rework_table") > at("ard_outline"))
  expect_true(at("rework_table") < at("content_mode_bar"))
  # a listing's stays in the data step
  expect_true(at("rework_data") < at("ard_outline"))
})

test_that("post_header: an emptied field goes back to the default, a text argument in general keeps ''", {
  ph <- list(name = "post_header", default = "{col}", required = FALSE)
  # (the field's own value for an empty field is NULL; "" is taken the same)
  expect_null(.tpl_value("", "text", ph))
  expect_length(.tpl_set_arg(list(post_header = "x {col}"), ph, .tpl_value("  ", "text", ph)), 0L)
  # a value stays
  expect_identical(.tpl_set_arg(list(), ph, "Post {col}"), list(post_header = "Post {col}"))
  # not text arguments in general: "" is a value (sd_missing)
  sm <- list(name = "sd_missing", default = "NA", required = FALSE)
  expect_identical(.tpl_set_arg(list(), sm, ""), list(sd_missing = ""))
})

test_that("post_header: the soft warning says which, or nothing", {
  expect_identical(.tpl_header_checked, "post_header")
  nocol <- "The header has no {col}: each category's column gets the same text."
  braces <- "The header's braces don't match: it prints as typed."
  expect_null(.tpl_header_problem("{col}"))
  expect_null(.tpl_header_problem("Post {col}"))
  expect_null(.tpl_header_problem("{col1} / {col2}"))
  expect_null(.tpl_header_problem("Post\\n{col}"))
  expect_null(.tpl_header_problem("{{col}}"))
  expect_identical(.tpl_header_problem("Post-baseline"), nocol)
  expect_identical(.tpl_header_problem("{n}"), nocol)
  expect_identical(.tpl_header_problem("{col"), braces)
  expect_identical(.tpl_header_problem("col}"), braces)
  expect_identical(.tpl_header_problem("{col}}"), braces)
  expect_identical(.tpl_header_problem("}{col}{"), braces)
  expect_identical(.tpl_header_problem("{{col}"), braces)
  # blank, or another argument: nothing
  expect_null(.tpl_header_problem(""))
  expect_null(.tpl_header_problem(NULL))
  expect_null(.tpl_header_problem("no braces", name = "heading"))
  # both texts have their Japanese
  for (m in c(nocol, braces)) expect_false(identical(tr(m, "ja"), m))
})

test_that("the Japanese says one word for post-baseline", {
  s <- .strings()
  ja <- s$ja
  expect_false(any(grepl("\u30dd\u30b9\u30c8\u30d9\u30fc\u30b9\u30e9\u30a4\u30f3", ja)))
  expect_identical(tr("Worst post-baseline category", "ja"), "\u30d9\u30fc\u30b9\u30e9\u30a4\u30f3\u5f8c\u306e\u6700\u60aa\u306e\u30ab\u30c6\u30b4\u30ea")
  # the common Copy
  expect_identical(tr("Copy", "ja"), "\u8907\u88fd")
})

test_that("a template report's preview is its content run on its ARD, not the study defaults' sheets", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  # the lab data the shift table reads (tflspec's simulated ADLB)
  saveRDS(tflspec::adlb, file.path(s$path, "data", "adam", "adlb.rds"))
  y <- readLines(file.path(s$path, "spec", "data.yml"), warn = FALSE)
  i <- grep("path: data/adam/advs.rds", y, fixed = TRUE)
  writeLines(append(y, c("  - dataset: ADLB", "    level: ADaM", "    path: data/adam/adlb.rds"),
                    after = i),
             file.path(s$path, "spec", "data.yml"))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output("T-TPL", "table", label = "Shift",
                           template = list(name = "tflspec_v1/t_shift",
                                           args = list(population = "SAF", by = "TRT01A",
                                                       post_header = "Worst: {col}"))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "Shift", population = "SAF")
  s <- suppressMessages(save_study(s, home = home))
  # a template report is drawn by its content; a plain table of the ARD, not
  expect_true(.preview_by_content(s$planner, "T-TPL"))
  expect_false(.preview_by_content(s$planner, "T-14-1-2"))
  suppressMessages(fetch_ard(s, "T-TPL", home = home))
  ard <- ard_raw(s, "T-TPL", home = home)
  skip_if(is.null(ard), "the report's ARD was not made")
  pages <- .preview_content_pages(s$planner, "T-TPL", list(ard = ard))
  hdr <- lapply(pages[[1L]]$col_header, function(l) {
    if (is.list(l)) vapply(l, function(z) z$label, "") else l
  })
  # the template's own header: the argument's text over each category, the
  # arms' N over their columns (not the defaults' "LOW NORMAL HIGH" over NA)
  expect_true(all(c("Worst: LOW", "Worst: NORMAL", "Worst: HIGH") %in% unlist(hdr)))
  expect_true(any(grepl("^Drug X \\(N=[0-9]+\\)$", unlist(hdr))))
  expect_false(any(grepl("N=NA", unlist(hdr), fixed = TRUE)))
})

test_that("4-1-2-3 a template report's every step has SPEC | R code | Result, each tab the step's part (#1290)", {
  ui <- htmltools::tagQuery(app_ui())
  html <- as.character(app_ui())
  for (id in c("table_right", "fig_right", "lf_right")) {
    links <- ui$find(paste0("#", id))$find("a")$selectedTags()
    v <- vapply(links, function(x) x$attribs[["data-value"]] %||% "", "")
    expect_identical(unname(v[nzchar(v)]), c("spec", "code", "result"), info = id)
  }
  # each kind's parts: in the page once (an output id twice breaks the page)
  ids <- regmatches(html, gregexpr('id="(tpl_(ard|spec|step|data|code)[a-z_]*|program_[a-z]+)"', html))[[1L]]
  expect_identical(anyDuplicated(ids), 0L)
  for (sfx in c("", "_lf", "_fig")) {
    for (o in c("tpl_step_spec", "tpl_data_code", "tpl_data_sets", "tpl_ard_code", "tpl_ard_pane")) {
      expect_true(grepl(sprintf('id="%s%s"', o, sfx), html, fixed = TRUE), info = paste0(o, sfx))
    }
  }
  # the steps' parts: data's and analysis's in their tabs, the content's the report's own
  st <- .tpl_step_tabs("", "en")
  expect_match(as.character(st$code), 'class="rp-at-data"[\\s\\S]*tpl_data_code[\\s\\S]*class="rp-at-ard"[\\s\\S]*tpl_ard_code', perl = TRUE)
  expect_match(as.character(st$result), 'class="rp-at-data"[\\s\\S]*tpl_data_sets[\\s\\S]*class="rp-at-ard"[\\s\\S]*tpl_ard_pane', perl = TRUE)
  panes <- ui$find("#table_right")$parent()$find(".tab-pane")$selectedTags()
  pane <- function(v) as.character(Filter(function(x) identical(x$attribs[["data-value"]], v), panes)[[1L]])
  expect_match(pane("code"), 'class="rp-at-content"[\\s\\S]*program_table', perl = TRUE)
  expect_match(pane("result"), 'class="rp-at-content"[\\s\\S]*builder_preview', perl = TRUE)
  # the step shown decides: a code report's tabs are its content's always
  css <- .result_tabs_css
  sel <- function(x) grepl(x, css, fixed = TRUE)
  expect_true(sel(".rp-at-data, .rp-at-ard { display: none; }"))
  expect_true(sel('body.rp-tpl .rp-make[data-step=\"data\"] .rp-at-data { display: block; }'))
  expect_true(sel('body.rp-tpl.rp-ard .rp-make[data-step=\"ard\"] .rp-at-ard { display: block; }'))
  expect_true(sel('body.rp-tpl .rp-make[data-step=\"data\"] .rp-at-content,'))
  expect_false(grepl("body:not(.rp-tpl) .rp-make[data-step=", css, fixed = TRUE))
  # the tabs' names: a code report's Code, a template report's R code
  tabs <- as.character(result_tabs_ui("x", "s", "c", "r"))
  expect_false(grepl("rp-lab-tpl", tabs, fixed = TRUE))
  tpl <- as.character(result_tabs_ui("x", "s", "c", "r", tpl = TRUE))
  expect_true(grepl("R code", tpl, fixed = TRUE))
  expect_identical(tr("R code", "ja"), "R コード")
  expect_identical(tr("Result", "ja"), "結果")
  # a step opened: its Result in front, its parts drawn
  expect_match(.preview_col_js, "a[data-value=result]').tab('show')", fixed = TRUE)
  expect_match(.preview_col_js, "$(m).trigger('shown')", fixed = TRUE)
  # the R code is read as the report's: numbered lines and Copy
  expect_true(grepl('data-copy="tpl_ard_code"', html, fixed = TRUE))
  expect_true(grepl('data-copy="tpl_data_code_fig"', html, fixed = TRUE))
})

test_that("4-1-2-3 a step's part of the SPEC: the template's arguments of the step, the expanded items", {
  o <- tflspec::tfl_output("T-1", "table", label = "L",
                           template = list(name = "tflspec_v1/t_summary",
                                           args = list(population = "SAF", by = "TRT01A", empty_text = "H")))
  ex <- structure(list(id = "T-1", kind = "table", label = "L",
                       ard = list(analysis_data = list(list(id = "a")), analyses = list(list(id = "b"))),
                       content = list(list(id = "c")), codelists = NULL, page = list(x = 1)),
                  class = class(o))
  d <- .tpl_step_spec(o, ex, "data")
  # (the template's own data arguments too: its `from`)
  expect_true("population" %in% names(d$written$template$args))
  # (an item of the step left empty: not written)
  expect_false("data" %in% names(.tpl_step_spec(c(o, list(data = list())), NULL, "data")$written))
  expect_false(any(c("by", "empty_text") %in% names(d$written$template$args)))
  expect_identical(names(d$expanded), c("id", "kind", "label", "ard"))
  expect_identical(names(d$expanded$ard), "analysis_data")
  a <- .tpl_step_spec(o, ex, "ard")
  expect_identical(names(a$written$template$args), "by")
  expect_identical(names(a$expanded$ard), "analyses")
  c <- .tpl_step_spec(o, ex, "content")
  expect_identical(names(c$written$template$args), "empty_text")
  expect_identical(names(c$expanded), c("id", "kind", "label", "content"))
  # (each a report's file of its own)
  expect_s3_class(c$written, class(o)[1L])
  expect_match(.yaml_of_output(c$written), "empty_text: H", fixed = TRUE)
  expect_null(.tpl_step_spec(o, NULL, "data")$expanded)
})

test_that("4-1-2-3 the SPEC tab leaves out empty keys, as shown and as copied; the file is as written", {
  x <- paste("id: T-1", "template:", "  name: a/b", "  where: ~", "  from: ADVS", "content: []",
             "opts: {}", "lab: ''", "q: \"\"", "n: null", "outer:", "  inner:", "    e: []", "  keep: 1",
             "only:", "  gone: ~", "list:", "  - id: x", "    v: []", "  - w: []",
             "text: |", "  c: []", sep = "\n")
  expect_identical(.yaml_drop_empty(x),
                   paste("id: T-1", "template:", "  name: a/b", "  from: ADVS", "outer:", "  keep: 1",
                         "list:", "  - id: x", "  - w: []", "text: |", "  c: []", sep = "\n"))
  # (nothing empty: as it is)
  expect_identical(.yaml_drop_empty("a: 1\nb:\n  - c"), "a: 1\nb:\n  - c")
  # the view shows, and so copies, the text without them
  v <- htmltools::tagQuery(.tpl_spec_view("x.yml", "id: T-1\ncontent: []", "id: T-1\npage: {}", tr))
  expect_identical(v$find("pre#tpl_spec_written")$selectedTags()[[1L]]$children[[1L]], "id: T-1")
  expect_identical(v$find("pre#tpl_spec_expanded")$selectedTags()[[1L]]$children[[1L]], "id: T-1")
})

test_that("4-1-2-4 the SPEC, as written and expanded, read only, each with a copy button", {
  v <- htmltools::tagQuery(.tpl_spec_view("spec/outputs/T-1.yml", "id: T-1", "id: T-1\nkind: table", tr))
  btn <- v$find("button.rp-copy-pre")$selectedTags()
  expect_length(btn, 2L)
  expect_identical(vapply(btn, function(b) b$attribs[["data-copy-pre"]], "", USE.NAMES = FALSE),
                   c("tpl_spec_written", "tpl_spec_expanded"))
  expect_identical(btn[[1L]]$attribs[["data-copied"]], "Copied")
  expect_identical(v$find("pre#tpl_spec_written")$selectedTags()[[1L]]$children[[1L]], "id: T-1")
  # (one per place: the ids' end)
  expect_match(as.character(.tpl_spec_view("x.yml", "a", "b", tr, key = "_fig")), 'id="tpl_spec_expanded_fig"', fixed = TRUE)
  # (no editor: nothing in it is an input)
  expect_length(v$find("textarea")$selectedTags(), 0L)
  expect_length(v$find("input")$selectedTags(), 0L)
  # one expanded block less when it cannot be expanded
  expect_length(htmltools::tagQuery(.tpl_spec_view("x.yml", "id: T-1", NULL, tr))$find("button")$selectedTags(), 1L)
  # the button's words, and the note when it copied, in Japanese
  expect_identical(tr("Copy the text", "ja"), "コピー")
  expect_identical(tr("Copied", "ja"), "コピーしました")
  # the click copies the block's text and says so for a moment
  expect_true(grepl("[data-copy-pre]", .result_tabs_js, fixed = TRUE))
})

test_that("4-1-2-5 a step's objects: their names, a glance kept at Update preview, one shown at a time", {
  code <- c("# ---- the functions the program calls ----",
            "helper <- function(x) x",
            "report_id <- \"T-1\"",
            "# ---- data ----",
            "adsl_sub <- subset(adsl, SAFFL == \"Y\")",
            "# ---- analyses ----",
            ".ard_bign <- data.frame(n = 1)",
            "ard <- .ard_bign")
  expect_identical(.analysis_object_names(code), c("ard", "adsl_sub", ".ard_bign"))
  # the glance, as the run's R does it: a data frame's first rows, the rest as it prints
  e <- new.env()
  assign("d", data.frame(x = seq_len(80)), envir = e)
  assign("m", stats::setNames(1:3, c("a", "b", "c")), envir = e)
  assign("f", function() 1, envir = e)
  out <- tempfile(fileext = ".rds")
  eval(parse(text = .glance_lines("e", c("d", "m", "f", "gone"), out)))
  g <- readRDS(out)
  expect_identical(names(g), c("d", "m"))
  expect_identical(c(g$d$rows, nrow(g$d$head)), c(80L, .glance_rows))
  expect_identical(g$m$kind, "text")
  # one object: its rows and first rows, or the printed text
  expect_match(as.character(.tpl_obj_body("d", g$d, tr)), "80 rows (data.frame)", fixed = TRUE)
  expect_match(as.character(.tpl_obj_body("m", g$m, tr)), "a b c", fixed = TRUE)
  expect_match(as.character(.tpl_obj_body("gone", NULL, tr)), "Update preview", fixed = TRUE)
  # (a data part's dataset: its subjects)
  expect_match(as.character(.tpl_obj_body("adsl", list(rows = 5L, subjects = 3L, head = data.frame(a = 1)), tr)),
               "5 rows, 3 subjects", fixed = TRUE)
  # the switch: a list of them, the first shown, the others hidden -- no input, nothing runs
  ui <- htmltools::tagQuery(.tpl_objs_ui("ard", list(ard = "A", d = "D", m = "M"), tr, note = "n"))
  opts <- ui$find("select.rp-obj-pick")$find("option")$selectedTags()
  expect_identical(vapply(opts, function(x) x$attribs$value, "", USE.NAMES = FALSE), c("ard", "d", "m"))
  expect_null(ui$find("select.rp-obj-pick")$selectedTags()[[1L]]$attribs$id)
  boxes <- ui$find(".rp-obj")$selectedTags()
  expect_identical(vapply(boxes, function(x) x$attribs$style %||% "", "", USE.NAMES = FALSE),
                   c("", "display: none", "display: none"))
  expect_match(.result_tabs_js, "$(document).on('change', 'select.rp-obj-pick'", fixed = TRUE)
  # the data step's datasets: the same switch
  r <- list(objects = list(a = list(rows = 1L, subjects = NA, head = data.frame(x = 1)),
                           b = list(rows = 2L, subjects = NA, head = data.frame(x = 1:2))))
  expect_match(as.character(.tpl_data_sets_ui(r, tr, key = "data_fig")), 'data-key="data_fig"', fixed = TRUE)
  # the tip in Japanese
  expect_false(identical(tr("What this step's program made the last time it ran. Choosing one only changes what is shown: nothing runs again.", "ja"),
                         "What this step's program made the last time it ran. Choosing one only changes what is shown: nothing runs again."))
})

test_that("a sample's Fit to width: one script for the table's preview and the first page", {
  expect_match(.fit_js, "KINDS = {pv: ['.rp-pv-wrap', 'table.rp-pv'], page: ['.rp-page-wrap', '.rp-page']}", fixed = TRUE)
  expect_false(grepl("rpPageFit", .result_tabs_js, fixed = TRUE))
  b <- as.character(.fit_buttons("page", "page_full", tr))
  expect_match(b, 'id="page_fit"', fixed = TRUE)
  expect_identical(htmltools::tagQuery(.fit_buttons("page", "page_full", tr))$find("#page_fit")$selectedTags()[[1L]]$attribs$onclick,
                   "rpFitToggle('page');")
})


# ---- a template listing is written and previewed from its content ----------

.listing_tpl_study <- function(extra = list(), id = "L-TPL") {
  home <- local_home(parent.frame())
  s <- suppressMessages(sample_study_copy(home))
  args <- utils::modifyList(
    list(from = "ADAE",
         columns = list(list(vars = "USUBJID", label = "Subject"),
                        list(vars = "AEDECOD", label = "Term", width = 30L))),
    extra)
  o <- tflspec::tfl_output(id, "listing", label = "AE listing",
                           template = list(name = "tflspec_v1/l_records", args = args))
  s$planner <- .spec_add_output(s$planner, o, label = "AE listing")
  suppressWarnings(suppressMessages(save_study(s, home = home)))
}

test_that("a template listing's program is the template's plan, not the listing sheets' code", {
  skip_on_cran()
  s <- .listing_tpl_study()
  expect_true(.is_template_listing(s$planner, "L-TPL"))
  expect_false(.is_template_listing(s$planner, "L-16-2-7"))
  code <- paste(program_code(s$planner, "L-TPL"), collapse = "\n")
  # (the rows a page: the series' l_records value, tflspec#1338)
  expect_match(code, "plan_paginate_rows[(]max_rows = [0-9]+[)]")
  expect_match(code, "plan_listing(", fixed = TRUE)
  expect_false(grepl("listing_spec", code, fixed = TRUE))
  expect_false(grepl("as_rtftables", code, fixed = TRUE))
  # a listing defined in rows keeps its code
  old <- paste(program_code(s$planner, "L-16-2-7"), collapse = "\n")
  expect_match(old, "listing_spec", fixed = TRUE)
  expect_false(grepl("plan_paginate_rows", old, fixed = TRUE))
})

test_that("a template listing's preview is its content: pages at the template's rows, as the program's", {
  skip_on_cran()
  s <- .listing_tpl_study()
  expect_true(.preview_by_content(s$planner, "L-TPL"))
  pages <- preview_listing(s, "L-TPL")
  expect_gt(length(pages), 1L)
  code <- paste(program_code(s$planner, "L-TPL"), collapse = "\n")
  mr <- as.integer(sub("^.*plan_paginate_rows[(]max_rows = ([0-9]+)[)].*$", "\\1", code))
  expect_false(is.na(mr))
  expect_true(all(vapply(pages, function(p) nrow(p$data), 1L) <= mr))
  # (the program writes the same number of pages: a section a page)
  owd <- setwd(s$path)
  on.exit(setwd(owd), add = TRUE)
  out <- system2(file.path(R.home("bin"), "Rscript"), "programs/tfl/L-TPL.R", stdout = TRUE, stderr = TRUE)
  expect_true(file.exists("output/tfl/L-TPL.rtf"), info = paste(out, collapse = "\n"))
  rtf <- readLines("output/tfl/L-TPL.rtf", warn = FALSE)
  expect_equal(sum(lengths(regmatches(rtf, gregexpr("sbkpage", rtf, fixed = TRUE)))), length(pages))
})

test_that("a template listing's `by` divides its pages in the preview and the program", {
  skip_on_cran()
  s <- .listing_tpl_study(list(by = "AESEV"))
  code <- paste(program_code(s$planner, "L-TPL"), collapse = "\n")
  expect_match(code, "page_by = \"(by_)?AESEV\"")
  pages <- preview_listing(s, "L-TPL")
  n <- length(unique(readRDS(file.path(s$path, "data/adam/adae.rds"))$AESEV))
  expect_gte(length(pages), n)
})

test_that("a template listing converted to code prints the same pages: `by`, `by_break`, `by_heading` kept (#605)", {
  skip_on_cran()
  # a child R runs the program; its RTF: the pages, and each page's heading
  run_rtf <- function(s) {
    owd <- setwd(s$path)
    on.exit(setwd(owd), add = TRUE)
    unlink("output/tfl/L-TPL.rtf")
    out <- system2(file.path(R.home("bin"), "Rscript"), "programs/tfl/L-TPL.R", stdout = TRUE, stderr = TRUE)
    expect_true(file.exists("output/tfl/L-TPL.rtf"), info = paste(out, collapse = "
"))
    rtf <- readLines("output/tfl/L-TPL.rtf", warn = FALSE)
    list(pages = sum(lengths(regmatches(rtf, gregexpr("sbkpage", rtf, fixed = TRUE)))),
         text = unlist(regmatches(rtf, gregexpr("Severity [A-Z]+", rtf))))
  }
  for (case in list(list(by_break = "page", by_heading = "Severity {value}"),
                    list(by_break = "block"))) {
    s <- .listing_tpl_study(c(list(by = "AESEV"), case))
    home <- dirname(dirname(s$path))  # (the study's home)
    before <- run_rtf(s)
    expect_gt(before$pages, 1L)
    # Convert to code, written and run again
    s$planner <- .tpl_to_code(s$planner, "L-TPL")
    expect_false(.is_template_listing(s$planner, "L-TPL") && !is.null(.tpl_of(s$planner, "L-TPL")))
    code <- paste(program_code(s$planner, "L-TPL"), collapse = "
")
    expect_false(grepl("listing_spec", code, fixed = TRUE))
    expect_match(code, "plan_listing(", fixed = TRUE)
    s <- suppressWarnings(suppressMessages(save_study(s, home = home)))
    after <- run_rtf(s)
    expect_equal(after$pages, before$pages)
    expect_equal(after$text, before$text)
    # (the preview is the same pages too)
    expect_length(preview_listing(s, "L-TPL"), before$pages)
    if (identical(case$by_break, "page")) expect_gt(length(before$text), 0L)
    # the converted report reopens as a code one, its pages unchanged
    s2 <- open_study(s$path)
    expect_length(preview_listing(s2, "L-TPL"), before$pages)
  }
})

test_that("a converted template listing follows an edit of its columns: program, preview and YAML (#605)", {
  skip_on_cran()
  s <- .listing_tpl_study(list(by = "AESEV", by_break = "page", by_heading = "Severity {value}"))
  home <- dirname(dirname(s$path))
  p <- .tpl_to_code(s$planner, "L-TPL")
  # what the Columns grid writes: a width and a heading
  d <- lf_rows(p, "listing_cols", "L-TPL")
  d$output_id <- NULL
  d$width[d$vars == "AEDECOD"] <- "41"
  d$label[d$vars == "AEDECOD"] <- "Event term"
  s$planner <- .lf_follow_content(set_lf_rows(p, "listing_cols", "L-TPL", d), "L-TPL")
  expect_true(.is_template_listing(s$planner, "L-TPL"))
  code <- paste(program_code(s$planner, "L-TPL"), collapse = "
")
  expect_match(code, "listing_col(vars = \"AEDECOD\", label = \"Event term\", width = 41)", fixed = TRUE)
  expect_match(code, "page_by = \"(by_)?AESEV\"")
  expect_false(grepl("listing_spec", code, fixed = TRUE))
  expect_gt(length(preview_listing(s, "L-TPL")), 5L)
  s <- suppressWarnings(suppressMessages(save_study(s, home = home)))
  y <- paste(readLines(file.path(s$path, "spec/outputs/L-TPL.yml"), warn = FALSE), collapse = "
")
  expect_match(y, "label: Event term", fixed = TRUE)
  expect_match(y, "width: 41", fixed = TRUE)
  expect_match(y, "page_by: (by_)?AESEV")
  expect_match(paste(program_code(open_study(s$path)$planner, "L-TPL"), collapse = "
"), "width = 41", fixed = TRUE)
})

test_that("a template listing whose definition does not hold says so once, in the preview and the program", {
  skip_on_cran()
  s <- suppressWarnings(.listing_tpl_study(list(by_break = "block")))
  expect_error(suppressWarnings(preview_listing(s, "L-TPL")), "The definition of L-TPL does not hold: .*by_break", perl = TRUE)
  # (the program is still written, and stops with that)
  code <- suppressWarnings(program_code(s$planner, "L-TPL"))
  expect_true(any(grepl("^stop\\(\"tflplanner: the definition of L-TPL does not hold", code)))
})

test_that("the listing preview's guard is for a listing of rows: a template listing has its columns as an argument", {
  skip_on_cran()
  s <- .listing_tpl_study()
  shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    session$setInputs(target = "L-TPL")
    session$setInputs(lf_preview = 1)
    html <- as.character(output$lf_preview_out$html)
    expect_false(grepl("has no columns yet", html, fixed = TRUE))
    expect_match(html, "pages")
  })
  # (the sheets' listings: a listing with no columns says so)
  expect_false(grepl("Start the listing from the data", t("The listing has no columns yet: add them to the table of columns (below the form)."), fixed = TRUE))
})

test_that("a template figure and listing have Update preview above their tabs, one label; a listing in rows keeps its button (#514)", {
  html <- as.character(app_ui())
  for (o in c("tpl_fig_bar", "tpl_lf_bar")) expect_true(grepl(sprintf('id="%s"', o), html, fixed = TRUE), info = o)
  # the bar is above the tabs, in the pane that stays in view
  expect_true(grepl('rp-tpl-right[^<]*">\\s*<div id="tpl_fig_bar"', html, perl = TRUE))
  # the listing's own button is for a listing in rows only
  expect_true(grepl('rp-code-only">\\s*<button[^>]*id="lf_preview"', html, perl = TRUE))
  expect_true(grepl("tpl_ard_of", paste(deparse(.srv_add_report), collapse = " "), fixed = TRUE))
})

test_that("the right pane of a template figure, listing and table fills its column, and only the tab shown scrolls (#612)", {
  css <- gsub("[[:space:]]+", " ", .result_tabs_css)
  # (no align-self: start on the figure's and listing's pane: it shrank to its content)
  pane <- regmatches(css, regexpr("[.]rp-tpl-right [{] position: sticky;[^}]*[}]", css))
  expect_length(pane, 1L)
  expect_false(grepl("align-self", pane, fixed = TRUE))
  # the tabs of the table's pane fill it
  expect_true(grepl(".rp-b-right > .rp-tabs { align-self: stretch; }", css, fixed = TRUE))
  # the tab row stays: the pane's box does not scroll, the tab content does
  expect_true(grepl(".rp-tpl-right > .rp-tabs { position: static;", css, fixed = TRUE))
  expect_true(grepl("overflow: hidden;", regmatches(css, regexpr("[.]rp-tpl-right > [.]rp-tabs [{][^}]*[}]", css)), fixed = TRUE))
  expect_true(grepl(".rp-tpl-right > .rp-tabs > .tabbable > .tab-content { flex: 1 1 auto; min-height: 0; overflow-y: auto; }", css, fixed = TRUE))
})

test_that("a template listing with no columns left says so in Report result, not old pages (#514)", {
  skip_on_cran()
  s <- .listing_tpl_study(list(columns = NULL))
  shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    session$setInputs(target = "L-TPL")
    html <- as.character(output$lf_preview_out$html)
    expect_match(html, "Required arguments are empty (the preview waits for them):", fixed = TRUE)
    expect_match(html, ">columns (", fixed = TRUE)
    expect_false(grepl("pages", html, fixed = TRUE))
  })
})
test_that("the Data tab shows the code of the report's data rows wherever the programs write it (#1234)", {
  report <- c("# header", "x <- 1", "# ---- data ----",
              "rows <- readRDS(file.path(path_ard, \"report/T1.rds\"))",
              "# ---- report ----", "out <- rtf(rows)")
  ard <- c("# setup", "# ---- data ----", "adsl <- order_levels(adsl)", "",
           "# adsl_sub: the subjects", "adsl_sub <- filter(adsl, SAFFL == \"Y\")",
           "adae_sub <- adae |>", "  filter(TRTEMFL == \"Y\")", "",
           "# ---- analyses ----", "ard <- ard_stack(adsl_sub)")
  # (the report's data part only reads an ARD: the rows are made in the ARD program)
  d <- .data_rows_code(list(report, ard), c("adsl_sub", "adae_sub"))
  expect_identical(d$program, 2L)
  expect_identical(d$lines[[1L]], "# ---- data ----")
  expect_identical(d$lines[[length(d$lines)]], "  filter(TRTEMFL == \"Y\")")
  expect_false(any(grepl("analyses|ard_stack", d$lines)))
  expect_identical(d$run[seq_len(2L)], c("# setup", "# ---- data ----"))
  expect_identical(.code_targets(d$lines), c("adsl", "adsl_sub", "adae_sub"))
  # (a figure's program: its data section, not the plot after it)
  fig <- c("# ---- data ----", "adtte_sub <- filter(adtte, PARAMCD == \"OS\")", "km_fit <- fit(adtte_sub)",
           "# ---- data --------", "# ---- plot --------", "content <- ggplot(adtte_sub)")
  d <- .data_rows_code(list(fig, NULL), "adtte_sub")
  expect_identical(d$program, 1L)
  expect_false(any(grepl("plot|ggplot", d$lines)))
  expect_true("km_fit <- fit(adtte_sub)" %in% d$lines)
  # (no program assigns the rows, or no rows: none)
  expect_null(.data_rows_code(list(report), "adsl_sub"))
  expect_null(.data_rows_code(list(ard), character()))
  # an id with a dot is a name, not a pattern
  expect_null(.data_rows_code(list(c("# ---- d ----", "adslXsub <- 1")), "adsl.sub"))
})

test_that("data rows that cannot be made here are a note, not a warning (#1234)", {
  h <- as.character(.tpl_data_sets_ui(list(objects = list(), error = "object 'adtte' not found")))
  expect_false(grepl("alert", h, fixed = TRUE))
  expect_match(h, "rp-data-note", fixed = TRUE)
  expect_match(h, "object 'adtte' not found", fixed = TRUE)
})
# the data rows' datasets, waited for
data_glance <- function(...) {
  job <- .report_data_glance_start(...)
  if (!is.null(job)) job$w$p$wait(60000)
  .report_data_glance_end(job)
}

test_that("the data rows' code reads a dataset the saved study setup does not load: the previews' data (#1234)", {
  skip_on_cran()
  root <- tempfile("tfl-glance-")
  dir.create(file.path(root, "programs"), recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  # (a study setup saved before ADTTE was in the catalog: it loads ADSL only)
  writeLines(c("adsl <- data.frame(USUBJID = c(\"1\", \"2\", \"3\"), SAFFL = c(\"Y\", \"Y\", \"N\"))"),
             file.path(root, "programs", "study_setup.R"))
  fig <- c("source(\"programs/study_setup.R\")", "report_id <- \"F1\"",
           "# ---- data ----",
           "adsl_sub <- adsl[adsl$SAFFL == \"Y\", ]",
           "adtte_sub <- adtte[adtte$USUBJID %in% adsl_sub$USUBJID & adtte$PARAMCD == \"OS\", ]",
           "# ---- data --------", "# ---- plot --------", "content <- plot(adtte_sub)")
  dc <- .data_rows_code(list(fig), c("adsl_sub", "adtte_sub"))
  expect_identical(dc$start, 3L)
  adtte <- data.frame(USUBJID = c("1", "1", "2", "3"), PARAMCD = c("OS", "PFS", "OS", "OS"), AVAL = 1:4)
  adsl_app <- data.frame(USUBJID = "9", SAFFL = "Y")
  data <- list(adtte = adtte, adsl = adsl_app)
  data <- data[vapply(names(data), function(n) .code_names(dc$lines, n), NA)]
  expect_setequal(names(data), c("adtte", "adsl"))
  r <- data_glance(list(path = root, planner = NULL), "F1", dc$run, .code_targets(dc$lines),
                   data = data, at = dc$start)
  expect_null(r$error)
  # (the setup's own ADSL kept: what the lines before the data rows make wins)
  expect_identical(r$objects$adsl_sub$rows, 2L)
  # (ADTTE from the previews' data)
  expect_identical(r$objects$adtte_sub$rows, 2L)
  expect_identical(r$objects$adtte_sub$subjects, 2L)
  # without it, the program stops where the saved setup has no ADTTE: a note
  r0 <- data_glance(list(path = root, planner = NULL), "F1", dc$run, .code_targets(dc$lines))
  expect_match(r0$error, "adtte", fixed = TRUE)
  expect_identical(r0$objects$adsl_sub$rows, 2L)
  # the setup files as the app writes them now are sourced in place of the
  # saved ones (a figure's packages and functions: fig_setup.R)
  run <- c("source(\"programs/tfl/fig_setup.R\")", "source(\"programs/study_setup.R\")",
           "# ---- data ----", "x_sub <- first_rows(adsl)")
  now <- list("programs/tfl/fig_setup.R" = "first_rows <- function(d) d[1, , drop = FALSE]")
  r1 <- data_glance(list(path = root, planner = NULL), "F1", run, "x_sub", at = 3L, setup = now)
  expect_null(r1$error)
  expect_identical(r1$objects$x_sub$rows, 1L)
  r2 <- data_glance(list(path = root, planner = NULL), "F1", run, "x_sub", at = 3L)
  expect_false(is.null(r2$error))
  # (a name inside another, or in a comment, is not named)
  expect_false(.code_names(c("adtte2 <- 1", "# adtte"), "adtte"))
  expect_true(.code_names("x <- f(adtte)", "adtte"))
})

test_that("the data rows' datasets are made in another R that is not waited for; one no longer wanted is stopped", {
  skip_on_cran()
  root <- tempfile("dg"); dir.create(root)
  st <- list(path = root, planner = NULL)
  job <- .report_data_glance_start(st, "T1", c("Sys.sleep(60)", "x <- data.frame(a = 1)"), "x")
  expect_true(.rscript_going(job$w))
  r <- .report_data_glance_end(job)
  expect_length(r$objects, 0L)
  expect_false(is.null(r$error))
  expect_false(job$w$p$is_alive())
  expect_false(dir.exists(job$tmp))
  # (the session's end: the process and its files gone)
  job <- .report_data_glance_start(st, "T1", "Sys.sleep(60)", "x")
  .report_data_glance_drop(job)
  expect_false(job$w$p$is_alive())
  expect_false(dir.exists(job$tmp))
  # (out of its time: no longer going)
  job <- .report_data_glance_start(st, "T1", "Sys.sleep(60)", "x", timeout = 0)
  expect_false(.rscript_going(job$w))
  .report_data_glance_end(job)
  # (nothing to run)
  expect_null(.report_data_glance_start(st, "T1", character(), "x"))
  # the pane: said while they are made, the ones made before kept
  h <- as.character(.tpl_data_sets_ui(list(objects = list(), making = TRUE)))
  expect_match(h, "Making the datasets", fixed = TRUE)
  expect_false(grepl("It makes no dataset", h, fixed = TRUE))
})

test_that("a template report's preview rounds as the study says: `rounding: sas` and `r` give different percentages of an exact half", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output("T-RND", "table", label = "Demography",
         template = list(name = "tflspec_v1/t_summary",
                         args = list(population = "SAF", by = "TRT01A", total = TRUE,
                                     categorical = c("SEX", "RACE")))), "SAF")
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  s$planner <- .spec_add_output(s$planner, o, label = "Demography", population = "SAF")
  s <- suppressMessages(save_study(s, home = home))
  expect_identical(tflspec::tfl_study_rounding(s$planner$spec$study), "sas")
  suppressMessages(fetch_ard(s, "T-RND", home = home))
  ard <- ard_raw(s, "T-RND", home = home)
  skip_if(is.null(ard), "the report's ARD was not made")
  cells <- function(p) unlist(lapply(.preview_content_pages(p, "T-RND", list(ard = ard)),
                                     function(pg) unlist(lapply(pg$data, as.character))))
  before <- options("rtfreporter.rounding", "cards.round_type")
  sas <- cells(s$planner)
  r <- cells(.spec_set_rounding(s$planner, "r"))
  # (the study's options are put back)
  expect_identical(options("rtfreporter.rounding", "cards.round_type"), before)
  # the study says what the screen shows: an exact half rounds away from zero
  # under sas (31.25 -> 31.3), to even under r (31.2); the RTF does the same
  expect_length(sas, length(r))
  expect_true(any(sas != r))
})
