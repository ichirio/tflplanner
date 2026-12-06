# The branches of R/template_report.R the other tests leave out: the input
# a parameter gets, the lines of a list argument, the cache of a study's
# data, a report written into the spec, the timing trace and the program's
# verbs

tpl_prm <- function(...) utils::modifyList(list(name = "x"), list(...))

tpl_sample_planner <- function() {
  .spec_rebase(.planner_from_yaml(system.file("sample", "SAMPLE-01", package = "tflplanner")), list())
}

tpl_demog_output <- function(id = "T-99") {
  tflspec::tfl_output(id, "table", common = list(population = "SAF"),
                      template = list(name = "demog",
                                    args = list(by = "TRT01A", continuous = "AGE", categorical = "SEX")))
}

# ---- tflspec gives nothing ------------------------------------------------------

test_that("no templates from tflspec is an empty list of them", {
  testthat::local_mocked_bindings(tfl_templates = function(...) stop("none"), .package = "tflspec")
  # (and no series: their templates are listed too)
  testthat::local_mocked_bindings(.tpl_series_lister = function() NULL)
  x <- .tpl_list("table")
  expect_identical(names(x), c("name", "kind"))
  expect_identical(nrow(x), 0L)
})

test_that("a series' templates are listed by kind, \"<series>/<template>\", with their labels", {
  # (tflspec_v1 as tflspec reads it: the kind from its kinds table, the
  # style definitions left out)
  src <- system.file("series", "tflspec_v1", package = "tflspec")
  skip_if_not(dir.exists(file.path(src, "templates")) &&
                file.exists(file.path(src, "templates", "standard.yml")), "a tflspec with no series styles")
  lister <- function() data.frame(name = "tflspec_v1", label = "tflspec", released = NA, path = src,
                                  source = "package")
  x <- .tpl_series_templates(lister)
  kind <- stats::setNames(x$kind, x$name)
  expect_identical(unname(kind[c("tflspec_v1/tflspec_summary", "tflspec_v1/tflspec_listing",
                                 "tflspec_v1/km_simple")]), c("table", "listing", "figure"))
  expect_false(any(c("tflspec_v1/standard", "tflspec_v1/standard_table", "tflspec_v1/small_listing") %in% x$name))
  expect_true(all(nzchar(x$label)))
  # a file tflspec does not read as a definition: its own lines (a
  # `figure:` a figure), listed with its label
  d <- tempfile("series")
  dir.create(file.path(d, "demo_v1", "templates"), recursive = TRUE)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  w <- function(f, x) writeLines(x, file.path(d, "demo_v1", "templates", f))
  w("km.yml", c("template: km", "label: KM curves", "figure: km_curves"))
  w("dm.yml", c("# demo", "template: dm", "label: Demographics", "params: {}"))
  lister2 <- function() data.frame(name = c("demo_v1", "demo_v1"), label = "Demo", released = NA,
                                   path = file.path(d, "demo_v1"), source = c("option", "package"))
  x <- .tpl_series_templates(lister2)
  expect_identical(x$name, c("demo_v1/dm", "demo_v1/km"))
  expect_identical(x$kind, c("table", "figure"))
  expect_identical(x$label, c("Demographics", "KM curves"))
  expect_identical(.tpl_desc_of("demo_v1/km", x), "KM curves")
  expect_identical(.tpl_desc_of("demog", x), .tpl_desc[["demog"]])
  expect_identical(.tpl_desc_of("no/such", x), "")
  # (no series, or a tflspec without them: none)
  expect_identical(nrow(.tpl_series_templates(NULL)), 0L)
  expect_identical(nrow(.tpl_series_templates(function() stop("no"))), 0L)
  # (a name with "/" as a part of an input's id)
  expect_identical(.tpl_id_part("demo_v1/dm"), "demo_v1_dm")
})

test_that("the templates of a kind nobody has are an empty list too", {
  x <- .tpl_list("no-such-kind")
  expect_identical(names(x), c("name", "kind"))
  expect_identical(nrow(x), 0L)
})

test_that("parameters tflspec gives without names are named by their own name", {
  testthat::local_mocked_bindings(
    tfl_template_params = function(name) list(list(name = "by"), list(name = "data")),
    .package = "tflspec")
  expect_identical(names(.tpl_params("whatever")), c("by", "data"))
})

test_that("a template tflspec does not know has no parameters", {
  testthat::local_mocked_bindings(tfl_template_params = function(name) stop("unknown"),
                                  .package = "tflspec")
  expect_identical(.tpl_params("whatever"), list())
})

# ---- the study's data -----------------------------------------------------------

test_that("a study's data: the data frames of its .rds files, once; the rest left out", {
  expect_identical(.tpl_data_cols(NULL), list())
  root <- tempfile("tpl-gaps-root")
  dir.create(file.path(root, "data", "adam"), recursive = TRUE)
  saveRDS(data.frame(USUBJID = "1", AGE = 50), file.path(root, "data", "adam", "adsl.rds"))
  saveRDS(data.frame(USUBJID = "1", AEDECOD = "Headache"), file.path(root, "data", "adae.RDS"))
  saveRDS(1:3, file.path(root, "data", "numbers.rds"))
  writeLines("not an rds file", file.path(root, "data", "broken.rds"))
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  out <- .tpl_data_cols(root)
  expect_setequal(names(out), c("ADSL", "ADAE"))
  expect_identical(names(out$ADSL), c("USUBJID", "AGE"))
  # read once: a file added later is not seen
  saveRDS(data.frame(X = 1), file.path(root, "data", "late.rds"))
  expect_setequal(names(.tpl_data_cols(root)), c("ADSL", "ADAE"))
})

# ---- the input a parameter gets -------------------------------------------------

test_that("a variable-like default is a column name in capitals", {
  expect_true(.tpl_is_varlike(c("AGE", "SEX_1")))
  expect_false(.tpl_is_varlike("age"))
  expect_false(.tpl_is_varlike(character()))
  expect_false(.tpl_is_varlike(c(a = "AGE")))
  expect_false(.tpl_is_varlike(1))
})

test_that("an argument with no declared type: guessed from its default and doc", {
  # column names: one is a var, several (or a known name) are vars
  expect_identical(.tpl_type(tpl_prm(default = c("AGE", "SEX"))), "vars")
  expect_identical(.tpl_type(tpl_prm(name = "continuous", default = "AGE")), "vars")
  expect_identical(.tpl_type(tpl_prm(default = "AGE")), "var")
  expect_identical(.tpl_type(tpl_prm(default = "AGE"), columns = c("AGE", "SEX")), "var")
  # not a column of the data: just a text
  expect_identical(.tpl_type(tpl_prm(default = "AGE"), columns = "SEX"), "text")
  # no default: the doc says whether it is a variable
  expect_identical(.tpl_type(tpl_prm(doc = "The variable to count")), "var")
  expect_identical(.tpl_type(tpl_prm(doc = "A flag column")), "var")
  expect_identical(.tpl_type(tpl_prm(doc = "Anything else")), "text")
  expect_identical(.tpl_type(tpl_prm()), "text")
  # text defaults: one a text, several chips
  expect_identical(.tpl_type(tpl_prm(default = "n (%)")), "text")
  expect_identical(.tpl_type(tpl_prm(default = c("n", "mean"))), "chips")
  # what is left (named, or several numbers): a small table
  expect_identical(.tpl_type(tpl_prm(default = c(AGE = "Age"))), "list")
  expect_identical(.tpl_type(tpl_prm(default = c(1, 2))), "list")
})

test_that("a declared type tflspec does not know is a text", {
  expect_identical(.tpl_type(tpl_prm(type = "something-new")), "text")
  expect_identical(.tpl_type(tpl_prm(type = "choice", multiple = TRUE)), "choices")
})

test_that("a levels argument with no variable to look at has no levels", {
  expect_identical(.tpl_levels_of(list(of = ""), list(), list()), NA_character_)
  expect_identical(.tpl_levels_of(list(), list(), list()), NA_character_)
  # the other argument has no value and no default
  expect_identical(.tpl_levels_of(list(of = "by"), list(by = list(name = "by")), list()),
                   NA_character_)
  d <- list(ADSL = data.frame(ARM = "A"))
  expect_identical(.tpl_levels(d, NA_character_), character())
  expect_identical(.tpl_levels(d, ""), character())
  expect_identical(.tpl_levels(d, "NOPE"), character())
})

# ---- the lines of a list argument -----------------------------------------------

test_that("a list argument's fields: its own, else name and text", {
  expect_identical(.tpl_list_fields(list(fields = c("vars", "label"))), c("vars", "label"))
  expect_identical(.tpl_list_fields(list()), c("name", "text"))
})

test_that("a list that the lines cannot hold is not written as lines", {
  named <- list(name = "labels", type = "list")
  rec <- list(name = "columns", type = "list", multiple = TRUE, fields = c("vars", "label"))
  expect_identical(.tpl_list_text(NULL, named), "")
  expect_identical(.tpl_list_text(list(), rec), "")
  # records: not a list, a record that is not one, a field the template has not
  expect_null(.tpl_list_text(c(vars = "A"), rec))
  expect_null(.tpl_list_text(list("A"), rec))
  expect_null(.tpl_list_text(list(list(zzz = "A")), rec))
  # a cell of a bar or a name, or a missing cell
  expect_null(.tpl_list_text(list(list(vars = "a|b")), rec))
  expect_null(.tpl_list_text(list(list(vars = c(a = "x"))), rec))
  expect_identical(.tpl_list_text(list(list(vars = "A")), rec), "A")
  # named values: unnamed, a bar in a name or in a value
  expect_null(.tpl_list_text(c("a", "b"), named))
  expect_null(.tpl_list_text(stats::setNames(c("a", "b"), c("x", "")), named))
  expect_null(.tpl_list_text(c("x|y" = "a"), named))
  expect_null(.tpl_list_text(c(x = "a\nb"), named))
})

test_that("the lines read back: numbers, flags, blank cells and no lines at all", {
  named <- list(name = "labels", type = "list")
  rec <- list(name = "columns", type = "list", multiple = TRUE, fields = c("vars", "label", "width"))
  expect_null(.tpl_list_parse("", named))
  expect_null(.tpl_list_parse(" \n  \n", rec))
  expect_null(.tpl_list_parse(NULL, named))
  # lines with no name are dropped, the rest kept; a name with an empty value
  # cell is not given (never "": the rule of an empty field)
  expect_null(.tpl_list_parse("| text only", named))
  expect_identical(.tpl_list_parse("AGE | Age (years)\n| lost\nSEX", named),
                   c(AGE = "Age (years)"))
  expect_null(.tpl_list_parse("SEX\nAGE | ", named))
  # a text with a bar in it keeps its later cells
  expect_identical(.tpl_list_parse("A | b | c", named), c(A = "b | c"))
  r <- .tpl_list_parse("USUBJID | Subject | 12\nAETERM, AEDECOD | | 2.5\nX | Flag | TRUE", rec)
  expect_identical(r[[1L]], list(vars = "USUBJID", label = "Subject", width = 12L))
  # a blank cell is not a field; a decimal is a number; several values a vector
  expect_identical(r[[2L]], list(vars = c("AETERM", "AEDECOD"), width = 2.5))
  expect_identical(r[[3L]]$width, TRUE)
  # more cells than fields: the rest is ignored
  expect_identical(.tpl_list_parse("A | B | 1 | extra", rec)[[1L]],
                   list(vars = "A", label = "B", width = 1L))
})

# ---- what an input gives --------------------------------------------------------

test_that("a value shown on one line", {
  expect_identical(.tpl_show(NULL), "NULL")
  expect_identical(.tpl_show("n (%)"), "n (%)")
  expect_identical(.tpl_show(c("a", "b")), "[a, b]")
  expect_identical(.tpl_show(c(x = "a")), "{x: a}")
  expect_identical(.tpl_show(1:3), "[1, 2, 3]")
})

test_that("an input's value as the argument: flags, numbers, vectors, texts", {
  expect_null(.tpl_value(NULL, "text"))
  expect_true(.tpl_value(TRUE, "flag"))
  expect_false(.tpl_value(FALSE, "flag"))
  expect_identical(.tpl_value("2.5", "number"), 2.5)
  expect_null(.tpl_value("abc", "number"))
  expect_null(.tpl_value(character(), "number"))
  expect_identical(.tpl_value(c("A", " ", "B"), "vars"), c("A", "B"))
  expect_identical(.tpl_value(c("n", "mean"), "chips"), c("n", "mean"))
  expect_null(.tpl_value(c("", " "), "choices"))
  # a levels argument of one value takes the first; several (multiple) all
  expect_identical(.tpl_value(c("Y", "N"), "levels", list(multiple = FALSE)), "Y")
  expect_identical(.tpl_value(c("Y", "N"), "levels", list(multiple = TRUE)), c("Y", "N"))
  expect_identical(.tpl_value("  Title  ", "text"), "Title")
  expect_null(.tpl_value("   ", "text"))
  expect_identical(.tpl_value("AGE | Age", "list", list(name = "labels")), c(AGE = "Age"))
})

# ---- the report's data steps ----------------------------------------------------

test_that("a join that is the report's own stays; one the population no longer says is stale", {
  f <- list(dataset = "ADSL", join = TRUE, join_dataset = "ADSL", join_where = "")
  # the population has no dataset: no join wanted, but the report has one
  expect_true(.tpl_join_stale(f, list(dataset = "", where = "")))
  # no population: the join is the report's own
  expect_false(.tpl_join_stale(f, NULL))
  # no join in the report, one wanted
  g <- utils::modifyList(f, list(join = FALSE))
  expect_true(.tpl_join_stale(g, list(dataset = "ADSL", where = "SAFFL == \"Y\"")))
  expect_false(.tpl_join_stale(g, list(dataset = "", where = "")))
})

# ---- a report in the spec -------------------------------------------------------

test_that("a report's file with the template and arguments set, in the template's order", {
  skip_on_cran()
  p <- tpl_sample_planner()
  p <- .spec_add_output(p, tpl_demog_output(), population = "SAF")
  o <- .tpl_output(p, "T-99", list(zzz = 1, population = "ENR"), name = "disposition")
  expect_identical(o$template$name, "disposition")
  # (the analysis set is the template's argument, A2-T: the report's old
  # `common: population` goes, the set written once)
  expect_identical(names(o$template$args), c("population", "zzz"))
  expect_identical(o$template$args$population, "ENR")
  expect_null(o$common)
  # the name kept when none is given
  expect_identical(.tpl_output(p, "T-99", list())$template$name, "demog")
})

test_that("what tflspec filled from the study: nothing for a report that is not there", {
  skip_on_cran()
  p <- tpl_sample_planner()
  expect_null(.tpl_filled(p, "T-NOPE"))
})

test_that("a report added with a section, and one added twice is refused", {
  skip_on_cran()
  p <- tpl_sample_planner()
  q <- .spec_add_output(p, tpl_demog_output(), label = "Demographics", section = "Safety",
                        population = "SAF")
  entry <- Filter(function(e) identical(e$id, "T-99"), q$spec$study$toc$outputs)[[1L]]
  expect_identical(entry$section, "Safety")
  expect_identical(entry$label, "Demographics")
  expect_identical(entry$population, "SAF")
  expect_identical(.tpl_of(q, "T-99")$name, "demog")
  expect_error(.spec_add_output(q, tpl_demog_output()), "already on the list")
})

test_that("a population said again, or none where there was none, changes nothing", {
  skip_on_cran()
  p <- .spec_add_output(tpl_sample_planner(), tpl_demog_output(), population = "SAF")
  expect_identical(.spec_set_toc_population(p, "T-99", "SAF"), p)
  q <- .spec_add_output(tpl_sample_planner(), tpl_demog_output("T-98"))
  expect_identical(.spec_set_toc_population(q, "T-98", NA_character_), q)
})

# ---- the timing trace -----------------------------------------------------------

test_that("the trace says each step with its time, only when asked", {
  old <- options(tflplanner.tpl_trace = TRUE, tflplanner.tpl_slow = 0)
  on.exit(options(old), add = TRUE)
  expect_message(.tpl_trace("asked", start = TRUE), "\\[tpl\\] +[0-9.]+ s  asked")
  expect_message(.tpl_trace("drawn"), "\\[tpl\\] +[0-9.]+ s  drawn")
  options(tflplanner.tpl_trace = NULL)
  expect_no_message(.tpl_trace("quiet"))
})

test_that("a slow machine is made: each drawing step waits, the first call does not", {
  old <- options(tflplanner.tpl_trace = NULL, tflplanner.tpl_slow = 0.2)
  on.exit(options(old), add = TRUE)
  expect_lt(system.time(.tpl_trace("asked", start = TRUE))[["elapsed"]], 0.15)
  expect_gte(system.time(.tpl_trace("drawn"))[["elapsed"]], 0.15)
})

# ---- the program's verbs and call -----------------------------------------------

test_that("the verbs after a template's call: the ones its program has", {
  skip_on_cran()
  p <- .spec_add_output(tpl_sample_planner(), tpl_demog_output(), population = "SAF")
  # a report that is not there, or is not a template report: none
  expect_identical(.tpl_code_fns(p, "T-NOPE"), character())
  code_id <- names(Filter(function(o) is.null(o$template), p$spec$outputs))[1L]
  skip_if(is.na(code_id), "the sample study has no code report")
  expect_identical(.tpl_code_fns(p, code_id), character())
})

# demog's study items: in its call with tflspec#780 (tfl_tpl(study = )), none with #764
.demog_study_fns <- if ("study" %in% names(formals(tflspec::tfl_tpl))) {
  c("plan_cells", "plan_stub", "plan_style")
} else character()

test_that("the verbs after a template's call in the program tflspec writes now", {
  skip_on_cran()
  # (demog and summary take the study standard's verbs as their arguments,
  # tflspec#764 / #785, in their call's `study = list(` (tflspec#780), and
  # their programs have none after the call)
  o <- tflspec::tfl_output("T-99", "table", common = list(population = "SAF"),
                           template = list(name = "summary",
                                         args = list(by = "TRT01A", continuous = "AGE", categorical = "SEX")))
  p <- .spec_add_output(tpl_sample_planner(), o, population = "SAF")
  expect_identical(.tpl_code_fns(p, "T-99"), .demog_study_fns)
  q <- .spec_add_output(tpl_sample_planner(), tpl_demog_output(), population = "SAF")
  # (demog's study items are in its call, `study = list(`, tflspec#780: the
  # verbs of those, from the template record; none with tflspec#764)
  expect_identical(.tpl_code_fns(q, "T-99"), .demog_study_fns)
})

test_that("a program with no template call, or that tflspec cannot make, has no verbs", {
  skip_on_cran()
  p <- .spec_add_output(tpl_sample_planner(), tpl_demog_output(), population = "SAF")
  testthat::local_mocked_bindings(tfl_content_code = function(...) c("plan_cells(x)", "plan_labels(y)"),
                                  .package = "tflspec")
  expect_identical(.tpl_code_fns(p, "T-99"), .demog_study_fns)
  testthat::local_mocked_bindings(
    tfl_content_code = function(...) c("tpl_demog(x)", "  plan_cells(x)", "not a verb", "plan_labels(y)"),
    .package = "tflspec")
  # (the call's own items first, those the lines after it say again counted
  # there: the lines' verbs last, in their order)
  expect_identical(.tpl_code_fns(p, "T-99"),
                   c(setdiff(.demog_study_fns, c("plan_cells", "plan_labels")), "plan_cells", "plan_labels"))
  testthat::local_mocked_bindings(tfl_content_code = function(...) stop("cannot"),
                                  .package = "tflspec")
  expect_identical(.tpl_code_fns(p, "T-99"), .demog_study_fns)
})

test_that("a template's name in a report's file, and its call in the program", {
  expect_identical(.tpl_spec_name(list(template = list(name = "demog"))), "demog")
  expect_null(.tpl_spec_name(list(template = list(args = list()))))
  expect_null(.tpl_spec_name(list(template = "km_simple")))
  expect_null(.tpl_spec_name(list()))
  expect_identical(.tpl_call_name("demog"), "tfl_tpl()")
  # (one form whatever the template, the name not repeated: #751 item 7)
  expect_identical(.tpl_call_name("no_such_template"), "tfl_tpl()")
  expect_identical(.tpl_call_name("tflspec_v1/tflspec_summary"), "tfl_template_resolve()")
  # (data_id, the analysis data's id, is drawn in the data step)
  expect_identical(.tpl_arg_section("demog", "data_id"), "data")
  expect_identical(.tpl_arg_section("stf_t02_demog", "data_id"), "data")
  expect_identical(.tpl_arg_section("no_such_template", "data_id"), "data")
})

test_that("a template's analysis set is its argument, in the data step: none takes it from the report's population (A2-T)", {
  # (demog's and stf_t02_demog's a shown argument now, tflspec#984)
  expect_false(.tpl_pop_of_report(.tpl_params("demog")))
  expect_false(.tpl_pop_of_report(.tpl_params("stf_t02_demog")))
  expect_identical(.tpl_arg_section("demog", "population"), "data")
  expect_false(.tpl_pop_of_report(.tpl_params("hierarchical")))
  expect_false(.tpl_pop_of_report(.tpl_params("km")))
  expect_false(.tpl_pop_of_report(list()))
  # (demog's has the template's default, SAF: not empty; disposition's none)
  expect_identical(.tpl_missing("demog", list(by = "TRT01A")), character())
  expect_identical(.tpl_missing("demog", list()), "by")
  expect_true("population" %in% .tpl_missing("disposition", list(by = "TRT01A")))
})

test_that("a table field's column choices are the template's data's, not every dataset's (gui-checks-1 D3)", {
  data <- list(ADSL = data.frame(USUBJID = "1", AGE = 1, SEX = "F"),
               ADAE = data.frame(USUBJID = "1", AEDECOD = "x"))
  # a template's data id is its dataset's columns; a name the study lacks, all
  expect_identical(.tpl_columns(data, "adsl_sub"), c("USUBJID", "AGE", "SEX"))
  expect_identical(.tpl_columns(data, "ADAE"), c("USUBJID", "AEDECOD"))
  expect_identical(.tpl_columns(data, NULL), c("USUBJID", "AGE", "SEX", "AEDECOD"))
  expect_identical(.tpl_columns(data, "ADVS"), c("USUBJID", "AGE", "SEX", "AEDECOD"))
  # tflspec_v1/tflspec_summary's labels (map<column,string>, choices vars(adsl_sub)),
  # the card's dataset none: ADSL's
  labels <- list(name = "labels", def = list(type = "map<column,string>", input = "table",
                                             choices = "vars(adsl_sub)"))
  ctx <- .tpl_table_ctx(data, NULL, args = list(), params = list(labels = labels))
  expect_identical(ctx$vars("adsl_sub"), c("USUBJID", "AGE", "SEX"))
  spec <- .tpl_table_spec(labels, ctx, NULL, "en")
  ch <- unlist(spec$choices)
  expect_true("AGE" %in% ch)
  expect_false("AEDECOD" %in% ch)
})

test_that("a study's own style (compact) is read from its copy of the series: no template, never the default", {
  skip_on_cran()
  local_home()
  p <- add_output(new_planner(), "T1", type = "table")
  s <- suppressMessages(new_study("TPL1", planner = p))
  root <- file.path(.series_copy_root(s$path), "tflspec_v1", "templates")
  # (named to sort first: the old default choice of a table)
  writeLines(c("name: aaa_compact", "label: Compact table", "extends: standard_table",
               "page:", "  rtf_page: {margin_top_in: 0.5}"),
             file.path(root, "aaa_compact.yml"))
  fl <- file.path(root, "aaa_compact.yml")
  # read from the installed series, it is no definition at all: not a style
  expect_false(isTRUE(.tpl_series_head("tflspec_v1/aaa_compact", fl)$style))
  expect_true(isTRUE(.tpl_series_head("tflspec_v1/aaa_compact", fl, s$path)$style))
  x <- .tpl_list("table", s$path)
  expect_false("tflspec_v1/aaa_compact" %in% x$name)
  expect_false(any(c("tflspec_v1/standard", "tflspec_v1/standard_table") %in% x$name))
  expect_true("tflspec_v1/tflspec_summary" %in% x$name)
  # (the default choice, the first of the list, is a template)
  expect_false(grepl("compact|standard|small", x$name[1L]))
})
