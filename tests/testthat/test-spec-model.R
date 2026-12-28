# The study's model is its YAML spec; the sheets are a view of it (#407 B1)

skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

model_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))
}

spec_md5 <- function(root) {
  f <- .spec_files_yaml(root)
  stats::setNames(unname(tools::md5sum(file.path(root, f))), f)
}

changed_files <- function(a, b) {
  k <- union(names(a), names(b))
  k[!vapply(k, function(x) identical(a[x], b[x]), NA)]
}

test_that("an opened study holds its spec, in step with the sheets' view", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  sp <- s$planner$spec
  expect_s3_class(sp$study, "tfl_study_spec")
  expect_setequal(names(sp$outputs), s$planner$outputs$output_id)
  expect_true(all(vapply(sp$outputs, inherits, NA, "tfl_output")))
  expect_identical(sp$where[["T-14-1-1"]], "spec/outputs/T-14-1-1.yml")
  expect_true(all(c(.study_file(), "spec/toc.yml") %in% names(sp$text)))
  expect_true(.same_planner(sp$base, s$planner))
  # the view made from the spec is the sheets the screens read
  v <- .planner_from_spec(sp$study, sp$outputs)
  expect_identical(v$sheets$tables, s$planner$sheets$tables)
  expect_identical(v$outputs, .planner_body(s$planner)$outputs)
  # the spec is not part of what is compared or kept
  expect_null(.state_of(s)$planner$spec)
  expect_true(.same_planner(s$planner, .planner_body(s$planner)))
})

test_that("opened and saved with no change, no spec file is written", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  m0 <- spec_md5(s$path)
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  s <- suppressMessages(save_study(s, home = home))
  expect_identical(changed_files(m0, spec_md5(s$path)), character())
  y <- s$files[grepl("\\.ya?ml$", s$files$file), ]
  expect_true(all(y$status == "unchanged"))
})

test_that("an edit of one report's sheet rows writes that report's file only", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  m0 <- spec_md5(s$path)
  id <- "T-14-1-1"
  d <- sheet_rows(s$planner, "tables", id)
  d$output_id <- NULL
  d$note <- "an edit"
  s$planner <- set_sheet_rows(s$planner, "tables", id, d)
  s <- suppressMessages(save_study(s, home = home))
  expect_identical(changed_files(m0, spec_md5(s$path)), "spec/outputs/T-14-1-1.yml")
  # the spec in memory follows, in step again
  expect_true(.same_planner(s$planner$spec$base, s$planner))
  expect_identical(s$planner$spec$text[["spec/outputs/T-14-1-1.yml"]],
                   readLines(file.path(s$path, "spec/outputs/T-14-1-1.yml"), encoding = "UTF-8"))
  # and reads back as saved
  s2 <- suppressMessages(open_study("SAMPLE-01", home = home))
  expect_identical(sheet_rows(s2$planner, "tables", id)$note[1L], "an edit")
})

test_that("what the sheets cannot hold stays in a report the edits do not touch", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  # a page key with no sheet (a figure call's argument), written straight into one report's spec
  o <- s$planner$spec$outputs[["T-14-3-1"]]
  o$page$rtf_figures$render_dpi <- 300L
  s$planner <- .spec_set_output(s$planner, "T-14-3-1", o)
  expect_identical(s$planner$spec$outputs[["T-14-3-1"]]$page$rtf_figures$render_dpi, 300L)
  # an edit of another report through its sheets
  d <- sheet_rows(s$planner, "tables", "T-14-1-1")
  d$output_id <- NULL
  d$note <- "another edit"
  s$planner <- set_sheet_rows(s$planner, "tables", "T-14-1-1", d)
  m0 <- spec_md5(s$path)
  s <- suppressMessages(save_study(s, home = home))
  expect_setequal(changed_files(m0, spec_md5(s$path)),
                  c("spec/outputs/T-14-1-1.yml", "spec/outputs/T-14-3-1.yml"))
  back <- tflspec::tfl_read_output(file.path(s$path, "spec/outputs/T-14-3-1.yml"))
  expect_identical(back$page$rtf_figures$render_dpi, 300L)
  # the programs as the files say them, the study opened again (a planner
  # with no spec writes from the sheets, which hold no study look since
  # tflspec#1078: not the same program)
  o2 <- suppressMessages(open_study("SAMPLE-01", home = home))
  expect_identical(program_code(s$planner, "T-14-3-1"), program_code(o2$planner, "T-14-3-1"))
})

test_that("an edit of a report's sheets keeps what only its spec holds (#415)", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  id <- "T-14-3-1"
  rel <- "spec/outputs/T-14-3-1.yml"
  # a content argument and a page key with no sheet, written into the spec
  o <- s$planner$spec$outputs[[id]]
  k <- which(vapply(o$content, function(i) i$fn, "") == "table_plan")
  o$content[[k]]$args$kept_arg <- "kept"
  o$page$rtf_figures$render_dpi <- 300L
  s$planner <- .spec_set_output(s$planner, id, o)
  # (a) the same report's ARD sheet and page sheet edited, then saved
  a <- ard_rows(s$planner, "analyses", id)
  a$output_id <- NULL
  a$label <- "An edited label"
  s$planner <- set_ard_rows(s$planner, "analyses", id, a)
  f <- sheet_rows(s$planner, "footer", id)
  f$output_id <- NULL
  f$left <- "An edited footnote."
  s$planner <- set_sheet_rows(s$planner, "footer", id, f)
  m0 <- spec_md5(s$path)
  s <- suppressMessages(save_study(s, home = home))
  expect_identical(changed_files(m0, spec_md5(s$path)), rel)
  back <- tflspec::tfl_read_output(file.path(s$path, rel))
  # the edits are in
  expect_identical(back$ard$analyses[[1L]]$label, "An edited label")
  expect_identical(back$page$footer[["1"]]$left, "An edited footnote.")
  # and what only the spec held is kept
  expect_identical(back$content[[k]]$args$kept_arg, "kept")
  expect_identical(back$page$rtf_figures$render_dpi, 300L)
  # the other parts as they were
  expect_identical(back$content[-k], o$content[-k])
  expect_identical(back$codelists, o$codelists)
  # saved again with no change: no file written
  m1 <- spec_md5(s$path)
  s <- suppressMessages(save_study(s, home = home))
  expect_identical(changed_files(m1, spec_md5(s$path)), character())
})

test_that("a draft keeps what only the spec holds, and gives it back (#415)", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  id <- "T-14-3-1"
  rel <- "spec/outputs/T-14-3-1.yml"
  # a draft of nothing changed holds no spec
  expect_null(.draft_spec_of(s))
  o <- s$planner$spec$outputs[[id]]
  k <- which(vapply(o$content, function(i) i$fn, "") == "table_plan")
  o$content[[k]]$args$kept_arg <- "kept"
  s$planner <- .spec_set_output(s$planner, id, o)
  # then the same report's page sheet edited (not yet in the spec)
  f <- sheet_rows(s$planner, "footer", id)
  f$output_id <- NULL
  f$left <- "An edited footnote."
  s$planner <- set_sheet_rows(s$planner, "footer", id, f)
  .write_draft(s, home)
  d <- .read_draft("SAMPLE-01", home)
  expect_false(is.null(d$planner$spec))
  expect_identical(d$planner$spec$outputs[[id]]$content[[k]]$args$kept_arg, "kept")
  # taken back (as the app does) and saved: both are in the file
  d$planner <- .study_spec_keys(d$planner)
  m0 <- spec_md5(d$path)
  d <- suppressMessages(save_study(d, home = home))
  expect_identical(changed_files(m0, spec_md5(d$path)), rel)
  back <- tflspec::tfl_read_output(file.path(d$path, rel))
  expect_identical(back$content[[k]]$args$kept_arg, "kept")
  expect_identical(back$page$footer[["1"]]$left, "An edited footnote.")
  # a report removed in the spec stays removed
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  s$planner <- .spec_set_output(s$planner, "T-14-1-2", NULL)
  .write_draft(s, home)
  d <- .read_draft("SAMPLE-01", home)
  expect_false("T-14-1-2" %in% names(d$planner$spec$outputs))
  expect_false("T-14-1-2" %in% d$planner$outputs$output_id)
})

test_that("a three-way merge keeps the spec's own keys and takes the edits", {
  spec <- list(a = 1, b = list(x = 1, y = 2), only = "s")
  was <- list(a = 1, b = list(x = 1))
  now <- list(b = list(x = 3), c = 4)
  # a removed, b$x changed, c added, b$y and only kept
  expect_identical(.merge3(spec, was, now), list(b = list(x = 3, y = 2), c = 4, only = "s"))
  # unchanged by the edits: the spec's
  expect_identical(.merge3(spec, was, was), spec)
  # a sequence changed: the edits' whole
  expect_identical(.merge3(list(1, 2), list(1), list(3)), list(3))
})

test_that("a report written into the spec has its view made again", {
  skip_on_cran()
  s <- model_sample()
  id <- "T-14-1-1"
  o <- s$planner$spec$outputs[[id]]
  p <- .spec_set_output(s$planner, id, o)
  # the same report: the same view
  expect_identical(.planner_body(p)$sheets, .planner_body(s$planner)$sheets)
  expect_identical(p$outputs, s$planner$outputs)
  # its set changed in the spec (where its data says it, A2-T:
  # tfl_set_report_set(); a top-level `population:` is an old form):
  # the report list says it
  o <- tflspec::tfl_set_report_set(o, "ENR")
  p <- .spec_set_output(s$planner, id, o)
  expect_identical(tflspec::tfl_report_set(.spec_output(p, id)), "ENR")
  expect_identical(p$outputs$population[p$outputs$output_id == id], "ENR")
  expect_true(.same_planner(p$spec$base, p))
  expect_error(.spec_set_output(.planner_body(s$planner), id, o), "no YAML spec")
})

test_that("a planner with no spec is written whole, and gets one", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  s$planner <- .planner_body(s$planner)
  m0 <- spec_md5(s$path)
  s <- suppressMessages(save_study(s, home = home))
  expect_false(is.null(s$planner$spec))
  expect_setequal(names(s$planner$spec$outputs), s$planner$outputs$output_id)
  # the sample's files are what the bridge writes of it, but defaults.yml's
  # study-level `codelists:` / `adam_meta:` (the bridge has none: tflspec#857)
  # (and study.yml's own words: the tables' view cannot tell the company's tokens, which
  # a new study keeps in options.yml, from the study's own, so a planner with no object
  # writes them to study.yml too -- the object of every planner, step 7, ends that)
  expect_identical(setdiff(changed_files(m0, spec_md5(s$path)), c("spec/defaults.yml", "study.yml")), character())
})

test_that("a report's items say where each argument comes from (#417)", {
  skip_on_cran()
  s <- model_sample()
  p <- s$planner
  x <- .spec_items(p, "T-14-1-1")
  fns <- vapply(x$items, function(it) it$fn, "")
  expect_true(all(c("table_plan", "normalize_ard", "plan_cells") %in% fns))
  expect_identical(vapply(x$own, function(it) it$fn, "")[1L], "table_plan")
  # a named-dots verb key by key; any other verb the layer's whole
  pc <- x$items[[match("plan_cells", fns)]]
  expect_identical(pc$arg_from[["categorical"]], "defaults")
  expect_identical(pc$arg_from[["continuous"]], "own")
  expect_identical(pc$below$fn, "plan_cells")
  st <- x$items[[match("plan_stub", fns)]]
  expect_true(all(st$arg_from == "defaults"))
  tp <- x$items[[match("table_plan", fns)]]
  expect_true(all(tp$arg_from == "own"))
  expect_null(tp$below)
  # T-14-3-1's normalization is its own
  y <- .spec_items(p, "T-14-3-1")
  na <- Filter(function(it) identical(it$fn, "normalize_ard"), y$items)[[1L]]
  expect_identical(na$from, "own")
  expect_true("hierarchy" %in% names(na$arg_from))
  # no spec, or no such report: NULL
  expect_null(.spec_items(.planner_body(p), "T-14-1-1"))
  expect_null(.spec_items(p, "T-99"))
  # edits of the sheets not in it yet: the items of the spec the bridge
  # writes of the view (option B, .code_spec()), the same cards
  d <- sheet_rows(p, "tables", "T-14-1-1")
  d$output_id <- NULL
  d$note <- "an edit"
  e <- .spec_items(set_sheet_rows(p, "tables", "T-14-1-1", d), "T-14-1-1")
  expect_false(is.null(e))
  expect_identical(vapply(e$items, function(it) it$fn, ""), fns)
})

test_that("a study with no report keeps its spec a tfl_study_spec (#413)", {
  home <- withr_tempdir()
  old <- options(tflplanner.home = home)
  on.exit(options(old), add = TRUE)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(new_study("Z-01", home = home))
  expect_identical(nrow(s$planner$outputs), 0L)
  expect_s3_class(s$planner$spec$study, "tfl_study_spec")
  expect_identical(.study_format(s$path), "yaml")
  # reopened and saved again: still the spec, in step
  s <- suppressMessages(open_study("Z-01", home = home))
  expect_s3_class(s$planner$spec$study, "tfl_study_spec")
  expect_length(s$planner$spec$outputs, 0L)
  s <- suppressMessages(save_study(s, home = home))
  expect_s3_class(s$planner$spec$study, "tfl_study_spec")
  expect_true(.same_planner(s$planner$spec$base, s$planner))
  # its programs are written from the spec
  expect_false(is.null(.code_spec(s$planner)))
})

test_that("a card's edit writes that report's YAML only, its content only; Revert takes it back (#417)", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  m0 <- spec_md5(s$path)
  id <- "T-14-1-1"
  rel <- "spec/outputs/T-14-1-1.yml"
  y0 <- s$planner$spec$text[[rel]]
  items <- builder_items(s$planner, id)
  it <- Filter(function(x) identical(x$fn, "plan_stub"), items)[[1L]]
  expect_identical(it$from, "defaults")
  # a card of the study's defaults changed: the item whole the report's own (Q1)
  p <- .builder_item_write(s$planner, id, "plan_stub", utils::modifyList(it$args, list(indent = 3L)))
  st <- .spec_output(p, id)
  own <- Filter(function(x) identical(x$fn, "plan_stub"), st$content)[[1L]]
  expect_identical(own$args, list(name = "row_label", heading = "", before = TRUE, indent = 3L))
  # only the report's file changes, and in it only lines of the content
  expect_identical(changed_files(s$planner$spec$text, p$spec$text), rel)
  y1 <- p$spec$text[[rel]]
  at <- grep("^content:", y1)
  expect_identical(utils::head(y1, at), utils::head(y0, at))
  # the spec and the view in step: the program is written from the YAML
  expect_false(is.null(.code_spec(p)))
  # a key-by-key verb: only the key that differs is the report's
  pc <- Filter(function(x) identical(x$fn, "plan_cells"), builder_items(p, id))[[1L]]
  p2 <- .builder_item_write(p, id, "plan_cells", utils::modifyList(pc$args, list(default = "{n}")))
  own <- Filter(function(x) identical(x$fn, "plan_cells"), .spec_output(p2, id)$content)[[1L]]
  expect_identical(own$args$default, "{n}")
  # what the sheets never held is kept: plan_filter(by =), plan_columns(cell_format =)
  p3 <- .builder_item_write(p2, id, "plan_filter", list(where = tflspec::tfl_r("n > 0"), by = "TRT01A"))
  cf <- Filter(function(x) identical(x$fn, "plan_columns"), builder_items(p3, id))[[1L]]
  p3 <- .builder_item_write(p3, id, "plan_columns",
                            c(cf$args, list(cell_format = tflspec::tfl_r("list(row_label = \"x\")"))))
  s$planner <- p3
  s <- suppressMessages(save_study(s, home = home))
  expect_identical(changed_files(m0, spec_md5(s$path)), rel)
  s2 <- suppressMessages(open_study("SAMPLE-01", home = home))
  i2 <- builder_items(s2$planner, id)
  get <- function(fn) Filter(function(x) identical(x$fn, fn), i2)[[1L]]
  expect_identical(get("plan_filter")$args$by, "TRT01A")
  expect_s3_class(get("plan_columns")$args$cell_format, "tfl_r")
  expect_identical(get("plan_stub")$args$indent, 3L)
  # Revert: the report's own item gone, the study's defaults again
  q <- .builder_item_revert(s2$planner, id, "plan_stub")
  expect_identical(Filter(function(x) identical(x$fn, "plan_stub"), builder_items(q, id))[[1L]]$from,
                   "defaults")
  expect_false("plan_stub" %in% vapply(.spec_output(q, id)$content, function(x) x$fn, ""))
})

test_that("the builder's form reads and writes the report's items: roles, labels, levels, nests (#417)", {
  skip_on_cran()
  s <- model_sample()
  p <- s$planner
  id <- "T-14-1-1"
  rel <- "spec/outputs/T-14-1-1.yml"
  st <- builder_read(p, id)
  expect_identical(st$key, "TRT01A")
  expect_identical(st$variables$variable, c("AGE", "AGEGR1", "SEX", "RACE", "ETHNIC"))
  expect_identical(st$variables$label[1L], "Age (years)")
  # unchanged: nothing written
  expect_identical(builder_write(p, id, st, was = st)$spec$text, p$spec$text)
  own_of <- function(q, fn) Filter(function(x) identical(x$fn, fn), .spec_output(q, id)$content)[[1L]]
  # a heading: plan_labels() only, in that report's file only
  st1 <- st
  st1$variables$label[1L] <- "Age, years"
  q <- builder_write(p, id, st1, was = st)
  expect_identical(changed_files(p$spec$text, q$spec$text), rel)
  y0 <- p$spec$text[[rel]]
  y1 <- q$spec$text[[rel]]
  # (the headings under `variable =`, as tflspec writes them: #358)
  expect_identical(setdiff(y1, y0), "        AGE: Age, years")
  expect_identical(own_of(q, "plan_labels")$args$variable$AGE, "Age, years")
  # (written into the spec, not the sheets: the program from the YAML)
  expect_false(is.null(.spec_items(q, id)))
  # the variables moved and an arm's order: plan_levels(variable = , TRT01A = ),
  # the headings in the new order
  st2 <- st
  st2$variables <- st$variables[c(3, 1, 2, 4, 5), ]
  rownames(st2$variables) <- NULL
  st2$arms$TRT01A <- rev(st$arms$TRT01A)
  q <- builder_write(p, id, st2, was = st)
  lv <- own_of(q, "plan_levels")$args
  expect_identical(lv$variable, c("SEX", "AGE", "AGEGR1", "RACE", "ETHNIC"))
  expect_identical(lv$TRT01A, c("Control", "Drug X"))
  expect_identical(names(own_of(q, "plan_labels")$args$variable)[1L], "SEX")
  expect_identical(builder_read(q, id)$variables$variable, st2$variables$variable)
  # the rows' layers: table_plan(rows = )
  st3 <- st
  st3$layers <- c("SEX", ".variable")
  q <- builder_write(p, id, st3, was = st)
  expect_identical(own_of(q, "table_plan")$args$rows, list(group1 = "SEX", group = "variable"))
  # a variable under another's level: plan_nest(), out of the variables' order
  p13 <- "T-14-1-3"
  s13 <- builder_read(p, p13)
  s13b <- s13
  s13b$variables$under[s13b$variables$variable == "SEX"] <- "AGEGR1: <65 years"
  q <- builder_write(p, p13, s13b, was = s13)
  o13 <- .spec_output(q, p13)$content
  ne <- Filter(function(x) identical(x$fn, "plan_nest"), o13)[[1L]]
  expect_identical(ne$args, list(SEX = list(AGEGR1 = "<65 years")))
  # (the variables' order is the ARD's, which tflspec does not write, #355:
  # no plan_levels() for it)
  expect_false("plan_levels" %in% vapply(o13, function(x) x$fn, ""))
  expect_identical(changed_files(p$spec$text, q$spec$text), "spec/outputs/T-14-1-3.yml")
  # ... and read back so: under its parent, after it
  r13 <- builder_read(q, p13)
  expect_identical(r13$variables$under[r13$variables$variable == "SEX"], "AGEGR1: <65 years")
  # a hierarchy's rows: table_plan(rows = , label = )
  m <- list(hierarchy = c("AEBODSYS", "AEDECOD"), by = "TRT01A",
            keys = list(TRT01A = c("Drug X", "Control"), AEBODSYS = character(), AEDECOD = character()))
  h <- builder_read(p, "T-14-3-1", m)
  h2 <- h
  h2$row_keys <- rev(h$row_keys)
  q <- builder_write(p, "T-14-3-1", h2, was = h)
  tp <- Filter(function(x) identical(x$fn, "table_plan"), .spec_output(q, "T-14-3-1")$content)[[1L]]
  expect_identical(tp$args$rows, list(group1 = "AEDECOD"))
  expect_identical(tp$args$label, list(label = "AEBODSYS"))
  # the variables shown: plan_filter(where = ); all shown again, no filter
  pf <- .builder_args(builder_items(p, id), "plan_filter") %||% list()
  pf$where <- tflspec::tfl_r(.hidden_vars_write("ETHNIC"))
  q <- .spec_set_items(p, id, list(list(fn = "plan_filter", args = pf, drop_empty = TRUE)))
  w <- .builder_args(builder_items(q, id), "plan_filter")$where
  expect_identical(.hidden_vars_read(.filter_where_text(w)), "ETHNIC")
  expect_identical(changed_files(p$spec$text, q$spec$text), rel)
  q2 <- .spec_set_items(q, id, list(list(fn = "plan_filter", args = list(), drop_empty = TRUE)))
  expect_null(.builder_args(builder_items(q2, id), "plan_filter"))
  expect_identical(q2$spec$text, p$spec$text)
  # empty values hidden: plan_levels(.drop_empty = )
  lv <- .builder_args(builder_items(p, id), "plan_levels")
  lv$.drop_empty <- "RACE"
  q <- .spec_set_items(p, id, list(list(fn = "plan_levels", args = lv, drop_empty = TRUE)))
  expect_identical(builder_read(q, id)$variables$variable, st$variables$variable)
  expect_identical(.builder_vars_rows(builder_items(q, id))$empty_levels[
    .builder_vars_rows(builder_items(q, id))$variable == "RACE"], "hide")
})

test_that("the builder's rows and the items' arguments: one way and back (#417)", {
  expect_identical(.role_text(c(group1 = "AEBODSYS", group = "variable")),
                   "group1 = AEBODSYS | group = variable")
  expect_identical(.role_text(NA), "NA")
  expect_identical(.role_text(NULL), NA_character_)
  expect_identical(.role_text(list(group1 = ~"Overall", group = "variable")),
                   "group1 = \"Overall\" | group = variable")
  expect_identical(.role_value("group1 = AEBODSYS | group = variable"),
                   c(group1 = "AEBODSYS", group = "variable"))
  expect_true(is.na(.role_value("NA")))
  expect_null(.role_value(NA_character_))
  v <- .role_value("group1 = \"Overall\" | group = variable")
  expect_true(inherits(v$group1, "formula"))
  expect_identical(.role_text(v), "group1 = \"Overall\" | group = variable")
  # the variables rows of items: a nested one after its parent
  its <- list(
    list(fn = "plan_levels", args = list(variable = c("AGE", "RACE", "SEX"), RACE = c("White", "Asian"),
                                         .drop_empty = "SEX")),
    list(fn = "plan_labels", args = list(AGE = "Age", subgroup = c(ALL = "All"))),
    list(fn = "plan_nest", args = list(ASIANSUB = list(RACE = "Asian"))))
  vr <- .builder_vars_rows(its)
  expect_identical(vr$variable, c("AGE", "RACE", "SEX", "ASIANSUB"))
  expect_identical(vr$order, c("1", "2", "4", "3"))
  expect_identical(vr$label, c("Age", NA, NA, NA))
  expect_identical(vr$empty_levels, c(NA, NA, "hide", NA))
  expect_identical(vr$under, c(NA, NA, NA, "RACE: Asian"))
  # nothing edited: nothing to write
  tb <- data.frame(cols = "TRT01A", rows = "group = variable", label = NA_character_,
                   keep_where = NA_character_)
  its$tp <- list(fn = "table_plan", args = list(cols = "TRT01A", rows = list(group = "variable")))
  expect_length(.builder_items_from_rows(its, tb, vr, vr), 0L)
})

test_that("the builder's cells and decimals are plan_cells(); the rounding the study's options.yml (#417)", {
  skip_on_cran()
  s <- model_sample()
  p <- s$planner
  id <- "T-14-1-1"
  rel <- "spec/outputs/T-14-1-1.yml"
  st <- builder_read(p, id)
  # the decimals the templates state are the form's
  expect_identical(st$digits[c("mean", "sd")], c(mean = 1L, sd = 2L))
  cells <- function(q) .builder_args(builder_items(q, id), "plan_cells")
  # a statistic's decimals: in the templates of the rows
  st1 <- st
  st1$digits[["mean"]] <- 2L
  q <- builder_write(p, id, st1, was = st)
  expect_identical(changed_files(p$spec$text, q$spec$text), rel)
  expect_identical(cells(q)$continuous[["Mean (SD)"]], "{mean:.2f} ({sd:.2f})")
  expect_false(is.null(.spec_items(q, id)))
  expect_identical(builder_read(q, id)$digits[["mean"]], 2L)
  # a variable's own decimals: its rows again, read back as its own
  st2 <- st
  st2$exceptions <- data.frame(variable = "AGE", statistic = "mean", digits = 3L)
  q <- builder_write(p, id, st2, was = st)
  expect_identical(cells(q)$AGE[["Mean (SD)"]], "{mean:.3f} ({sd:.2f})")
  expect_identical(builder_read(q, id)$exceptions,
                   data.frame(variable = "AGE", statistic = "mean", digits = 3L))
  # ... and taken away again
  q2 <- builder_write(q, id, st, was = builder_read(q, id))
  expect_null(cells(q2)$AGE)
  # the categorical format; the value printed
  st3 <- st
  st3$cat_format <- "nNpct"
  q <- builder_write(p, id, st3, was = st)
  expect_identical(cells(q)$categorical, "{n:.0f}/{N:.0f} ({p:.1f%})")
  # (the sample standard's `na` is a key of the cells too, after the categorical count)
  expect_identical(setdiff(names(cells(q)), "na")[1:2], c("categorical", "continuous"))
  st4 <- st
  st4$value <- "stat_fmt"
  q <- builder_write(p, id, st4, was = st)
  expect_identical(cells(q)$value, "stat_fmt")
  # the rounding: the study's spec/options.yml `rounding:` only, every report's
  q <- .spec_set_rounding(p, "r")
  expect_identical(changed_files(p$spec$text, q$spec$text), "spec/options.yml")
  expect_identical(unname(q$study[["rounding"]]), "r")
  expect_identical(.forced_rounding(q), "r")
  expect_false(is.null(.spec_items(q, id)))
  # (said once, in study_setup.R's common section, which every program
  # sources; no report's program)
  expect_true(any(grepl("rtfreporter.rounding = \"r\"",
                        study_setup_code(list(), study = .study_rounding_source(q)),
                        fixed = TRUE)))
  expect_false(any(grepl("rounding = \"r\"", program_code(q, "T-14-3-1"), fixed = TRUE)))
  # back to sas: the files as they were (the sample's options.yml as the writer writes it)
  q2 <- .spec_set_rounding(q, "sas")
  expect_identical(.forced_rounding(q2), "sas")
  expect_identical(q2$spec$text, p$spec$text)
  # the card's write of a rounding: no change of the study's (the card has
  # no shortcut to options.yml), nor of the report's (the sample's reports
  # have no plan_digits() card of the study's now: its only argument was
  # the rounding)
  expect_null(.builder_args(builder_items(p, id), "plan_digits"))
  q <- .builder_item_write(p, id, "plan_digits", list(continuous = list(mean = 1L), rounding = "r"))
  expect_identical(changed_files(p$spec$text, q$spec$text), rel)
  expect_identical(.builder_args(builder_items(q, id), "plan_digits"), list(continuous = list(mean = 1L)))
  expect_identical(.forced_rounding(q), "sas")
})

test_that(".spec_set_rounding() writes options.yml `rounding:`, never defaults.yml, study.yml or a content card (canon 12-01)", {
  skip_on_cran()
  s <- model_sample()
  p <- s$planner
  dflt <- "spec/defaults.yml"
  opt <- "spec/options.yml"
  q <- .spec_set_rounding(p, "r")
  expect_identical(changed_files(p$spec$text, q$spec$text), opt)
  expect_identical(yaml::yaml.load(paste(q$spec$text[[opt]], collapse = "\n"))$rounding, "r")
  expect_identical(sum(q$spec$text[[opt]] == "rounding: r"), 1L)
  # defaults.yml as it was: no force: block, none written
  expect_identical(q$spec$text[[dflt]], p$spec$text[[dflt]])
  y <- yaml::yaml.load(paste(q$spec$text[[dflt]], collapse = "\n"))
  expect_null(y$force)
  # no plan_digits(rounding) card in the study's content; study.yml as it was
  rd <- vapply(y$content, function(it) !is.null(it$plan_digits$rounding), NA)
  expect_false(any(rd))
  expect_identical(q$spec$text[["study.yml"]], p$spec$text[["study.yml"]])
  expect_null(yaml::yaml.load(paste(q$spec$text[["study.yml"]], collapse = "\n"))$settings$rounding)
  # the other blocks of defaults.yml kept (codelists:, adam_meta: ...), no force:
  top <- function(x) sub(":.*$", "", grep("^[A-Za-z_]+:", x, value = TRUE))
  expect_identical(sort(top(q$spec$text[[dflt]])), sort(top(p$spec$text[[dflt]])))
  expect_false("force" %in% top(q$spec$text[[dflt]]))
  # none: no options.yml; the reports' setups write the default's options() then (SR0357)
  n <- .spec_set_rounding(q, NA)
  expect_false(opt %in% names(n$spec$text))
  expect_identical(n$spec$text[[dflt]], p$spec$text[[dflt]])
  expect_identical(.forced_rounding(n), tflspec::.rounding_default())
  expect_null(n$spec$study$options$rounding)
  expect_true(any(grepl(sprintf("rtfreporter.rounding = \"%s\"", tflspec::.rounding_default()),
                        study_setup_code(list(), study = .study_rounding_source(n)), fixed = TRUE)))
  # only sas or r
  expect_error(.spec_set_rounding(p, "iec60559"), "\"sas\" or \"r\"")
  # saved and opened again: the rounding read back, study.yml without it
  home <- getOption("tflplanner.home")
  s$planner <- q
  s2 <- suppressMessages(save_study(s, home = home))
  expect_identical(tflspec::tfl_read_study_spec(s2$path)$options$rounding, "r")
  expect_null(yaml::read_yaml(file.path(s2$path, "study.yml"))$settings$rounding)
  s3 <- suppressMessages(open_study("SAMPLE-01", home = home))
  expect_identical(.forced_rounding(s3$planner), "r")
  expect_identical(unname(s3$planner$study[["rounding"]]), "r")
})

test_that("the study sheet's rounding key (the view) goes to options.yml `rounding:` through the bridge", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  m0 <- spec_md5(s$path)
  s$planner$study[["rounding"]] <- "r"
  s <- suppressMessages(save_study(s, home = home))
  expect_identical(changed_files(m0, spec_md5(s$path)), "spec/options.yml")
  expect_identical(tflspec::tfl_read_study_spec(s$path)$options$rounding, "r")
  d <- readLines(file.path(s$path, "spec", "options.yml"), encoding = "UTF-8")
  expect_identical(sum(d == "rounding: r"), 1L)
  expect_false(any(grepl("rounding: sas", d, fixed = TRUE)))
  expect_identical(.forced_rounding(s$planner), "r")
  # blank: no rounding left
  s$planner$study[["rounding"]] <- NA_character_
  s <- suppressMessages(save_study(s, home = home))
  expect_null(tflspec::tfl_read_study_spec(s$path)$options$rounding)
  f <- file.path(s$path, "spec", "options.yml")
  expect_false(file.exists(f) && any(grepl("^rounding:", readLines(f))))
})

test_that("the builder's header, order and pages are plan_col_header(), plan_sort(), plan_paginate_group() (#417)", {
  skip_on_cran()
  s <- model_sample()
  p <- s$planner
  id <- "T-14-3-1"
  rel <- "spec/outputs/T-14-3-1.yml"
  m <- list(hierarchy = c("AEBODSYS", "AEDECOD"), by = "TRT01A",
            keys = list(TRT01A = c("Drug X", "Control"), AEBODSYS = character(), AEDECOD = character()))
  arg <- function(q, fn) .builder_args(builder_items(q, id), fn)
  st <- builder_read(p, id, m)
  expect_null(st$overall_label)
  # the header's rows and back, the same item
  h <- arg(p, "plan_col_header")$header
  expect_identical(tflspec::tfl_args_to_r("plan_col_header", list(header = .header_list(.header_df(h)))),
                   tflspec::tfl_args_to_r("plan_col_header", list(header = h)))
  # a header line's text: plan_col_header(header = ) of that report only
  st1 <- st
  st1$header <- .header_df(h)
  st1$header$text[st1$header$line == "2" & st1$header$cols == "row_label"] <- "SOC"
  q <- builder_write(p, id, st1, was = st)
  expect_identical(changed_files(p$spec$text, q$spec$text), rel)
  expect_identical(arg(q, "plan_col_header")$header[[3L]]$text, "SOC")
  expect_false(is.null(.spec_items(q, id)))
  # whose {n}: plan_col_header(values = )
  st2 <- st
  st2$col_header_values <- "page"
  q <- builder_write(p, id, st2, was = st)
  expect_identical(arg(q, "plan_col_header")$values, list(n = "page"))
  # the order of each level: plan_sort(keys = )
  st3 <- st
  st3$sort[] <- c("freq", "freq")
  q <- builder_write(p, id, st3, was = st)
  expect_identical(as.vector(builder_read(q, id, m)$sort), c("freq", "freq"))
  expect_true("-n@group1" %in% arg(q, "plan_sort")$keys)
  # the outermost a page each: plan_paginate_group(col = "group1"); off: gone
  st4 <- st
  st4$row_pages <- TRUE
  q <- builder_write(p, id, st4, was = st)
  expect_identical(arg(q, "plan_paginate_group")$col, "group1")
  expect_true(builder_read(q, id, m)$row_pages)
  q2 <- builder_write(q, id, st, was = builder_read(q, id, m))
  expect_null(arg(q2, "plan_paginate_group"))
  expect_identical(q2$spec$text, p$spec$text)
})

test_that("a card's save rebuilds that report's view only, and writes that report's program only (#417)", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  p <- s$planner
  id <- "T-14-1-1"
  # the view made again for the report alone: the same as made whole
  it <- Filter(function(x) identical(x$fn, "plan_stub"), builder_items(p, id))[[1L]]
  args <- utils::modifyList(it$args, list(indent = 3L))
  q <- .builder_item_write(p, id, "plan_stub", args)
  o <- .spec_output(q, id)
  full <- .spec_set_output(p, id, o)
  expect_true(.same_planner(q, full))
  expect_identical(q$spec$base, full$spec$base)
  expect_true(identical(.planner_body(q), q$spec$base))
  # saved: that report's program written, the others' unchanged
  s$planner <- q
  s2 <- suppressMessages(save_study(s, home = home))
  progs <- s2$files[grepl("/programs/tfl/[^/]+[.]R$", s2$files$file), , drop = FALSE]
  expect_identical(basename(progs$file[progs$status == "written"]), "T-14-1-1.R")
  expect_true(any(grepl("indent = 3", readLines(progs$file[progs$status == "written"]), fixed = TRUE)))
  # the study's rounding: study_setup.R's part 2 again, the reports'
  # programs as they were (the rounding is said once, in the setup they source)
  s2$planner <- .spec_set_rounding(s2$planner, "r")
  s3 <- suppressMessages(save_study(s2, home = home))
  f <- s3$files$file[grepl("tfl/T-14-3-1[.]R$", s3$files$file)]
  expect_identical(s3$files$status[s3$files$file == f], "unchanged")
  rs <- file.path(s3$path, .study_setup_path())
  expect_true(any(grepl("rtfreporter.rounding = \"r\"", readLines(rs, encoding = "UTF-8"), fixed = TRUE)))
})

test_that("a save merges what another session saved since; nothing saved since, nothing to merge (#417)", {
  skip_on_cran()
  model_sample()
  home <- getOption("tflplanner.home")
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  it <- Filter(function(x) identical(x$fn, "plan_stub"), builder_items(s$planner, "T-14-1-1"))[[1L]]
  # one session saves an edit of T-14-1-1
  a <- s
  a$planner <- .builder_item_write(s$planner, "T-14-1-1", "plan_stub",
                                   utils::modifyList(it$args, list(indent = 3L)))
  a2 <- suppressMessages(save_study(a, base = s, home = home))
  # another, opened before it, saves an edit of T-14-3-1: both are kept
  b <- s
  na <- Filter(function(x) identical(x$fn, "normalize_ard"), builder_items(s$planner, "T-14-3-1"))[[1L]]
  b$planner <- .builder_item_write(s$planner, "T-14-3-1", "normalize_ard",
                                   utils::modifyList(na$args, list(overall = "Any event")))
  b2 <- suppressMessages(save_study(b, base = s, home = home))
  y1 <- readLines(file.path(b2$path, "spec/outputs/T-14-1-1.yml"))
  y3 <- readLines(file.path(b2$path, "spec/outputs/T-14-3-1.yml"))
  expect_true(any(grepl("indent: 3", y1, fixed = TRUE)))
  expect_true(any(grepl("overall: Any event", y3, fixed = TRUE)))
  # the first session again, from what it saved: nothing to merge, its
  # edit written, the other's kept
  a3 <- a2
  a3$planner <- .builder_item_write(a2$planner, "T-14-1-1", "plan_stub",
                                    utils::modifyList(it$args, list(indent = 4L)))
  a4 <- suppressMessages(save_study(a3, base = a2, home = home))
  expect_true(any(grepl("indent: 4", readLines(file.path(a4$path, "spec/outputs/T-14-1-1.yml")), fixed = TRUE)))
  expect_true(any(grepl("overall: Any event", readLines(file.path(a4$path, "spec/outputs/T-14-3-1.yml")), fixed = TRUE)))
})

test_that("the rounding: not on plan_digits()' card, chosen on the Study tab into options.yml rounding:, back and forth (#417, SR0359)", {
  skip_on_cran()
  s <- model_sample()
  ard <- cards::ard_stack(cards::ADSL, .by = TRT01A, cards::ard_continuous(variables = AGE),
                          cards::ard_categorical(variables = SEX))
  data <- rtfreporter::normalize_ard(ard)
  f <- .meta_file(s, "T-14-1-1")
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  saveRDS(ard_meta(ard, data), f)
  saveRDS(data, sub("[.]rds$", "_data.rds", f))
  # (the report's own plan_digits() card: the sample's study has none now)
  s$planner <- .builder_item_write(s$planner, "T-14-1-1", "plan_digits",
                                   list(continuous = list(mean = 1L, sd = 2L)))
  s <- suppressMessages(save_study(s, home = getOption("tflplanner.home")))
  rel <- file.path(s$path, "spec", "options.yml")
  d0 <- readLines(rel)
  shiny::testServer(server_for("SAMPLE-01"), {
    rv <- session$userData$rv
    bf <- session$userData$bform
    session$setInputs(target = "T-14-1-1", nav = "make", step = "content",
                      content_nav = "content", table_nav = "builder")
    session$elapse(1000)
    h <- output$builder_form$html
    # the card does not show the rounding: no field of it
    expect_false(grepl("card_plan_digits__rounding", h, fixed = TRUE))
    expect_false(grepl("rp-field-locked", h, fixed = TRUE))
    # chosen on the Study tab: the study's rounding (options.yml)
    for (v in c("r", "sas", "r")) {
      session$setInputs(rounding = v)
      session$elapse(3000)
      expect_identical(.forced_rounding(rv$p), v)
      expect_identical(unname(rv$p$study[["rounding"]]), v)
    }
    session$setInputs(save = 1)
    expect_identical(setdiff(readLines(rel), d0), "rounding: r")
    expect_identical(length(readLines(rel)), length(d0))
    expect_identical(tflspec::tfl_read_study_spec(s$path)$options$rounding, "r")
  })
})

test_that("Discard changes: the study back to its last save, its draft gone; nothing to discard, disabled (#417)", {
  skip_on_cran()
  model_sample()
  home <- getOption("tflplanner.home")
  shiny::testServer(server_for("SAMPLE-01"), {
    rv <- session$userData$rv
    session$flushReact()
    expect_match(output$discard_btn$html, "disabled", fixed = TRUE)
    saved <- rv$saved
    # a change of the study's own files (defaults.yml) and of a report
    p2 <- .spec_set_rounding(rv$p, "r")
    it <- Filter(function(x) identical(x$fn, "plan_stub"), builder_items(p2, "T-14-1-1"))[[1L]]
    rv$p <- .builder_item_write(p2, "T-14-1-1", "plan_stub", utils::modifyList(it$args, list(indent = 3L)))
    session$elapse(3000)
    expect_true(session$userData$dirty())
    expect_false(grepl("disabled", output$discard_btn$html, fixed = TRUE))
    # (its draft, as the app keeps one once the edits pause)
    d <- suppressMessages(open_study("SAMPLE-01", home = home))
    d$planner <- rv$p
    .write_draft(d, home)
    expect_true(file.exists(.draft_file("SAMPLE-01", home)))
    session$setInputs(discard = 1)
    session$setInputs(discard_ok = 1)
    session$elapse(3000)
    expect_identical(rv$p, saved)
    expect_identical(rv$p$spec$text, saved$spec$text)
    expect_false(session$userData$dirty())
    expect_false(file.exists(.draft_file("SAMPLE-01", home)))
    expect_match(output$discard_btn$html, "disabled", fixed = TRUE)
  })
})

test_that("the treatment variable is study.yml's settings: treatment: (#444)", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  m0 <- spec_md5(s$path)
  expect_identical(.study_setting(s$planner, "treatment"), NA_character_)
  s$planner$study[["treatment"]] <- "TRT01P"
  s <- suppressMessages(save_study(s, home = home))
  expect_identical(changed_files(m0, spec_md5(s$path)), "study.yml")
  y <- yaml::read_yaml(file.path(s$path, "study.yml"))
  expect_identical(y$settings$treatment, "TRT01P")
  # (the rounding is not study.yml's: options.yml rounding:)
  expect_null(y$settings$rounding)
  expect_null(y$treatment)
  # tflspec reads it (a template's by / group)
  expect_identical(tflspec::tfl_read_study_spec(s$path)$study$settings$treatment, "TRT01P")
  # opened again: the field's value; saved unchanged: nothing written
  s2 <- suppressMessages(open_study("SAMPLE-01", home = home))
  expect_identical(.study_setting(s2$planner, "treatment"), "TRT01P")
  m1 <- spec_md5(s2$path)
  s2 <- suppressMessages(save_study(s2, home = home))
  expect_identical(changed_files(m1, spec_md5(s2$path)), character())
  # blank again: gone from study.yml
  s2$planner$study[["treatment"]] <- NA_character_
  s2 <- suppressMessages(save_study(s2, home = home))
  expect_null(yaml::read_yaml(file.path(s2$path, "study.yml"))$settings$treatment)
})

test_that("a planner kept before the treatment key reads it as not set", {
  p <- new_planner()
  p$study <- p$study[c("rounding", "output_path", "program_dir")]
  expect_identical(.study_setting(p, "treatment"), NA_character_)
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  writeLines(c("study_id: X", "keys:", "  id: USUBJID"), f)
  .study_yml_own_settings(f, p$study)
  expect_identical(readLines(f), c("study_id: X", "keys:", "  id: USUBJID"))
  .study_yml_own_settings(f, c(treatment = "ARM"))
  expect_identical(yaml::read_yaml(f)$settings$treatment, "ARM")
})

# study.yml with `sd_missing: <text>` in its settings block (text: the YAML)
sd_missing_into <- function(root, text) {
  f <- file.path(root, "study.yml")
  x <- readLines(f, encoding = "UTF-8", warn = FALSE)
  at <- which(x == "settings:")[1L]
  stopifnot(!is.na(at))
  end <- at
  while (end < length(x) && grepl("^[ ]", x[end + 1L])) end <- end + 1L
  writeLines(append(x, paste0("  sd_missing: ", text), after = end), f, useBytes = TRUE)
}

test_that("settings: sd_missing survives open, an unchanged save, a rewrite of study.yml and a change of rounding", {
  skip_on_cran()
  for (case in list(list(v = "NA", y = "\"NA\""), list(v = "", y = "''"),
                    list(v = "-", y = "\"-\""))) {
    s <- model_sample()
    home <- getOption("tflplanner.home")
    sd_missing_into(s$path, case$y)
    expect_identical(tflspec::tfl_read_study_spec(s$path)$study$settings$sd_missing, case$v)
    s <- suppressMessages(open_study("SAMPLE-01", home = home))
    expect_identical(s$planner$study[["sd_missing"]], case$v)
    # saved unchanged: nothing written
    m0 <- spec_md5(s$path)
    s <- suppressMessages(save_study(s, home = home))
    expect_identical(changed_files(m0, spec_md5(s$path)), character())
    # a change that rewrites study.yml (the treatment variable), and of the
    # rounding (options.yml rounding:): the value stays
    s$planner$study[["treatment"]] <- "TRT01P"
    s$planner$study[["rounding"]] <- "r"
    s <- suppressMessages(save_study(s, home = home))
    expect_true(all(c("study.yml", "spec/options.yml") %in% changed_files(m0, spec_md5(s$path))))
    y <- yaml::read_yaml(file.path(s$path, "study.yml"))
    expect_identical(y$settings$sd_missing, case$v)
    expect_null(y$settings$rounding)
    expect_identical(tflspec::tfl_read_study_spec(s$path)$options$rounding, "r")
    expect_identical(sum(grepl("^  sd_missing:", readLines(file.path(s$path, "study.yml")))), 1L)
    expect_identical(tflspec::tfl_read_study_spec(s$path)$study$settings$sd_missing, case$v)
    s2 <- suppressMessages(open_study("SAMPLE-01", home = home))
    expect_identical(s2$planner$study[["sd_missing"]], case$v)
  }
})

test_that("settings: adam_levels (#742): the sample's define_xml survives open and save; cleared, no line; none stays none", {
  skip_on_cran()
  skip_if_no_define_levels()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  st <- .adam_levels_state(s$planner)
  expect_identical(st$source, "define_xml")
  expect_identical(st$file, "data/adam/define.xml")
  expect_false(is.na(st$applied))
  expect_true("CL.SEX" %in% s$planner$spec$study$adam_meta$codelists$codelist)
  # the copy of the sample is not a change of its define.xml
  expect_identical(.adam_levels_pending(s$planner, st$file, s$path), "")
  # cleared: the three settings gone, adam_meta: emptied, the kept file stays
  # (tflspec puts the source on the ARD's study sheet too: it goes with it)
  expect_true("adam_levels" %in% s$planner$ard$study$key)
  s$planner <- .adam_levels_clear(s$planner, s$path)
  expect_false("adam_levels" %in% s$planner$ard$study$key)
  s <- suppressMessages(save_study(s, home = home))
  expect_false(any(grepl("adam_levels", readLines(file.path(s$path, "study.yml")))))
  expect_false(any(grepl("^adam_meta:", readLines(file.path(s$path, "spec", "defaults.yml")))))
  expect_true(file.exists(file.path(s$path, "spec", "adam_meta", "define_xml.yml")))
  s2 <- suppressMessages(open_study("SAMPLE-01", home = home))
  expect_identical(.study_adam_levels(s2$planner), "none")
  expect_identical(nrow(s2$planner$spec$study$adam_meta$codelists), 0L)
  # none written as it is: read back as none
  s2$planner$study[["adam_levels"]] <- "none"
  s2 <- suppressMessages(save_study(s2, home = home))
  expect_identical(yaml::read_yaml(file.path(s2$path, "study.yml"))$settings$adam_levels, "none")
  s3 <- suppressMessages(open_study("SAMPLE-01", home = home))
  expect_identical(.study_adam_levels(s3$planner), "none")
})

test_that("a study without settings: sd_missing keeps no such line", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  expect_identical(s$planner$study[["sd_missing"]], NA_character_)
  s$planner$study[["rounding"]] <- "r"
  s <- suppressMessages(save_study(s, home = home))
  expect_false(any(grepl("sd_missing", readLines(file.path(s$path, "study.yml")))))
})

test_that("a blank treatment is no line; a blank sd_missing is a real value", {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  base <- c("study_id: X", "keys:", "  id: USUBJID")
  w <- function(study) {
    writeLines(base, f)
    .study_yml_own_settings(f, study)
    yaml::read_yaml(f)$settings
  }
  expect_null(w(c(treatment = "")))
  expect_null(w(c(treatment = "  ")))
  expect_identical(w(c(treatment = NA_character_, sd_missing = "")), list(sd_missing = ""))
  expect_identical(w(c(sd_missing = "")), list(sd_missing = ""))
  expect_identical(w(c(sd_missing = "-")), list(sd_missing = "-"))
  expect_null(w(c(sd_missing = NA_character_)))
  expect_identical(w(c(treatment = "ARM", sd_missing = "")),
                   list(treatment = "ARM", sd_missing = ""))
  writeLines(base, f)
  .study_yml_own_settings(f, c(sd_missing = ""))
  expect_true("  sd_missing: ''" %in% readLines(f))
})

test_that("sd_missing set and then removed leaves no line", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  s$planner$study[["sd_missing"]] <- "NA"
  s <- suppressMessages(save_study(s, home = home))
  expect_identical(yaml::read_yaml(file.path(s$path, "study.yml"))$settings$sd_missing, "NA")
  s$planner$study[["sd_missing"]] <- NA_character_
  s <- suppressMessages(save_study(s, home = home))
  expect_false(any(grepl("sd_missing", readLines(file.path(s$path, "study.yml")))))
})

test_that("an edit's spec is bridged once, and the base once until it changes (#738)", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  rm(list = ls(.spec_sync_cache), envir = .spec_sync_cache)
  rm(list = ls(.spec_base_cache), envir = .spec_base_cache)
  orig <- .spec_bridge
  n <- 0L
  local_mocked_bindings(.spec_bridge = function(..., only = NULL) {
    if (is.null(only)) n <<- n + 1L
    orig(..., only = only)
  })
  p <- s$planner
  p$study[["adam_levels"]] <- "none"
  # the study tab's plan_cells() card asks twice for each edit; a study's
  # own setting reaches study.yml alone: no report bridged
  a <- .spec_now(p)
  expect_identical(.spec_now(p), a)
  expect_identical(n, 0L)
  expect_true(any(grepl("adam_levels: none", a$text[["study.yml"]], fixed = TRUE)))
  p$study[["treatment"]] <- "TRT01P"
  b <- .spec_now(p)
  expect_identical(n, 0L)
  expect_true(any(grepl("treatment: TRT01P", b$text[["study.yml"]], fixed = TRUE)))
  # a report's edit: its bridge and the base's, asked twice
  p$outputs$description[1L] <- "An edited description"
  e <- .spec_now(p)
  expect_identical(.spec_now(p), e)
  expect_identical(n, 2L)
  # the next edit: its own bridge only, the base's kept
  p$outputs$description[1L] <- "Edited again"
  e <- .spec_now(p)
  expect_identical(n, 3L)
  expect_true(any(grepl("treatment: TRT01P", e$text[["study.yml"]], fixed = TRUE)))
  # saved: the base the save made is kept (#749), an edit bridges itself only
  s$planner <- p
  s <- suppressMessages(save_study(s, home = home))
  q <- s$planner
  q$study[["treatment"]] <- NA_character_
  q$outputs$description[1L] <- "Edited after the save"
  m <- n
  d <- .spec_now(q)
  expect_identical(n, m + 1L)
  expect_false(any(grepl("treatment: TRT01P", d$text[["study.yml"]], fixed = TRUE)))
  # (a title saved -- study.yml alone -- keeps the base's files: the next
  # report edit bridges itself only, #738)
  s$planner <- q
  s$meta$short_title <- "Another short title"
  s <- suppressMessages(save_study(s, home = home))
  r <- s$planner
  r$outputs$description[1L] <- "Edited after the title"
  m <- n
  f <- .spec_now(r, s$meta)
  # (its own report alone, #1203 G1: no bridge of the whole study)
  expect_identical(n, m)
})

test_that("a change to the study's fields alone bridges study.yml alone, as the whole bridge would (#749)", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  # (the short title: no report's page says it; the title is a token of
  # the sample's headers, a report edit)
  meta <- s$meta
  meta$short_title <- "Short one"
  orig <- .spec_bridge
  n <- 0L
  local_mocked_bindings(.spec_bridge = function(...) {
    n <<- n + 1L
    orig(...)
  })
  fast <- .spec_sync_run(s$planner, meta)
  expect_identical(n, 0L)
  expect_identical(attr(fast, "changed"), "study.yml")
  # the same as the whole bridge (the cut one made unusable)
  whole <- with_mocked_bindings(.spec_sync_run(s$planner, meta),
                                 .spec_bridge_study = function(...) stop("not here"))
  expect_gt(n, 0L)
  expect_identical(attr(whole, "changed"), "study.yml")
  stamp <- function(x) x[!startsWith(x, "updated:")]
  expect_identical(stamp(fast$spec$text[["study.yml"]]), stamp(whole$spec$text[["study.yml"]]))
  rest <- setdiff(names(whole$spec$text), "study.yml")
  expect_identical(fast$spec$text[rest], whole$spec$text[rest])
  expect_identical(fast$spec$outputs, whole$spec$outputs)
  st <- function(x) {
    x$spec$study$study$updated <- NULL
    x$spec$study
  }
  expect_identical(st(fast), st(whole))
  expect_identical(.planner_body(fast), .planner_body(whole))
  # saved with the app's widths: study.yml written, no report's file, no
  # report bridged
  m <- n
  s$meta <- meta
  s2 <- suppressMessages(save_study(s, home = home, fill_widths = TRUE))
  expect_identical(n, m)
  w <- s2$files$file[s2$files$status == "written"]
  expect_false(any(grepl("spec/outputs/", w, fixed = TRUE)))
  expect_true(any(endsWith(w, "study.yml")))
  y <- yaml::read_yaml(file.path(s2$path, "study.yml"))
  expect_identical(y$short_title, "Short one")
})

test_that("the widths read before a save are those of the reports it writes (#749)", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  all <- .widths_before(s$path)
  rel <- unname(s$planner$spec$where[1L])
  one <- .widths_before(s$path, c(rel, "study.yml"))
  ids <- names(s$planner$spec$where)[s$planner$spec$where == rel]
  expect_setequal(names(one), ids)
  expect_identical(one, all[ids])
  expect_identical(.widths_before(s$path, character()), list())
  # nothing to write: none
  expect_identical(.spec_to_write(s$planner, s$path), character())
})

test_that("saving the study defaults keeps every block of defaults.yml the writer does not write (#794)", {
  blk <- list(
    figure_style = c("# The figures' style", "figure_style:", "  base_size: 10"),
    options = c("# Options", "options:", "  digits: 2"),
    ai = c("# The AI kit", "ai:", "  model: fictional"),
    codelists = c("# Code lists", "codelists:", "  SEX: [M, F]"),
    adam_meta = c("# ADaM metadata", "adam_meta:", "  variables: []"))
  old <- c("content:", "  defaults:", "    - plan_style: {}", blk$figure_style, blk$options,
           "page:", "  defaults:", "    footer: {last: !unset}", blk$ai, blk$codelists, blk$adam_meta,
           "# The page sets", "styles:", "  standard: {}")
  new <- c("styles:", "  standard: {}", "content:", "  defaults:", "    - plan_style: {size: 9}",
           "page:", "  defaults:", "    footer: {last: !unset}")
  # every old block back, unchanged, comments included, in old order: before
  # the page sets and the step blocks (tflspec's tfl_write_study_part() over
  # the study's own file)
  expect_identical(.keep_study_blocks(new, old),
                   c(unlist(blk, use.names = FALSE), new))
  # a block the new lines have too: the old one, once (a writer's copy of it
  # -- the bridge's code lists -- is older than the spec's text, tflspec#977)
  new2 <- append(new, c("codelists:", "  SEX: [F]"), after = 2L)
  expect_identical(.keep_study_blocks(new2, old),
                   c(unlist(blk, use.names = FALSE), new))
  # no page set or step block in the new lines: at the end; a block after
  # the old styles: with the others
  old2 <- c(old, "# After", "extra:", "  a: 1")
  wr <- c("fictional_writer_block:", "  a: 1")
  expect_identical(.keep_study_blocks(wr, old2),
                   c(wr, unlist(blk, use.names = FALSE), "# After", "extra:", "  a: 1"))
  # the writer's own keys left out (emptied) are not brought back ...
  expect_false(any(grepl("^page:", .keep_study_blocks(new[1:5], old))))
  # ... but one the read stopped on (the study read has nothing of it) is
  # kept as the file has it, in its place among the kept blocks
  expect_identical(.keep_study_blocks(new[1:5], old, keep = "page"),
                   c(blk$figure_style, blk$options, old[10:12], blk$ai, blk$codelists,
                     blk$adam_meta, new[1:5]))
  expect_identical(.keep_study_blocks(new, character()), new)
})

test_that("a save keeps spec/defaults.yml's blocks, figure_style: among them, on disk (#794)", {
  skip_on_cran()
  s <- model_sample()
  home <- getOption("tflplanner.home")
  p <- .spec_ensure(s$planner)
  rel <- file.path("spec", "defaults.yml")
  # (defaults.yml takes the whole study's codelists, adam_meta, figure_style
  # and ard_statistics; tflspec writes none of it since PR-3b -- the study's
  # page and content defaults are its copy of its series -- so nothing of
  # tflplanner writes the file but the code lists and the ADaM levels)
  expect_error(.study_part_lines(p$spec$study, "defaults"), "defaults.yml")
  extra <- c("# The figures' style", "figure_style:", "  base_size: 10")
  p$spec$text[[rel]] <- c(p$spec$text[[rel]], extra)
  # an edit of a report, saved
  d <- sheet_rows(p, "tables", "T-14-1-1")
  d$output_id <- NULL
  d$note <- "an edit"
  s$planner <- set_sheet_rows(p, "tables", "T-14-1-1", d)
  s <- suppressMessages(save_study(s, home = home))
  out <- readLines(file.path(s$path, rel), encoding = "UTF-8", warn = FALSE)
  at <- which(out == extra[1L])
  expect_length(at, 1L)
  expect_identical(out[at + seq_along(extra) - 1L], extra)
  y <- yaml::read_yaml(file.path(s$path, rel))
  expect_identical(y$figure_style, list(base_size = 10L))
  expect_false(is.null(y$codelists))
  expect_false(is.null(y$adam_meta))
})

test_that(".planner_series() gives every series a study copies, and says how to copy one", {
  d <- tempfile("two-series-")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  for (s in c("acme_v1", "tflspec_v1")) {
    dir.create(file.path(.series_copy_root(d), s), recursive = TRUE)
    writeLines(paste0("name: ", s), file.path(.series_copy_root(d), s, "series.yml"))
  }
  p <- list(spec = list(study = list(dir = d)))
  expect_identical(.planner_series(p)[c("series", "own")], list(series = c("acme_v1", "tflspec_v1"), own = TRUE))
  # (the bridge has both copies, and names none to the converter)
  to <- tempfile("two-to-")
  on.exit(unlink(to, recursive = TRUE), add = TRUE)
  expect_null(.bridge_seed(p, to)$series)
  expect_setequal(list.files(.series_copy_root(to)), c("acme_v1", "tflspec_v1"))
  # what names no series is said, never guessed
  expect_error(.only_series(.planner_series(p)$series), "several series (acme_v1, tflspec_v1)", fixed = TRUE)
  e <- tempfile("no-series-")
  dir.create(e)
  on.exit(unlink(e, recursive = TRUE), add = TRUE)
  old <- options(tflplanner.series = NULL)
  on.exit(options(old), add = TRUE)
  expect_error(.planner_series(list(spec = NULL), dir = e), "tfl_copy_templates\\(")
  expect_error(.planner_series(list(spec = NULL)), "create_study\\(series = \\)")
})
