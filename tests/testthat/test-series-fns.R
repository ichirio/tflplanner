# A series' own R functions in the study (tflspec#1096): tfl_copy_templates()
# copies a series' R/ into the study's copy and lists each file as it lists
# a template; a card of a series function reads its definition in its
# report's scope; the report setup's fingerprint counts the R files
# study_setup.R sources.  A fictional series and study only.

# (tflspec#1098 is where a series has R functions)
sfn_skip <- function() {
  skip_if_not("tfl_with_series_fns" %in% getNamespaceExports("tflspec"),
              "tflspec before #1098 (a series' own R functions)")
}

# the one function of the fictional series, as its R file holds it
sfn_fn_lines <- function() {
  c("#' Curves of a fictional series",
    "#'",
    "#' @param data The rows drawn.",
    "#' @param strata The grouping variable.",
    "#' @param risktable Whether the risk table is shown under the curves.",
    "#' @param linewidth The curves' line width.",
    "#' @return A ggplot.",
    "#' @section tflspec:",
    "#' ```yaml",
    "#' label: {en: \"Demo curves\", ja: \"Demo curves\"}",
    "#' description: \"Curves of the rows by a group (a fictional series' function).\"",
    "#' figure: plot",
    "#' stage: mapping",
    "#' rank: 150",
    "#' args:",
    "#'   strata: {type: column, label: {en: \"Groups\", ja: \"Groups\"}}",
    "#'   risktable: {type: logical, label: {en: \"Risk table\", ja: \"Risk table\"}}",
    "#' ```",
    "#' @export",
    "demo_curves <- function(data, strata, risktable = TRUE, linewidth = 0.5) {",
    "  ggplot2::ggplot(data, ggplot2::aes(x = .data$AVAL, colour = .data[[strata]])) +",
    "    ggplot2::stat_ecdf(linewidth = linewidth)",
    "}")
}

# a source series folder `<root>/src/demo_v1`: series.yml (package:), one
# template and R/demo_curves.R
sfn_source <- function(root, r_dir = TRUE) {
  d <- file.path(root, "src", "demo_v1")
  dir.create(file.path(d, "templates"), recursive = TRUE)
  writeLines(c("# demo_v1: a fictional series with one R function", "name: demo_v1",
               "label: Demo series", "package: demoseries"),
             file.path(d, "series.yml"))
  writeLines(c("name: demo_fig", "label: Demo curves", "params: {}"),
             file.path(d, "templates", "demo_fig.yml"))
  if (r_dir) {
    dir.create(file.path(d, "R"))
    writeLines(sfn_fn_lines(), file.path(d, "R", "demo_curves.R"))
  }
  file.path(root, "src")
}

# a study folder with one figure of demo_v1/demo_fig
sfn_study <- function(root) {
  st <- file.path(root, "STUDY-F")
  dir.create(file.path(st, "spec", "outputs"), recursive = TRUE)
  writeLines(c("spec_version: 3", "study_id: STUDY-F"), file.path(st, "study.yml"))
  writeLines(c("id: F-DEMO", "kind: figure", "label: a fictional figure", "template:",
               "  name: demo_v1/demo_fig"),
             file.path(st, "spec", "outputs", "F-DEMO.yml"))
  normalizePath(st, winslash = "/")
}

sfn_copy <- function(st, ...) file.path(st, "spec", "series", "demo_v1", ...)

test_that("tfl_copy_templates() copies a series' R/ with its series.yml and records each file", {
  sfn_skip()
  root <- withr::local_tempdir()
  src <- sfn_source(root)
  st <- sfn_study(root)
  r <- tfl_copy_templates(st, dir = src)
  expect_identical(r$template, c(NA, "R/demo_curves.R", "demo_fig"))
  expect_identical(r$status, rep("copied", 3L))
  folder <- normalizePath(file.path(src, "demo_v1"), winslash = "/")
  expect_identical(r$from[[2L]], file.path(folder, "R", "demo_curves.R"))
  expect_identical(readLines(sfn_copy(st, "R", "demo_curves.R")), sfn_fn_lines())
  # copied.yml: an entry as the other files have, no template named
  cp <- yaml::read_yaml(sfn_copy(st, "copied.yml"))
  expect_identical(sort(names(cp)), c("R/demo_curves.R", "series.yml", "templates/demo_fig.yml"))
  e <- cp[["R/demo_curves.R"]]
  expect_identical(e$from$source, "dir")
  expect_identical(e$from$folder, folder)
  expect_null(e$from$template)
  expect_identical(e$md5, unname(as.character(tools::md5sum(sfn_copy(st, "R", "demo_curves.R")))))
  expect_true(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2} ", e$at))
  # (tflspec reads the study's copy: the function is in it)
  s <- tflspec::tfl_series_read("demo_v1", dir = file.path(st, "spec", "series"))
  expect_identical(names(s$functions), "demoseries::demo_curves")
  # (an export carries it: the study's copy of its series, R/ too)
  expect_true(file.path(study_layout()[["spec"]], "series", "demo_v1", "R", "demo_curves.R") %in%
                .series_copy_files(st))

  # never overwrites: a second call finds it present, the study's edit kept
  f <- sfn_copy(st, "R", "demo_curves.R")
  writeLines(c(readLines(f), "# the study's note"), f)
  r2 <- tfl_copy_templates(st, dir = src)
  expect_identical(r2$status, rep("present", 3L))
  expect_identical(utils::tail(readLines(f), 1L), "# the study's note")
  # a function new in the source comes with the next copy
  writeLines(c("#' Another", "demo_other <- function(data) data"),
             file.path(src, "demo_v1", "R", "demo_other.R"))
  r3 <- tfl_copy_templates(st, dir = src)
  expect_identical(r3$template, c(NA, "R/demo_curves.R", "R/demo_other.R", "demo_fig"))
  expect_identical(r3$status, c("present", "present", "copied", "present"))
})

test_that("a series with no R/ copies as before", {
  sfn_skip()
  root <- withr::local_tempdir()
  src <- sfn_source(root, r_dir = FALSE)
  st <- sfn_study(root)
  r <- tfl_copy_templates(st, dir = src)
  expect_identical(r$template, c(NA, "demo_fig"))
  expect_false(dir.exists(sfn_copy(st, "R")))
  expect_false(any(startsWith(names(yaml::read_yaml(sfn_copy(st, "copied.yml"))), "R/")))
  expect_identical(tfl_template_status(st)$template, c("series.yml", "demo_fig"))
})

test_that("tfl_template_status() lists the R files; diff and recopy take their ids", {
  sfn_skip()
  root <- withr::local_tempdir()
  src <- sfn_source(root)
  st <- sfn_study(root)
  tfl_copy_templates(st, dir = src)
  id <- "demo_v1/R/demo_curves.R"
  s0 <- tfl_template_status(st)
  expect_identical(s0$template, c("series.yml", "R/demo_curves.R", "demo_fig"))
  expect_identical(s0$status, rep("same", 3L))
  # the source changed: its state, its differences
  sf <- file.path(src, "demo_v1", "R", "demo_curves.R")
  writeLines(sub("linewidth = 0.5", "linewidth = 0.8", readLines(sf), fixed = TRUE), sf)
  s1 <- tfl_template_status(st)
  expect_identical(s1$status, c("same", "source_changed", "same"))
  d <- tfl_template_diff(st, id)
  expect_true(any(startsWith(d, "+") & grepl("linewidth = 0.8", d, fixed = TRUE)))
  expect_true(any(startsWith(d, "-") & grepl("linewidth = 0.5", d, fixed = TRUE)))
  # (the screen's list of the copies: its id, with its actions)
  html <- as.character(.series_copies_ui(s1))
  expect_match(html, paste0("data-key=\"", id, "\""), fixed = TRUE)
  # the study's edit too: copied again, with a warning, the file as it was kept
  f <- sfn_copy(st, "R", "demo_curves.R")
  writeLines(c(readLines(f), "# the study's note"), f)
  expect_identical(tfl_template_status(st)$status[[2L]], "both_changed")
  expect_warning(r <- tfl_recopy_templates(st, id), "are lost")
  expect_identical(r$template, "R/demo_curves.R")
  expect_identical(r$status, "recopied")
  expect_identical(readLines(f), readLines(sf))
  kept <- list.files(file.path(st, "spec", ".backup"), recursive = TRUE)
  expect_true(any(grepl("series/demo_v1/R/demo_curves[.]R$", kept)))
  expect_identical(tfl_template_status(st)$status, rep("same", 3L))
  expect_null(yaml::read_yaml(sfn_copy(st, "copied.yml"))[["R/demo_curves.R"]]$from$template)
  # an R file the study has not
  expect_error(tfl_template_diff(st, "demo_v1/R/nope.R"), "is not copied into the study")
})

test_that("a card of a series function reads its definition in its report's scope", {
  sfn_skip()
  root <- withr::local_tempdir()
  src <- sfn_source(root)
  st <- sfn_study(root)
  tfl_copy_templates(st, dir = src)
  .arg_defs_reset()
  withr::defer(.arg_defs_reset())
  withr::defer(.cards_scope_set(NULL))
  # no report open: tflspec's own functions only, as before
  .cards_scope_set(NULL)
  expect_null(.cards_scope())
  expect_null(.schema_of("demo_curves"))
  expect_null(.arg_defs(fn = "demo_curves"))
  # the report of demo_v1/demo_fig open: its card as a tflspec function's
  o <- yaml::read_yaml(file.path(st, "spec", "outputs", "F-DEMO.yml"))
  .cards_scope_set(o, st)
  expect_identical(names(.cards_scope()), "demo_curves")
  ent <- .schema_of("demo_curves")
  expect_identical(ent$package, "demoseries")
  expect_identical(ent$formals, c("strata", "risktable", "linewidth"))
  expect_identical(ent$args$strata$type, "column")
  expect_identical(ent$args$risktable$type, "logical")
  expect_true(isTRUE(ent$formal_defaults$risktable))
  expect_identical(.arg_help("demo_curves", "risktable"),
                   "Whether the risk table is shown under the curves.")
  # (an argument ggplot2 also has: its @param text, not ggplot2's help)
  expect_identical(.arg_help("demo_curves", "linewidth"), "The curves' line width.")
  expect_true(.args_known("demo_curves"))
  # it is among the functions of a figure's plot; out of scope, not
  plots <- function() {
    s <- .in_cards_scope(tflspec::tfl_schema())
    names(s)[vapply(s, function(e) "plot" %in% e$figure, NA)]
  }
  expect_true("demo_curves" %in% plots())
  expect_match(args_to_r("demo_curves", list(strata = "TRT01A")), "^strata = .*TRT01A")
  # (its definitions table, as a tflspec function's)
  defs <- .arg_defs(fn = "demo_curves")
  expect_true(is.data.frame(defs))
  expect_true(all(c("strata", "risktable") %in% defs$name))
  expect_true(all(c("strata", "risktable") %in% names(spec_card_defs("demo_curves")$args)))
  # a report of no template: none again (the cache keeps them by scope)
  .cards_scope_set(list(id = "T-1", kind = "table"), st)
  expect_null(.cards_scope())
  expect_null(.schema_of("demo_curves"))
  expect_null(.arg_defs(fn = "demo_curves"))
  expect_false("demo_curves" %in% plots())
  # (a report as tflspec makes it: the same scope)
  .cards_scope_set(tflspec::tfl_output("F-DEMO", "figure", template = list(name = "demo_v1/demo_fig")), st)
  expect_identical(.schema_of("demo_curves")$package, "demoseries")
  # (tflspec's own functions read the same with a scope or without)
  .cards_scope_set(o, st)
  with_scope <- .schema_of("plan_sort")
  .cards_scope_set(NULL)
  expect_identical(with_scope, .schema_of("plan_sort"))
})

test_that("the report setup's fingerprint counts the R files study_setup.R sources", {
  sfn_skip()
  root <- withr::local_tempdir()
  src <- sfn_source(root)
  st <- sfn_study(root)
  tfl_copy_templates(st, dir = src)
  # study_setup.R's record_report(), as tflspec writes it for a copy with R/
  rr <- get(".setup_record_report", envir = asNamespace("tflspec"))
  rec <- rr(study_layout(), list(list(series = "demo_v1", package = "demoseries", source = TRUE)))
  f <- file.path(st, .study_setup_path())
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  writeLines(c("# a fictional study_setup.R: its record_report() alone", rec), f)
  h <- .report_setup_hash(st)
  expect_match(h, "^[0-9a-f]{32}[+][0-9a-f]{32}[|]$")
  # as the program works it out
  line <- grep("^  setup <- ", rec, value = TRUE)
  env <- list2env(list(path_spec = study_layout()[["spec"]]))
  now <- withr::with_dir(st, eval(parse(text = sub("^  setup <- ", "", line)), envir = env))
  expect_identical(now, h)
  # a series function changed: another fingerprint (its reports outdated)
  rf <- sfn_copy(st, "R", "demo_curves.R")
  writeLines(c(readLines(rf), "# changed"), rf)
  expect_false(identical(.report_setup_hash(st), h))
  # a study_setup.R that sources none: its setup files alone, as before
  writeLines(rr(study_layout()), f)
  expect_match(.report_setup_hash(st), "^[0-9a-f]{32}[|]$")
})
