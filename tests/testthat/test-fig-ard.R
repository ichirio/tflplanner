# A figure's ARD (#293): where it comes from (the report row's
# ard_source: own, table:<id>, import:<file>), the program's lines that put
# it in `ard`, the checks of the design's ARD pieces, and the sample's
# F-14-2-3, which prints T-14-2-2's medians.

# (slow: its tests write study folders or start the app -- run on CI
# and locally with NOT_CRAN=true, not in CRAN's check)
skip_on_cran()

fig_ard_study <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  withr::local_options(tflplanner.home = home, .local_envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy())
}

test_that("a figure with only values and models makes no ARD: no source, no ARD program", {
  p <- new_planner()
  p <- add_output(p, "T-1", type = "table")
  p <- add_output(p, "F-1", type = "figure")
  p <- add_output(p, "F-2", type = "figure")
  p$ard$analyses <- .normalize_ard_sheet(data.frame(
    output_id = c("T-1", "F-1", "F-2", "F-2"), analysis_id = c("N", "FIT", "FIT", "N"),
    method = c("categorical", "survival::survfit", "survival::survfit", "categorical"),
    data = "adsl_sub", type = c(NA, "model", "model", NA)), "analyses")
  expect_identical(.ard_report_ids(p), c("T-1", "F-2"))
  expect_false(.makes_ard(p, "F-1"))
  expect_true(.makes_ard(p, "F-2"))
  # (the figures named for tflspec, whose ARD program leaves out a model no
  # ARD item reads; a table is none)
  expect_identical(.with_figures(p$ard, p)$figures, c("F-1", "F-2"))
})

test_that("a figure's ARD source: own, a table's, none; nothing else", {
  p <- new_planner()
  p <- add_output(p, "T-1", type = "table")
  p <- add_output(p, "F-1", type = "figure")
  p <- add_output(p, "L-1", type = "listing")
  expect_identical(.fig_ard_source(p, "F-1")$kind, "none")
  p <- set_fig_ard_source(p, "F-1", "table:T-1")
  expect_identical(.fig_ard_source(p, "F-1"), list(kind = "table", id = "T-1"))
  expect_identical(.figs_reading_table(p, "T-1"), "F-1")
  p <- set_fig_ard_source(p, "F-1", "own")
  expect_identical(.fig_ard_source(p, "F-1"), list(kind = "own", id = "F-1"))
  expect_error(set_fig_ard_source(p, "F-1", "table:L-1"), "not a table")
  expect_error(set_fig_ard_source(p, "F-1", "T-1"), "own")
  p <- set_fig_ard_source(p, "F-1", NULL)
  expect_identical(.fig_ard_source(p, "F-1")$kind, "none")
  # a table renamed: the figure reads it under its new id
  p <- set_fig_ard_source(p, "F-1", "table:T-1")
  p <- rename_output(p, "T-1", "T-2")
  expect_identical(.fig_ard_source(p, "F-1"), list(kind = "table", id = "T-2"))
  expect_identical(.ard_ids("KM, HR | X"), c("KM", "HR", "X"))
})

test_that("the sample's F-14-2-3 reads T-14-2-2's ARD in its data section", {
  s <- fig_ard_study()
  p <- s$planner
  expect_identical(.fig_ard_source(p, "F-14-2-3"), list(kind = "table", id = "T-14-2-2"))
  d <- fig_design(p, "F-14-2-3")
  expect_true(.fig_reads_ard(d, "F-14-2-3"))
  code <- program_code(p, "F-14-2-3")
  i_data <- grep("^# ---- data ", code)
  i_ard <- which(code == "ard <- read_ard(\"T-14-2-2\")")
  # (the ADaM data is read once, in the study's setup: the data section
  # derives its set from the `adtte` that is there)
  i_adam <- grep("^adtte_sub <- adtte", code)[1L]
  expect_length(i_ard, 1L)
  expect_false(any(grepl("^adtte <- readRDS", code)))
  expect_true(i_data < i_ard && i_ard < i_adam)
  # (the table's own file: read_ard() says to run its ARD program when
  # there is none)
  expect_match(code[i_ard - 1L], "made by programs/ard/T-14-2-2.R", fixed = TRUE)
  # the medians: one annotate a arm, its number the ARD's; the hazard
  # ratios: the estimate and its CI on one line (#311)
  expect_identical(sum(grepl("ard_value(ard, \"KM\", \"prob\", \"estimate\", TRT01A = ",
                             code, fixed = TRUE)), 2L)
  expect_identical(sum(grepl("ard_value(ard, \"HR\", \"TRT01A\", \"conf.high\", level = ",
                             code, fixed = TRUE)), 1L)
  expect_false(inherits(tryCatch(parse(text = code), error = function(e) e), "error"))
  # no source: the program stops, saying where to choose it
  p0 <- set_fig_ard_source(p, "F-14-2-3", NULL)
  code0 <- program_code(p0, "F-14-2-3")
  expect_true(any(grepl("stop(\"F-14-2-3 reads an ARD: choose it in the figure's step 2 (analysis).\")",
                        code0, fixed = TRUE)))
  expect_false(any(grepl("^ard <- ", code0)))
  # its own: its rows
  po <- set_fig_ard_source(p, "F-14-2-3", "own")
  expect_true("ard <- read_ard(\"F-14-2-3\")" %in% program_code(po, "F-14-2-3"))
  # a figure that reads no ARD and has none: no lines at all
  expect_null(.fig_ard_lines(p, "F-14-2-1"))
})

test_that("the checks: no source, not made yet, then each piece against the rows", {
  s <- fig_ard_study()
  s0 <- s
  s0$planner <- set_fig_ard_source(s$planner, "F-14-2-3", NULL)
  pr <- .fig_ard_problems(s0, "F-14-2-3")
  expect_identical(pr$severity, "error")
  expect_match(pr$problem, "has none: choose it in step 2")
  # T-14-2-2's ARD not made yet: a warning, not an error
  pr <- .fig_ard_problems(s, "F-14-2-3")
  expect_identical(pr$severity, "warning")
  expect_match(pr$problem, "not made yet")
  # made: the design's pieces are in it
  u <- suppressMessages(update_study_ard(s, "T-14-2-2"))
  expect_true(u$ok)
  expect_identical(nrow(.fig_ard_problems(s, "F-14-2-3")), 0L)
  d <- fig_design(s$planner, "F-14-2-3")
  k <- which(vapply(d$layers, function(l) identical(l$layer, "ard_number"), NA))[1L]
  d$layers[[k]]$group <- "TRT01A = Nobody"
  s$planner <- set_fig_design(s$planner, "F-14-2-3", d)
  pr <- .fig_ard_problems(s, "F-14-2-3")
  expect_identical(pr$severity, "error")
  expect_match(pr$problem, "no TRT01A = Nobody")
  # a drawing made before the figure had its own ARD: its checks are read
  # from the figure now (#873)
  r0 <- list(problems = .fig_ard_problems(s0, "F-14-2-3")[c("part", "field", "problem")],
             ard_problems = .fig_ard_problems(s0, "F-14-2-3"), ard_rows = NULL)
  expect_match(r0$problems$problem, "has none: choose it in step 2")
  d3 <- fig_design(s$planner, "F-14-2-3")
  s3 <- s
  s3$planner <- set_fig_ard_source(s$planner, "F-14-2-3", "own")
  now <- .fig_problems_now(r0, s3, "F-14-2-3", d3, ard = NULL)
  expect_false(any(grepl("has none", now$problem)))
  # (its own ARD is read now: what that has to say, not "none")
  expect_match(paste(now$problem, collapse = " "), "has no analysis|not made yet")
  # the drawing's own problems stay
  r1 <- r0
  r1$problems <- rbind(data.frame(part = "layers[1] point", field = "x", problem = "no such column"),
                       r0$problems)
  expect_true("no such column" %in% .fig_problems_now(r1, s3, "F-14-2-3", d3)$problem)
  # the study's spec check names them too
  ck <- .check_fig_ards(s, "F-14-2-3")
  expect_match(ck$message, "F-14-2-3: no TRT01A = Nobody")
})

test_that("a figure whose ARD has no rows yet says which and how to make it", {
  skip_if_not_installed("ggsurvfit")
  s <- fig_ard_study()
  # (its table's ARD not made: an official run stopped half way, say)
  r <- suppressMessages(preview_figure(s, "F-14-2-3", max_px = 600))
  expect_match(r$error, "The ARD of T-14-2-2 has no rows yet: make it", fixed = TRUE)
})

test_that("the preview prints the table's medians", {
  skip_if_not_installed("ggsurvfit")
  s <- fig_ard_study()
  suppressMessages(update_study_ard(s, "T-14-2-2"))
  r <- preview_figure(s, "F-14-2-3", max_px = 600)
  expect_null(r$error)
  expect_true(file.exists(r$png))
  expect_identical(nrow(r$problems), 0L)
})

test_that("the designer: an ARD piece's code is its whole term, its summary its address", {
  d <- sample_fig_design("F-14-2-3")
  make <- function(d, codelists = TRUE) .fig_design_script(d, "F-14-2-3")
  code <- make(d)
  k <- which(vapply(d$layers, function(l) identical(l$layer, "ard_number"), NA))
  for (i in k) {
    x <- strsplit(.piece_code(code, d, list(sec = "layers", i = i), make), "\n", fixed = TRUE)[[1L]]
    # its label made before the plot, then its annotate (#347)
    expect_match(x[[1L]], "^ard_label_[0-9]+ <- paste0[(]$")
    expect_true("  annotate(" %in% x)
    expect_match(x[[length(x)]], "^  [)]")
    # (a median's label: its text, then the number)
    if (identical(d$layers[[i]]$analysis_id, "KM")) {
      expect_match(x[[2L]], d$layers[[i]]$label |> sub(pattern = "[{]value[}]", replacement = "") |>
                     sub(pattern = ": $", replacement = ""), fixed = TRUE)
    }
  }
  expect_identical(.pd_summary(d$layers[[k[1L]]]), "KM prob estimate TRT01A = Drug X")
})

test_that("a table deleted, or an analysis dropped from it: the figure's checks say so", {
  s <- fig_ard_study()
  p <- s$planner
  # deleted: report_info() of a missing id is the default row (a table), so
  # the id itself is looked for
  expect_false(.is_table(p, "T-99"))
  expect_error(set_fig_ard_source(p, "F-14-2-3", "table:T-99"), "not a table")
  s$planner <- remove_output(p, "T-14-2-2")
  pr <- .fig_ard_problems(s, "F-14-2-3")
  expect_identical(pr$severity, "error")
  expect_match(pr$problem, "T-14-2-2 is not a table of the study [(]deleted")
  # the figures reading a table, for the delete dialog
  # (F-14-2-2's own code reads it too)
  expect_identical(.figs_reading_table(p, "T-14-2-2"), c("F-14-2-2", "F-14-2-3"))
  # its KM analysis dropped from the definition: an error even while the
  # ARD made before still has the rows
  s$planner <- p
  suppressMessages(update_study_ard(s, "T-14-2-2"))
  an <- p$ard$analyses
  p2 <- p
  p2$ard$analyses <- an[!(an$output_id %in% "T-14-2-2" & an$analysis_id == "KM"), , drop = FALSE]
  s$planner <- p2
  pr <- .fig_ard_problems(s, "F-14-2-3")
  expect_identical(unique(pr$severity), "error")
  expect_match(pr$problem[1], "T-14-2-2 has no analysis KM")
})

test_that("the ARS: F-14-2-3 is an output naming T-14-2-2's analyses it prints (#293 phase 5)", {
  s <- fig_ard_study()
  r <- .fig_ars_references(s$planner)
  expect_identical(unique(r$output_id), "F-14-2-3")
  expect_identical(unique(r$source), "T-14-2-2")
  expect_setequal(r$analysis_id, c("KM", "HR"))
  d <- withr::local_tempdir()
  f <- export_ars(s, d)
  # (the sample's analyses say no CDISC purpose or reason: a warning of
  # the reader, not of this test)
  ars <- suppressWarnings(tflspec::tfl_read_ars_json(f[["json"]]))
  expect_true("F-14-2-3" %in% vapply(ars$outputs, `[[`, "", "id"))
  it <- Filter(function(z) identical(z$outputId, "F-14-2-3"),
               ars$mainListOfContents$contentsList$listItems)[[1L]]
  got <- vapply(it$sublist$listItems, `[[`, "", "analysisId")
  # the table's own analyses, the same ids its list item has
  tab <- Filter(function(z) identical(z$outputId, "T-14-2-2"),
                ars$mainListOfContents$contentsList$listItems)[[1L]]
  expect_true(length(got) > 0L)
  expect_true(all(got %in% vapply(tab$sublist$listItems, `[[`, "", "analysisId")))
  ck <- utils::read.csv(f[["check"]], stringsAsFactors = FALSE)
  expect_false("F-14-2-3" %in% ck$where[ck$kind == "not in ARS"])
})

test_that("the study review lists a figure's ARD problems as F04-F08, each with its place", {
  s <- fig_ard_study()
  rv <- function(s, lang = "en") {
    r <- study_review(s, "F-14-2-3", data = "none", lang = lang)
    r[r$rule %in% c("F04", "F05", "F06", "F07", "F08"), , drop = FALSE]
  }
  # T-14-2-2's ARD not made yet: F07, to check, on the report row
  r <- rv(s)
  expect_identical(r$rule, "F07")
  expect_identical(r$level, "check")
  expect_identical(c(r$sheet, r$field), c("report", "ard_source"))
  expect_identical(r$message, "the ARD of T-14-2-2 is not made yet: make it first (its step 2)")
  expect_identical(r$template, "the ARD of %s is not made yet: make it first (its step %s)")
  expect_identical(.review_target(r, s$planner)$go, "ard")
  # in Japanese: the sentence translated, the value put in
  expect_identical(rv(s, "ja")$message,
                   "T-14-2-2 \u306e ARD \u306f\u307e\u3060\u4f5c\u3089\u308c\u3066\u3044\u307e\u305b\u3093\u3002\u5148\u306b\u4f5c\u3063\u3066\u304f\u3060\u3055\u3044\uff08\u305d\u306e\u624b\u9806 2\uff09")
  # no source: F05, by hand
  s0 <- s
  s0$planner <- set_fig_ard_source(s$planner, "F-14-2-3", NULL)
  r <- rv(s0)
  expect_identical(r$rule, "F05")
  expect_identical(r$level, "hand")
  # a table that is gone: F04
  s4 <- s
  rep <- s4$planner$sheets$report
  rep$ard_source[rep$output_id %in% "F-14-2-3"] <- "table:T-GONE"
  s4$planner$sheets$report <- rep
  r <- rv(s4)
  expect_identical(r$rule, "F04")
  expect_identical(r$args[[1L]], "T-GONE")
  expect_match(r$message, "(deleted, or renamed by hand)", fixed = TRUE)
  # made, then a piece the ARD cannot answer: F08, in the designer
  expect_true(suppressMessages(update_study_ard(s, "T-14-2-2"))$ok)
  expect_identical(nrow(rv(s)), 0L)
  d <- fig_design(s$planner, "F-14-2-3")
  k <- which(vapply(d$layers, function(l) identical(l$layer, "ard_number"), NA))[1L]
  d$layers[[k]]$group <- "TRT01A = Nobody"
  s$planner <- set_fig_design(s$planner, "F-14-2-3", d)
  r <- rv(s)
  expect_identical(r$rule, "F08")
  expect_identical(r$level, "error")
  expect_identical(r$sheet, "design")
  expect_identical(r$row, sprintf("layers[%d] ard_number", k))
  expect_identical(.review_target(r, s$planner)$go, "designer")
})

test_that("set_fig_own_analyses() writes a design's analyses to the figure's ARD definition (#293 P6)", {
  skip_if(!"tfl_fig_forest_analyses" %in% getNamespaceExports("tflspec"), "tflspec has no tfl_fig_forest_analyses()")
  p <- add_output(new_planner(), "F-FOR", type = "figure")
  # another report's analysis data: left alone
  p$ard$analysis_data <- .normalize_ard_sheet(data.frame(
    output_id = "T1", data_id = "adsl_saf", from = "ADSL", population_id = "SAF"), "analysis_data")
  p$ard$datasets <- .normalize_ard_sheet(data.frame(dataset = c("ADSL", "ADTTE"),
    path = c("data/adam/adsl.rds", "data/adam/adtte.rds")), "datasets")
  p$ard$populations <- .normalize_ard_sheet(data.frame(population_id = "SAF", dataset = "ADSL",
    where = "SAFFL == \"Y\""), "populations")
  an <- tflspec::tfl_fig_forest_analyses("ADTTE", "TTDE", "SAFFL", "TRT01A", c("SEX", "AGEGR1"))
  p <- set_fig_own_analyses(p, "F-FOR", an, population_id = "SAF")
  ad0 <- p$ard$analysis_data
  expect_identical(ad0$population_id[ad0$output_id == "F-FOR"], "SAF")
  expect_identical(attr(p, "written"), c("HR", "HR_SEX", "HR_AGEGR1"))
  expect_identical(ard_rows(p, "analyses", "F-FOR")$analysis_id, c("HR", "HR_SEX", "HR_AGEGR1"))
  ad <- p$ard$analysis_data
  expect_identical(ad$data_id[ad$output_id == "F-FOR"], "adtte_saf_ttde")
  expect_identical(ad$data_id[ad$output_id == "T1"], "adsl_saf")
  expect_identical(nrow(ad), 2L)
  expect_identical(sheet_rows(p, "report", "F-FOR")$ard_source, "own")
  # the definition holds, and writes the figure's ARD program (tflspec's
  # own forest analyses compare with "" -- its study$adam check, tflspec#817,
  # says a blank is NA there: that note alone is not this test's)
  blank_na <- function(w) if (grepl("a blank is NA", conditionMessage(w), fixed = TRUE)) {
    invokeRestart("muffleWarning")
  }
  expect_silent(withCallingHandlers(.ard_spec(p$ard), warning = blank_na))
  # applied again (another subgroup): the same ids replaced, the rest kept
  an2 <- tflspec::tfl_fig_forest_analyses("ADTTE", "TTDE", "SAF", "TRT01A", "RACE")
  p2 <- set_fig_own_analyses(p, "F-FOR", an2)
  expect_identical(ard_rows(p2, "analyses", "F-FOR")$analysis_id, c("HR_SEX", "HR_AGEGR1", "HR", "HR_RACE"))
  expect_match(ard_rows(p2, "analyses", "F-FOR")$code[3], "data = data", fixed = TRUE)
  expect_error(set_fig_own_analyses(p, "F-FOR", list()), "two data frames")
})

# (a template figure added as Add > Figure > Template does)
tpl_fig_planner <- function(p, name, id, ...) {
  pops <- p$ard$populations
  saf <- as.list(pops[match("SAF", pops$population_id),
                      intersect(c("population_id", "dataset", "where"), names(pops)), drop = FALSE])
  steps <- if (.tpl_own_data(tflspec::tfl_template_params(name))) .tpl_steps_from("ADTTE", saf, "PFS")
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(id, "figure", label = name,
                           template = list(name = name, args = list(...)),
                           data = if (length(steps)) list(steps = steps)), "SAF")
  .spec_add_output(p, o, label = name, population = "SAF")
}

# (the km figure with what the removed km_survival type gave: the survival
# curve, median line, risk table, p-value, censor marks, legend inside)
km_survival_args <- list(param = "PFS", by = "TRT01A", y_type = "survival", median_line = TRUE,
                         risk_table = TRUE, ci = "none", pvalue = TRUE, censor_marks = TRUE,
                         legend = "inside")

test_that("a template figure with analyses of its own reads its own ARD; one without, none", {
  s <- fig_ard_study()
  p <- tpl_fig_planner(s$planner, "forest_hr", "F-9-1", param = "PFS", population = "SAF",
                       group = "TRT01A")
  expect_true(NROW(ard_rows(p, "analyses", "F-9-1")) > 0L)
  expect_true(is.na(p$sheets$report$ard_source[match("F-9-1", p$sheets$report$output_id)]) ||
                !"ard_source" %in% names(p$sheets$report))
  expect_identical(.fig_ard_source(p, "F-9-1"), list(kind = "own", id = "F-9-1"))
  expect_identical(.fig_ard_need(p, "F-9-1"), "F-9-1")
  # a set value wins
  q <- set_fig_ard_source(p, "F-9-1", "table:T-14-2-2")
  expect_identical(.fig_ard_source(q, "F-9-1")$kind, "table")
  # no analyses: none, as before
  k <- do.call(tpl_fig_planner, c(list(s$planner, "km", "F-9-2"), km_survival_args))
  expect_identical(NROW(ard_rows(k, "analyses", "F-9-2")), 0L)
  expect_identical(.fig_ard_source(k, "F-9-2")$kind, "none")
  # a designed figure's source is its row's, as before
  expect_identical(.fig_ard_source(p, "F-14-2-4")$kind, "own")
  expect_identical(.fig_ard_source(p, "F-14-2-3")$kind, "table")
})

test_that("a forest_hr template figure's program reads its ARD, no stop()", {
  s <- fig_ard_study()
  p <- tpl_fig_planner(s$planner, "forest_hr", "F-9-1", param = "PFS", population = "SAF",
                       group = "TRT01A")
  code <- program_code(p, "F-9-1")
  expect_false(any(grepl("stop(\"F-9-1 reads an ARD", code, fixed = TRUE)))
  expect_true('ard <- read_ard("F-9-1")' %in% code)
  expect_true(any(grepl("record_report(report_id, ard = ard_built)", code, fixed = TRUE)))
  # a designed figure that truly has none still stops, saying where to choose it
  d <- set_fig_ard_source(p, "F-14-2-3", NULL)
  expect_identical(.fig_ard_source(d, "F-14-2-3")$kind, "none")
  expect_true(any(grepl("F-14-2-3 reads an ARD", program_code(d, "F-14-2-3"), fixed = TRUE)))
})

test_that("Review does not say 'No dataset is read' of a figure reading an ARD", {
  s <- fig_ard_study()
  p <- tpl_fig_planner(s$planner, "forest_hr", "F-9-1", param = "PFS", population = "SAF",
                       group = "TRT01A")
  r <- review_problems(p)
  expect_false(any(r$output_id == "F-9-1" & r$message == "No dataset is read."))
  # a figure reading neither an ARD nor a dataset still gets it
  d <- fig_design(p, "F-14-2-4")
  d$data <- list()
  p$fig_designs[["F-14-2-4"]] <- d
  r <- review_problems(p)
  expect_true(any(r$output_id == "F-14-2-4" & r$message == "No dataset is read."))
})

test_that("a template figure's ARD tabs are on when it makes an ARD (forest_hr), off when it does not (km, mean_se) (#514)", {
  s <- fig_ard_study()
  p <- tpl_fig_planner(s$planner, "forest_hr", "F-9-1", param = "PFS", population = "SAF",
                       group = "TRT01A")
  expect_true(.report_uses_ard(p, "F-9-1"))
  p <- tpl_fig_planner(p, "mean_se", "F-9-2", param = "SYSBP", group = "TRT01A")
  p <- do.call(tpl_fig_planner, c(list(p, "km", "F-9-3"), km_survival_args))
  expect_false(.report_uses_ard(p, "F-9-3"))
  expect_false(.report_uses_ard(p, "F-9-2"))
  # a table (template or not) and a figure of its own code keep their answers
  expect_true(.report_uses_ard(p, "T-14-1-1"))
  expect_false(.report_uses_ard(p, "F-14-2-1"))
})

# (a study of its own: a home in a folder of the test, no withr)
stale_ard_study <- function() {
  home <- tempfile("tflplanner-test")
  dir.create(home)
  old <- options(tflplanner.home = home)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy())
  list(s = s, done = function() {
    options(old)
    unlink(home, recursive = TRUE)
  })
}

test_that("a figure's preview makes its table's outdated ARD again first, and redraws (2026-11-23)", {
  st <- stale_ard_study()
  on.exit(st$done(), add = TRUE)
  s <- st$s
  state <- "outdated"
  fetched <- character()
  rows_df <- data.frame(output_id = "T-14-2-2", analysis_id = "KM")
  local_mocked_bindings(
    ard_preview_state = function(study, output_id, ...) state,
    fetch_ard = function(study, output_id, ...) {
      fetched <<- c(fetched, output_id)
      state <<- "current"
      invisible(list(print = "p2"))
    },
    ard_raw = function(study, output_id, rows = FALSE, ...) rows_df,
    ard_info = function(study, output_id, ...) list(print = "p2"),
    .ard_print = function(study, output_id) "p2")
  # outdated: the table's ARD made again (as its Update preview), then read
  a <- .fig_preview_ard(s, "F-14-2-3")
  expect_identical(fetched, "T-14-2-2")
  expect_identical(a$rows, rows_df)
  expect_identical(a$print, "p2")
  expect_null(a$error)
  # current now: read, not made again
  a2 <- .fig_preview_ard(s, "F-14-2-3")
  expect_identical(fetched, "T-14-2-2")
  expect_identical(a2$print, "p2")
  # the drawing's key follows what its ARD was made from: made again, drawn again
  d <- fig_design(s$planner, "F-14-2-3")
  expect_false(identical(.fig_draw_key(s, d, list(print = "p1")), .fig_draw_key(s, d, a)))
  expect_identical(.fig_draw_key(s, d, a), .fig_draw_key(s, d, a2))
  # one that cannot be made: its error, not tried again from the same definition
  state <- "outdated"
  local_mocked_bindings(fetch_ard = function(study, output_id, ...) {
    fetched <<- c(fetched, output_id)
    stop("no data")
  })
  a3 <- .fig_preview_ard(s, "F-14-2-3")
  expect_null(a3$rows)
  expect_identical(a3$error, "no data")
  expect_identical(.fig_preview_ard(s, "F-14-2-3")$error, "no data")
  expect_length(fetched, 2L)
  # a figure that reads no ARD: nothing to make
  expect_null(.fig_preview_ard(s, "F-14-2-1"))
})

test_that("a figure's own ARD for its preview: the study ARD's while built, else made, once a definition", {
  st <- stale_ard_study()
  on.exit(st$done(), add = TRUE)
  s <- st$s
  s$planner <- tpl_fig_planner(s$planner, "forest_hr", "F-9-1", param = "PFS", population = "SAF",
                               group = "TRT01A")
  pr <- "p1"
  built <- "not built"
  made <- 0L
  rows_df <- data.frame(output_id = "F-9-1", analysis_id = "HR")
  local_mocked_bindings(
    .ard_print = function(study, output_id) pr,
    .ard_status = function(study, from = "working", only = NULL) {
      data.frame(output_id = "F-9-1", state = built)
    },
    run_ard = function(study, output_id = NULL, ...) {
      made <<- made + 1L
      list(ard = rows_df)
    },
    study_ard_rows = function(study, output_id) rows_df[0, ])
  a <- .fig_preview_ard(s, "F-9-1")
  expect_identical(made, 1L)
  expect_identical(a$rows, rows_df)
  expect_identical(a$print, "p1")
  # the same definition: kept
  .fig_preview_ard(s, "F-9-1")
  expect_identical(made, 1L)
  # its definition changed, the study ARD made from it now: its rows
  pr <- "p2"
  built <- "built"
  b <- .fig_preview_ard(s, "F-9-1")
  expect_identical(made, 1L)
  expect_identical(nrow(b$rows), 0L)
  expect_identical(b$print, "p2")
})

test_that("a figure's preview says when its ARD could not be made", {
  skip_if_not_installed("ggsurvfit")
  st <- stale_ard_study()
  on.exit(st$done(), add = TRUE)
  s <- st$s
  r <- suppressMessages(.preview_figure(s, "F-14-2-3", fig_design(s$planner, "F-14-2-3"),
                                        max_px = 600,
                                        ard = list(rows = NULL, print = "p", error = "no data")))
  expect_match(r$error, "The preview's ARD could not be made: no data", fixed = TRUE)
})

test_that("replacing a design clears what it owned outside itself, and the dialog lists it", {
  p <- new_planner()
  p <- add_output(p, "T-1", type = "table")
  p <- add_output(p, "T-2", type = "table")
  p <- add_output(p, "F-1", type = "figure")
  p <- set_codelist(p, "F-1", data.frame(variable = "TRT01A", value = c("Drug X", "Control")))
  # the table's own level order is not the figure's
  p <- set_codelist(p, "T-1", data.frame(variable = "SEX", value = c("F", "M")))
  p <- set_fig_ard_source(p, "F-1", "table:T-1")
  p <- set_ard_rows(p, "analyses", "F-1", data.frame(
    analysis_id = "HR", method = "coxph", stringsAsFactors = FALSE))
  p <- set_ard_rows(p, "analyses", "T-2", data.frame(
    analysis_id = "N", method = "summary", stringsAsFactors = FALSE))
  items <- .fig_replace_items(p, "F-1")
  expect_true("Level order cl_trt01a (TRT01A)" %in% items)
  expect_true("The setting to read the ARD of T-1" %in% items)
  expect_true("Analyses of this figure's ARD: HR" %in% items)
  expect_length(items, 3L)
  # in Japanese, in plain words
  ja <- .fig_replace_items(p, "F-1", function(s) tr(s, "ja"))
  expect_true(any(grepl("cl_trt01a", ja, fixed = TRUE)) && all(nzchar(ja)))
  expect_false(any(ja %in% items))
  q <- .fig_clear_owned(p, "F-1")
  expect_length(.fig_replace_items(q, "F-1"), 0L)
  expect_identical(.fig_ard_source(q, "F-1")$kind, "none")
  expect_identical(sheet_rows(q, "codelists", "F-1")$variable, character())
  # what is the other reports' stays
  expect_identical(sheet_rows(q, "codelists", "T-1")$variable, c("SEX", "SEX"))
  expect_identical(ard_rows(q, "analyses", "T-2")$analysis_id, "N")
  # a figure that owns nothing: nothing to list, nothing added
  expect_length(.fig_replace_items(p, "T-1"), 1L)
  expect_identical(nrow(.fig_clear_owned(new_planner(), "F-9")$sheets$report),
                   nrow(new_planner()$sheets$report))
})
