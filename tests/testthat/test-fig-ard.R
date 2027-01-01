# A figure's ARD (#293): where it comes from (the report row's
# ard_source: own, table:<id>, import:<file>), the program's lines that put
# it in `ard`, the check of its source, and the sample's F-14-2-2, which
# reads T-14-2-2's ARD for its number at risk.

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
  p <- set_ard_rows(p, "analyses", "T-1", data.frame(analysis_id = "N", method = "categorical",
                                                     data = "adsl_sub", type = NA))
  p <- set_ard_rows(p, "analyses", "F-1", data.frame(analysis_id = "FIT", method = "survival::survfit",
                                                     data = "adsl_sub", type = "model"))
  p <- set_ard_rows(p, "analyses", "F-2", data.frame(
    analysis_id = c("FIT", "N"), method = c("survival::survfit", "categorical"),
    data = "adsl_sub", type = c("model", NA)))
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
})

test_that("the sample's F-14-2-2 reads T-14-2-2's ARD before its content; F-14-2-3 (a template) reads none", {
  s <- fig_ard_study()
  p <- s$planner
  expect_identical(.fig_ard_source(p, "F-14-2-2"), list(kind = "table", id = "T-14-2-2"))
  code <- program_code(p, "F-14-2-2")
  i_data <- grep("^# ---- data", code)
  i_ard <- which(code == "ard <- read_ard(\"T-14-2-2\")")
  i_content <- grep("^# ---- content", code)
  expect_length(i_ard, 1L)
  expect_true(i_data < i_ard && i_ard < i_content)
  # (the table's own file: read_ard() says to run its ARD program when
  # there is none)
  expect_match(code[i_ard - 1L], "made by programs/ard/T-14-2-2.R", fixed = TRUE)
  # the number at risk is the table's: the figure's code reads `ard`
  expect_true(any(grepl("tfl_km_risk(ard, ", code, fixed = TRUE)))
  expect_false(inherits(tryCatch(parse(text = code), error = function(e) e), "error"))
  # no source: no ARD read
  p0 <- set_fig_ard_source(p, "F-14-2-2", NULL)
  expect_false(any(grepl("^ard <- ", program_code(p0, "F-14-2-2"))))
  # its own: F-14-2-3 has a model item and no item that makes an ARD, so it
  # reads none (tflspec, SR1204)
  po <- set_fig_ard_source(p, "F-14-2-3", "own")
  expect_false("ard <- read_ard(\"F-14-2-3\")" %in% program_code(po, "F-14-2-3"))
  # a figure that reads no ARD and has none: no lines at all (F-14-2-1, its
  # own R; F-14-2-3, a report of the series' KM template, draws from its data)
  expect_null(.fig_ard_lines(p, "F-14-2-1"))
  expect_identical(.fig_ard_source(p, "F-14-2-3")$kind, "none")
  expect_null(.fig_ard_lines(p, "F-14-2-3"))
})

test_that("a figure whose ARD has no rows yet says which and how to make it", {
  skip_if_not_installed("ggsurvfit")
  s <- fig_ard_study()
  # (its table's ARD not made: an official run stopped half way, say)
  r <- suppressMessages(preview_figure(s, "F-14-2-2", max_px = 600))
  expect_match(r$error, "The ARD of T-14-2-2 has no rows yet: make it", fixed = TRUE)
})

test_that("the preview of a figure that reads the table's ARD, and of a template figure that reads none", {
  skip_if_not_installed("ggsurvfit")
  s <- fig_ard_study()
  suppressMessages(update_study_ard(s, "T-14-2-2"))
  r <- preview_figure(s, "F-14-2-2", max_px = 600)
  expect_null(r$error)
  expect_true(file.exists(r$png))
  expect_identical(nrow(r$problems), 0L)
  # for the screen: fewer dots at the same size (a PNG's width: bytes 17-20
  # of its header, big-endian); the size said is the saved one
  w <- function(f) sum(as.integer(readBin(f, "raw", 24L)[17:20]) * 256^(3:0))
  expect_lte(w(r$png), 600)
  full <- preview_figure(s, "F-14-2-2")
  expect_gt(w(full$png), 600)
  expect_equal(r$size$dpi, full$size$dpi)
  # (F-14-2-3 is a report of the series' KM template: no ARD to make first)
  t3 <- preview_figure(s, "F-14-2-3", max_px = 600)
  expect_null(t3$error)
  expect_true(file.exists(t3$png))
})

test_that("a table deleted: the figure's check says so", {
  s <- fig_ard_study()
  p <- s$planner
  # deleted: report_info() of a missing id is the default row (a table), so
  # the id itself is looked for
  expect_false(.is_table(p, "T-99"))
  expect_error(set_fig_ard_source(p, "F-14-2-2", "table:T-99"), "not a table")
  s$planner <- remove_output(p, "T-14-2-2")
  pr <- .fig_ard_problems(s, "F-14-2-2")
  expect_identical(pr$severity, "error")
  expect_match(pr$problem, "T-14-2-2 is not a table of the study [(]deleted")
  # the figures reading a table, for the delete dialog
  expect_identical(.figs_reading_table(p, "T-14-2-2"), "F-14-2-2")
  # a table that is: nothing to say
  s$planner <- p
  expect_identical(nrow(.fig_ard_problems(s, "F-14-2-2")), 0L)
})

test_that("the study review lists a figure's ARD source problem as F04, with its place", {
  s <- fig_ard_study()
  rv <- function(s, lang = "en") {
    r <- study_review(s, "F-14-2-2", data = "none", lang = lang)
    r[r$rule %in% "F04", , drop = FALSE]
  }
  expect_identical(nrow(rv(s)), 0L)
  # a table that is gone: F04, on the report row
  # (set_fig_ard_source() refuses a table the study has not: the object's writer below it)
  s$planner <- .ard_source_put(s$planner, "F-14-2-2", "table:T-GONE")
  r <- rv(s)
  expect_identical(r$rule, "F04")
  expect_identical(c(r$sheet, r$field), c("report", "ard_source"))
  expect_identical(r$args[[1L]], "T-GONE")
  expect_match(r$message, "(deleted, or renamed by hand)", fixed = TRUE)
  expect_identical(.review_target(r, s$planner)$go, "ard")
})

# (a template figure added as Add > Figure > Template does)
tpl_fig_planner <- function(p, name, id, ...) {
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(id, "figure", label = name,
                           template = list(name = name, args = list(...))), "SAF")
  .spec_add_output(p, o, label = name, population = "SAF")
}

# (the km figure with what the removed km_survival type gave: the survival
# curve, median line, risk table, censor marks)
km_survival_args <- list(param = "PFS", by = "TRT01A", population = "SAF", y_type = "survival",
                         median_line = TRUE, risktable = TRUE, censor_mark = TRUE)

test_that("a template figure with analyses of its own reads its own ARD; one without, none", {
  s <- fig_ard_study()
  p <- tpl_fig_planner(s$planner, "tflspec_v1/f_forest_hr", "F-9-1", param = "PFS", population = "SAF",
                       by = "TRT01A", ref_group = "Control")
  expect_true(NROW(ard_rows(p, "analyses", "F-9-1")) > 0L)
  expect_true(is.na(p$sheets$report$ard_source[match("F-9-1", p$sheets$report$output_id)]) ||
                !"ard_source" %in% names(p$sheets$report))
  expect_identical(.fig_ard_source(p, "F-9-1"), list(kind = "own", id = "F-9-1"))
  # a set value wins
  q <- set_fig_ard_source(p, "F-9-1", "table:T-14-2-2")
  expect_identical(.fig_ard_source(q, "F-9-1")$kind, "table")
  # a figure's source is its row's, as before
  expect_identical(.fig_ard_source(p, "F-14-2-4")$kind, "own")
  expect_identical(.fig_ard_source(p, "F-14-2-2")$kind, "table")
  # a template figure that makes no ARD (the KM template's model is no ARD item)
  expect_identical(.fig_ard_source(p, "F-14-2-3")$kind, "none")
})

test_that("preview_figure() draws a template figure as a figure of its own code: its program's data part", {
  skip_if_not_installed("ggsurvfit")
  s <- fig_ard_study()
  s$planner <- do.call(tpl_fig_planner, c(list(s$planner, "tflspec_v1/f_km", "F-9-3"), km_survival_args))
  r <- suppressWarnings(preview_figure(s, "F-9-3", max_px = 600))
  expect_null(r$error)
  expect_true(file.exists(r$png))
  expect_true("adtte_sub" %in% names(r$objects))
  # a figure of its own code, the same way
  r <- suppressWarnings(preview_figure(s, "F-14-2-1", max_px = 600))
  expect_null(r$error)
  expect_true(file.exists(r$png))
})

test_that("a template figure's ARD tabs are on when it makes an ARD (f_forest_hr, f_trend), off when it does not (f_km) (#514)", {
  s <- fig_ard_study()
  p <- tpl_fig_planner(s$planner, "tflspec_v1/f_forest_hr", "F-9-1", param = "PFS", population = "SAF",
                       by = "TRT01A", ref_group = "Control")
  expect_true(.report_uses_ard(p, "F-9-1"))
  p <- tpl_fig_planner(p, "tflspec_v1/f_trend", "F-9-2", from = "ADVS", param = "SYSBP", by = "TRT01A",
                       value = "AVAL", population = "SAF")
  p <- do.call(tpl_fig_planner, c(list(p, "tflspec_v1/f_km", "F-9-3"), km_survival_args))
  expect_false(.report_uses_ard(p, "F-9-3"))
  expect_true(.report_uses_ard(p, "F-9-2"))
  # a table (template or not) and a figure of its own code keep their answers
  expect_true(.report_uses_ard(p, "T-14-1-1"))
  expect_false(.report_uses_ard(p, "F-14-2-1"))
})

test_that("a preview leaves nothing in the global environment, and an object of the user's keeps its value", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  ge <- globalenv()
  had <- exists("adsl", envir = ge, inherits = FALSE)
  was <- if (had) get("adsl", envir = ge)
  assign("adsl", "the user's own", envir = ge)
  withr::defer(if (had) assign("adsl", was, envir = ge) else rm(list = "adsl", envir = ge))
  before <- ls(ge, all.names = TRUE)
  opts <- options()
  # a figure (its program's data part sources programs/tfl/fig_setup.R)
  r <- suppressWarnings(suppressMessages(preview_figure(s, "F-14-2-3", max_px = 600)))
  expect_null(r$error)
  # (the options its setup sets -- warn, the rounding ... -- are the session's again)
  now <- options()
  expect_identical(now[names(opts)], opts)
  expect_identical(grep("^(rtfreporter|tflspec)[.]", setdiff(names(now), names(opts)), value = TRUE), character())
  expect_identical(setdiff(ls(ge, all.names = TRUE), c(before, ".Random.seed")), character())
  expect_identical(get("adsl", envir = ge), "the user's own")
  # a table and a listing (their records made under the study's setup)
  for (id in c("T-14-1-1", "L-16-2-7")) {
    suppressWarnings(suppressMessages(.preview_records(s$planner, id, s$path)))
    expect_identical(setdiff(ls(ge, all.names = TRUE), c(before, ".Random.seed")), character(), label = id)
  }
  expect_identical(get("adsl", envir = ge), "the user's own")
})
