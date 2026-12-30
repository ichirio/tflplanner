# (the categorical template the report's own: the sheets hold reports only,
# no study row -- the study's cells are its copy of its series,
# tflspec#1078)
dm_study_planner <- function() {
  p <- add_output(new_planner(), "DM")
  p$sheets$tables <- .normalize_sheet(data.frame(
    output_id = "DM", cols = "TRT01A", rows = "group = variable"), "tables")
  p$sheets$cells <- .normalize_sheet(data.frame(
    output_id = c("DM", "DM", "DM", "DM", "DM"),
    variable = c("categorical", rep("continuous", 4)),
    row = c(NA, "n", "Mean (SD)", "Median", "Min, Max"),
    template = c("{n:.0f} ({p:.1f%})", "{N}", "{mean} ({sd})", "{median}",
                 "{min}, {max}"),
    digits = c(NA, "0", "1,2", "1", "0")), "cells")
  rows_planner(p)
}

dm_ard <- function() {
  cards::ard_stack(
    cards::ADSL, .by = TRT01A,
    cards::ard_continuous(variables = AGE),
    cards::ard_categorical(variables = c(AGEGR1, SEX)),
    .total_n = TRUE)
}

test_that("reading and writing back unchanged changes nothing", {
  p <- dm_study_planner()
  m <- ard_meta(dm_ard())
  st <- builder_read(p, "DM", m)
  expect_equal(st$key, "TRT01A")
  expect_equal(st$rows, c("n", "Mean (SD)", "Median", "Min, Max"))
  expect_equal(st$value, "stat")
  # the decimals the rows print now (their own digits)
  expect_equal(st$digits, c(N = 0L, mean = 1L, sd = 2L, median = 1L, min = 0L, max = 0L))
  expect_equal(st$cat_format, "npct")
  expect_equal(st$variables$variable, c("AGE", "AGEGR1", "SEX"))
  q <- builder_write(p, "DM", st)
  # the order it now states is the only thing written
  expect_equal(sheet_rows(q, "variables", "DM")$order, c("1", "2", "3"))
  expect_true(all(is.na(sheet_rows(q, "variables", "DM")$levels)))
  # (written into the report's YAML, #417: its cells the same plan_cells(),
  # the rows' digits in their templates as the spec writes them -- the
  # spec's, over the study's copy of its series, against the same planner's
  # spec before the write)
  cells_of <- function(x) .builder_args(builder_items(x, "DM"), "plan_cells")
  expect_identical(cells_of(.spec_ensure(q)), cells_of(.spec_ensure(p)))
  expect_identical(nrow(sheet_rows(q, "digits", "DM")), 0L)
  expect_identical(builder_write(q, "DM", builder_read(q, "DM", m))$sheets,
                   q$sheets)
})

test_that("the builder's choices land in the sheets", {
  p <- dm_study_planner()
  m <- ard_meta(dm_ard())
  st <- builder_read(p, "DM", m)
  st$arms$TRT01A <- rev(st$arms$TRT01A)
  st$variables <- st$variables[c(3, 1, 2), ]
  st$variables$label[1] <- "Sex"
  st$levels$SEX <- c("M", "F")
  st$rows <- c("n", "Mean (SD)", "Q1, Q3", "Min, Max")
  st$templates[["Q1, Q3"]] <- "{p25}, {p75}"
  st$digits <- c(N = 0L, mean = 2L, sd = 3L, p25 = 2L, p75 = 2L, min = 1L, max = 1L)
  st$exceptions <- data.frame(variable = "AGE", statistic = "mean", digits = 3L)
  st$cat_format <- "nNpct"
  st$pct_decimals <- 0
  st$header <- "Arm / (N=n)"
  q <- builder_write(p, "DM", st)
  v <- sheet_rows(q, "variables", "DM")
  expect_equal(v$levels[v$variable == "TRT01A"], paste(rev(
    ard_meta(dm_ard())$keys$TRT01A), collapse = " | "))
  expect_equal(v$order[match(c("SEX", "AGE", "AGEGR1"), v$variable)],
               c("1", "2", "3"))
  expect_equal(v$label[v$variable == "SEX"], "Sex")
  expect_equal(v$levels[v$variable == "SEX"], "M | F")
  c <- sheet_rows(q, "cells", "DM")
  expect_equal(c$row[c$variable == "continuous"],
               c("n", "Mean (SD)", "Q1, Q3", "Min, Max"))
  # the rows say no digits of their own: the statistics' decimals are in
  # the templates, as the report's YAML has them (#417); AGE's own mean its
  # own rows
  expect_true(all(is.na(c$digits[c$variable == "continuous"])))
  expect_equal(c$template[c$variable == "continuous"],
               c("{N:.0f}", "{mean:.2f} ({sd:.3f})", "{p25:.2f}, {p75:.2f}", "{min:.1f}, {max:.1f}"))
  expect_equal(c$template[c$variable %in% "AGE" & c$row %in% "Mean (SD)"], "{mean:.3f} ({sd:.3f})")
  expect_equal(c$template[c$variable %in% "categorical"],
               "{n:.0f}/{N:.0f} ({p:.0f%})")
  # (the "Arm / (N=n)" lines are the report's own header already --
  # style_table's "Characteristic / (N={n})" since tflspec#1117: no
  # rows of its own, as test-col-header-form)
  expect_equal(nrow(sheet_rows(q, "col_header", "DM")), 0)
  # and reads back as written
  back <- builder_read(q, "DM", m)
  expect_equal(back$rows, st$rows)
  expect_equal(back$digits[c("mean", "sd")], c(mean = 2L, sd = 3L))
  # (a variable's own decimals read back from its own rows: commit 6b)
  expect_equal(back$cat_format, "nNpct")
  expect_equal(back$variables$variable, c("SEX", "AGE", "AGEGR1"))
})

test_that("the preview is the table rtfreporter lays out", {
  p <- dm_study_planner()
  d <- rtfreporter::normalize_ard(dm_ard())
  pages <- preview_pages(p, "DM", d)
  expect_s3_class(pages[[1]], "rtftable")
  # (the series' stub indents a statistic under its variable)
  expect_true(any(vapply(pages[[1]]$data, function(v) "Mean (SD)" %in% trimws(v, whitespace = "[ \u00a0]"),
                         NA)))
  h <- as.character(preview_html(pages))
  expect_match(h, "<table class=\"rp-pv")
  expect_match(h, "Mean (SD)", fixed = TRUE)
})

test_that("several column variables: written as tables$cols A | B, read back in order", {
  p <- dm_study_planner()
  m <- ard_meta(dm_ard())
  st <- builder_read(p, "DM", m)
  expect_type(st$arms, "list")
  expect_identical(names(st$arms), "TRT01A")
  # SEX across the columns (not a row variable any more)
  st$variables <- st$variables[st$variables$variable != "SEX", ]
  st$key <- c("TRT01A", "SEX")
  st$arms <- list(TRT01A = rev(m$keys$TRT01A), SEX = c("M", "F"))
  q <- builder_write(p, "DM", st)
  expect_identical(sheet_rows(q, "tables", "DM")$cols, "TRT01A | SEX")
  v <- sheet_rows(q, "variables", "DM")
  expect_identical(v$levels[v$variable == "SEX"], "M | F")
  back <- builder_read(q, "DM", m)
  expect_identical(back$key, c("TRT01A", "SEX"))
  expect_identical(back$arms$SEX, c("M", "F"))
  expect_identical(back$arms$TRT01A, rev(m$keys$TRT01A))
})

test_that("a categorical format the standards do not have is the table's own", {
  r <- .cat_read("{n}/{N} ({p:.0f%})")
  expect_identical(r$key, "own")
  expect_identical(r$own, "{n}/{N} ({p:.0f%})")
  expect_identical(.cat_template("own", 1, own = r$own), r$own)
  f <- .cat_formats()
  expect_identical(.cat_read(.cat_template(f$key[1], 1))$key, f$key[1])
})

test_that("one's own categorical format is written; left blank, nothing is", {
  skip_on_cran()
  p <- dm_study_planner()
  m <- ard_meta(dm_ard())
  st <- builder_read(p, "DM", m)
  st$cat_format <- "own"
  st$cat_own <- "{n} [{p:.0f%}]"
  q <- builder_write(p, "DM", st)
  c <- sheet_rows(q, "cells", "DM")
  expect_equal(c$template[c$variable %in% "categorical"], "{n} [{p:.0f%}]")
  back <- builder_read(q, "DM", m)
  expect_equal(back$cat_format, "own")
  expect_equal(back$cat_own, "{n} [{p:.0f%}]")
  st$cat_own <- NA_character_
  q <- builder_write(p, "DM", st)
  expect_false(any(is.na(sheet_rows(q, "cells", "DM")$template)))
})

test_that("a variable's rows under a level of another: read, written, unchanged when untouched", {
  p <- dm_study_planner()
  m <- ard_meta(dm_ard())
  st <- builder_read(p, "DM", m)
  expect_true(all(is.na(st$variables$under)))
  # SEX's rows under AGEGR1's first level (a layout test, not a sensible table)
  st$variables$under[st$variables$variable == "SEX"] <- "AGEGR1: <65"
  q <- builder_write(p, "DM", st)
  vr <- sheet_rows(q, "variables", "DM")
  expect_identical(vr$under[vr$variable == "SEX"], "AGEGR1: <65")
  st2 <- builder_read(q, "DM", m)
  expect_identical(st2$variables$under[st2$variables$variable == "SEX"], "AGEGR1: <65")
  # read and written back unchanged: nothing changes
  expect_identical(builder_write(q, "DM", st2)$sheets, q$sheets)
  # blank again: the column is cleared
  st2$variables$under[st2$variables$variable == "SEX"] <- NA_character_
  vr3 <- sheet_rows(builder_write(q, "DM", st2), "variables", "DM")
  expect_true(is.na(vr3$under[vr3$variable == "SEX"]))
})

test_that("the sample's T-14-1-5 nests the Asian sub-categories; T-14-1-6 has two blocks", {
  skip_on_cran()
  home <- withr_tempdir()
  withr::local_options(tflplanner.home = home)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy())
  v5 <- sheet_rows(s$planner, "variables", "T-14-1-5")
  expect_identical(v5$under[v5$variable == "ASIANSUB"], "RACE: Asian")
  expect_true(any(grepl("plan_nest(ASIANSUB = c(RACE = \"Asian\"))",
                        program_code(s$planner, "T-14-1-5"), fixed = TRUE)))
  v6 <- sheet_rows(s$planner, "variables", "T-14-1-6")
  expect_true(all(is.na(v6$under)))
  expect_false(any(grepl("plan_nest", program_code(s$planner, "T-14-1-6"), fixed = TRUE)))
  # the same data: the sub-race derived for demonstration, a Total column
  ad <- s$planner$ard$analysis_data
  d5 <- ad[ad$output_id %in% "T-14-1-5" & ad$data_id == "adsl_enr", ]
  expect_match(d5$derive, "ASIANSUB = dplyr::case_when(", fixed = TRUE)
  # the other demographics too: only RACE has more than two levels with
  # rows under one of them
  # (the variables in their order; a column's levels row has none)
  for (v in list(v5, v6)) {
    v <- v[!is.na(v$order), ]
    expect_identical(v$variable[order(as.integer(v$order))],
                     c("AGE", "AGEGR1", "SEX", "RACE", "ASIANSUB", "ETHNIC"))
  }
  a5 <- ard_rows(s$planner, "analyses", "T-14-1-5")
  expect_setequal(a5$analysis_id, c("BIGN", "RACE", "ASIANSUB", "CONT", "CAT"))
  expect_true(all(a5$overall[a5$analysis_id != "BIGN"] %in% "TRUE"))
})

test_that("the preview says each page's heading where the report prints one", {
  d <- data.frame(PARAM = rep(c("ALT (U/L)", "Hemoglobin (g/L)"), each = 2L), row = c("a", "b"), n = c("1", "2"))
  pages <- rtfreporter::as_rtftables(d, split = "by_value", group_col = "PARAM")
  names(pages) <- c("Parameter: ALT (U/L)", "Parameter: Hemoglobin (g/L)...2")
  # (the page names print nowhere: no heading)
  expect_no_match(as.character(preview_html(pages)), "rp-pv-heading", fixed = TRUE)
  for (i in 1:2) attr(pages[[i]], "rtf_heading_at") <- "title"
  h <- as.character(preview_html(pages))
  expect_match(h, "<div class=\"rp-pv-heading\">Parameter: ALT (U/L)</div>", fixed = TRUE)
  expect_match(h, "<div class=\"rp-pv-heading\">Parameter: Hemoglobin (g/L)</div>", fixed = TRUE)
})
