# tfl_ai_check(): an answer through tflspec's own checks, in its context.

ai_answer <- function(task, ...) tfl_ai_parse(c("```yaml", ..., "```"), task)

ai_toc <- function(...) {
  ai_answer("toc", "tflspec_ai: {task: toc, version: 1}", "toc:", ...,
            "assumptions: []")
}

ai_fig <- function(..., id = "F-14-2-1") {
  ai_answer("figure",
            sprintf("tflspec_ai: {task: figure, version: 1, output_id: %s}", id),
            ..., "assumptions: []")
}

# a figure's context: its report's analysis set (its data's `population`), which
# no step of the answer keeps
ai_fig_ctx <- function(...) {
  tfl_ai_context("figure", output_id = "F-14-2-1",
                 population = list(id = "FAS", where = 'FASFL == "Y"'), ...)
}

ai_km <- c(
  "template:",
  "  name: tflspec_v1/f_km",
  "  population: FAS",
  "  param: OS",
  "  by: TRT01P"
)

test_that("a good toc answer has no problems", {
  a <- ai_toc("- {output_id: T-14-1-1, type: table, title: Demographics}",
              "- {output_id: F-14-2-1, type: figure, title: Survival}")
  expect_identical(nrow(tfl_ai_check(a, tfl_ai_context("toc"))), 0L)
  expect_identical(nrow(tfl_ai_check(a)), 0L)
})

test_that("a toc's id twice, a row with no id, a kind guessed: on their rows", {
  a <- ai_toc("- {output_id: T-1, type: table, title: A}",
              "- {output_id: T-1, type: table, title: B}")
  p <- tfl_ai_check(a, tfl_ai_context("toc"))
  expect_identical(p$where, c("toc row 1 field output_id", "toc row 2 field output_id"))
  expect_match(p$problem, "'T-1' is given twice")
  expect_identical(unique(p$severity), "error")

  a <- ai_toc("- {output_id: T-1, type: table, title: A}",
              "- {title: B, population: Safety}")
  p <- tfl_ai_check(a, tfl_ai_context("toc"))
  expect_identical(p$where, "toc row 2 field output_id")
  expect_match(p$problem, "no output_id")

  a <- ai_toc("- {output_id: T-1, type: table, title: A}",
              "- {section: 14.2 Efficacy}")
  p <- tfl_ai_check(a, tfl_ai_context("toc"))
  expect_identical(p$where, "toc row 2 field output_id")
  expect_identical(p$severity, "warning")
  expect_match(p$problem, "read as a section heading and left out")

  a <- ai_toc("- {output_id: T-1, type: chart, title: A}",
              "- {output_id: L-16-1, title: B}")
  p <- tfl_ai_check(a, tfl_ai_context("toc"))
  expect_identical(p$where, c("toc row 1 field type", "toc row 2 field type"))
  expect_identical(p$severity, c("warning", "warning"))
  expect_match(p$problem[1], "'chart' is not table, figure or listing; read as table")
  expect_match(p$problem[2], "blank .* read as listing")
})

test_that("a toc column outside the context's columns is an error", {
  a <- ai_toc("- {output_id: T-1, type: table, title: A, program: t1.R}")
  p <- tfl_ai_check(a, tfl_ai_context("toc", toc_fields = c("type", "title")))
  expect_identical(p$where, "toc row 1 field program")
  expect_match(p$problem, "its columns are output_id, type, title")
  # without a context every field of tfl_read_toc() is a column
  expect_identical(nrow(tfl_ai_check(a)), 0L)
})

test_that("the parse problems come first and an unread answer is not checked", {
  a <- tfl_ai_parse("no block here", "toc")
  p <- tfl_ai_check(a, tfl_ai_context("toc"))
  expect_identical(p$where, "answer")
  a <- ai_toc("- {output_id: T-1, type: table, colour: red}")
  expect_identical(tfl_ai_check(a)$where, "toc row 1 field colour")
})

test_that("a good figure answer has no problems", {
  a <- ai_fig(ai_km)
  ctx <- ai_fig_ctx(datasets = tflspec::tfl_example_adam()["ADTTE"])
  expect_identical(nrow(tfl_ai_check(a, ctx)), 0L)
})

test_that("a figure's template: an argument it does not take, a required one missing", {
  p <- tfl_ai_check(ai_fig(c(ai_km, "  colour: red")), ai_fig_ctx())
  expect_identical(p$severity, "error")
  expect_match(p$problem, "colour", fixed = TRUE)
  p <- tfl_ai_check(ai_fig(ai_km[!grepl("population", ai_km)]), ai_fig_ctx())
  expect_true("error" %in% p$severity)
  expect_true(any(grepl("population", p$where, fixed = TRUE) & grepl("is required", p$problem, fixed = TRUE)))
})

test_that("a figure for another report is an error", {
  p <- tfl_ai_check(ai_fig(ai_km, id = "F-14-2-9"), ai_fig_ctx())
  expect_identical(p$where, "tflspec_ai")
  expect_match(p$problem, "for F-14-2-9; the prompt asked for F-14-2-1")
})

test_that("a template outside the context's is a warning", {
  ctx <- ai_fig_ctx(templates = "tflspec_v1/f_trend")
  p <- tfl_ai_check(ai_fig(ai_km), ctx)
  expect_identical(p$where, "template")
  expect_identical(p$severity, "warning")
  expect_match(p$problem, "tflspec_v1/f_km is not one of the templates offered", fixed = TRUE)
})

test_that("tfl_ai_check() checks its arguments", {
  a <- ai_fig(ai_km)
  expect_error(tfl_ai_check(list()), "tfl_ai_answer")
  expect_error(tfl_ai_check(a, list(task = "figure")), "tfl_ai_context")
  expect_error(tfl_ai_check(a, tfl_ai_context("toc")), "the context is for the toc task")
})

test_that("a table's analysis: `variables` as its method's function takes them", {
  # (the CDISC Pilot arm's drafts: a one-way ANOVA, a regression and an
  # lsmeans_diff, whose formula says what they analyse, were refused for
  # having no variables)
  tbl <- function(...) {
    ai_answer("table", "tflspec_ai: {task: table, version: 1, outputs: [T-1]}",
              "outputs:", "  - id: T-1", "    kind: table",
              "    template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
              "    data:", "      - {id: adsl_sub, from: ADSL, population: SAF}",
              "    analysis:", ..., "    content:",
              "      - table_plan: {cols: TRT01A}", "assumptions: []")
  }
  ctx <- tfl_ai_context("table", outputs = "T-1")
  at <- function(p, id) p$problem[endsWith(p$where, paste0(" ", id, " variables"))]
  p <- tfl_ai_check(tbl(
    "      - id: P_AGE", "        method: oneway",
    "        args: !r formula = AGE ~ TRT01A",
    "      - id: PAIR", "        method: lsmeans_diff",
    "        args: !r 'formula = AGE ~ TRT01A + SEX, method = \"lm\"'",
    "      - id: DOSE", "        method: regression",
    "        args: !r 'formula = AGE ~ TRT01A, method = \"lm\"'",
    "      - id: P_FN", "        method: cardx::ard_stats_oneway_test",
    "        args: !r formula = AGE ~ TRT01A",
    "      - id: N", "        method: total_n",
    "      - id: AGE", "        method: continuous", "        by: [TRT01A]",
    "      - id: P_BAD", "        method: oneway", "        variables: [AGE]",
    "        args: !r formula = AGE ~ TRT01A"), ctx)
  for (id in c("P_AGE", "PAIR", "DOSE", "P_FN", "N")) expect_length(at(p, id), 0L)
  expect_identical(at(p, "AGE"), "is missing: the variables analysed")
  expect_match(at(p, "P_BAD"), "is not taken by oneway: what it analyses is written in `args`",
               fixed = TRUE)
  expect_identical(p$severity[endsWith(p$where, " variables")], c("error", "error"))
})
