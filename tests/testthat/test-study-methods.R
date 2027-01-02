# The study review and the AI drafts read the ARD methods and the templates
# of the study's copy of its series: a company's own method may be named, and
# so may its own figure template.  Fictional data only.

sm_series <- function() {
  root <- .home_series_dir()
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  file.copy(tflspec::tfl_series_dir("tflspec_v1"), root, recursive = TRUE)
  d <- file.path(root, "acme_v1")
  file.rename(file.path(root, "tflspec_v1"), d)
  for (f in list.files(d, "[.]yml$", recursive = TRUE, full.names = TRUE)) {
    writeLines(gsub("tflspec_v1", "acme_v1", readLines(f, encoding = "UTF-8"), fixed = TRUE), f, useBytes = TRUE)
  }
  f <- file.path(d, "ard_methods.yml")
  m <- tflspec::tfl_read_ard_methods(f)
  x <- m[m$method == "continuous", ]
  x$method <- "acme_summary"
  x$label <- "Acme summary"
  tflspec::tfl_write_ard_methods(rbind(m, x), f)
  # a figure template of its own
  t <- file.path(d, "templates", "f_trend.yml")
  y <- sub("^name: f_trend$", "name: f_acme", readLines(t, encoding = "UTF-8"))
  writeLines(y, file.path(d, "templates", "f_acme.yml"), useBytes = TRUE)
  d
}
sm_study <- function() {
  sm_series()
  suppressMessages(create_study("ACME-1", series = "acme_v1"))
}
sm_answer <- function(method) {
  tfl_ai_parse(c("```yaml", "tflspec_ai: {task: table, version: 1, outputs: [T-1]}", "outputs:", "- id: T-1", "  kind: table",
                 "  label: Demographics", "  template: {name: [acme_v1/page_standard, acme_v1/style_table]}", "  data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
                 "  analysis:", paste0("  - {id: AGE, data: adsl_sub, method: ", method, ", variables: AGE, by: TRT01A}"),
                 "  content:", "  - table_plan: {cols: TRT01A}", "```"), "table")
}

test_that("an AI draft may name the study's own method, and is told of it", {
  local_home()
  s <- sm_study()
  ctx <- tfl_ai_context("table", outputs = "T-1", study_dir = s$path)
  said <- function(m, x = ctx) {
    p <- tfl_ai_check(sm_answer(m), x)
    grepl("is not a method", p$problem, fixed = TRUE)
  }
  expect_false(any(said("acme_summary")))
  expect_true(any(said("acme_other")))
  # (with no study: the shipped series' methods)
  expect_true(any(said("acme_summary", tfl_ai_context("table", outputs = "T-1"))))
  p <- tfl_ai_prompt("table", ctx)
  expect_match(p$system, "- `acme_summary`: Acme summary", fixed = TRUE)
  expect_match(format(tfl_ai_repair_prompt(sm_answer("acme_other"), context = ctx)), "acme_summary", fixed = TRUE)
  # nothing is left set
  expect_null(getOption("tflspec.ard_methods"))
  expect_false("acme_summary" %in% tflspec::tfl_ard_methods()$method)
})

test_that("a figure's context takes the study's templates", {
  local_home()
  s <- sm_study()
  ctx <- tfl_ai_context("figure", output_id = "F-1", templates = "acme_v1/f_acme", study_dir = s$path)
  expect_identical(ctx$templates, "acme_v1/f_acme")
  expect_identical(ctx$series, "acme_v1")
  expect_error(tfl_ai_context("figure", output_id = "F-1", templates = "tflspec_v1/f_trend", study_dir = s$path),
               "acme_v1/f_acme")
  expect_error(tfl_ai_context("figure", output_id = "F-1", templates = "acme_v1/f_acme"), "tflspec_v1/f_trend")
  expect_error(tfl_ai_context("figure", output_id = "F-1", study_dir = "no-such-folder"), "study folder")
})

test_that("the review knows the kind of the study's own method (A05), and does not call it unknown", {
  local_home()
  s <- sm_study()
  p <- s$planner
  r <- .rv_study()
  a <- r$ard$analyses
  a$method[a$analysis_id == "AGE"] <- "acme_summary"
  a$variables[a$analysis_id == "AGE"] <- "SEX"
  for (id in unique(a$output_id)) p <- add_output(p, id, type = "table")
  r$ard$analyses <- a
  for (k in names(r$ard)) p <- set_ard_rows(p, k, "", r$ard[[k]])
  f <- .cov_rv_facts(r)
  rows <- as.data.frame(review_problems(p, facts = f))
  expect_true("AGE" %in% rows$row[rows$rule == "A05"])
  expect_false(any(grepl("unknown method", rows$message)))
  # the app's Check tab, another way in: the same rows
  local_mocked_bindings(review_facts = function(...) f)
  s$planner <- p
  a05 <- function() {
    x <- as.data.frame(study_review(s, ard = FALSE))
    "AGE" %in% x$row[x$rule == "A05"]
  }
  expect_true(a05())
  # ... and what the open report's own forms say of it
  id <- rows$output_id[rows$rule == "A05" & rows$row == "AGE"][1L]
  kept <- new.env()
  own <- function() as.data.frame(.review_of_report(s, id, "en", kept))
  expect_true("AGE" %in% own()$row[own()$rule == "A05"])
  # its methods file changed since: not the rows of before
  g <- file.path(s$path, "spec", "series", "acme_v1", "ard_methods.yml")
  m <- tflspec::tfl_read_ard_methods(g)
  tflspec::tfl_write_ard_methods(m[m$method != "acme_summary", ], g)
  expect_false(a05())
  expect_false("AGE" %in% own()$row[own()$rule == "A05"])
})
