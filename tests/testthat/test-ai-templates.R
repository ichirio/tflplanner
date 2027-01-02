# tfl_ai_prepare(unit = "toc", templates = TRUE / FALSE): the requests ask for a template
# where one fits (listed from the registry), or the code SPEC only (as
# before); an answer's template checked, expanded and built; the
# comparison of the two

aitpl_study <- function(root) {
  ad <- file.path(root, "adam")
  dir.create(ad, recursive = TRUE, showWarnings = FALSE)
  for (x in c("adsl", "adae", "adrs", "adlb", "adtte")) {
    df <- getExportedValue("tflspec", x)
    for (v in names(df)) if (is.factor(df[[v]])) df[[v]] <- as.character(df[[v]])
    haven::write_xpt(df, file.path(ad, paste0(x, ".xpt")))
  }
  normalizePath(ad, winslash = "/")
}
aitpl_book <- function() system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner")
aitpl_answer <- function(...) paste(c("```yaml", ..., "```"), collapse = "\n")

test_that("templates = TRUE / FALSE: the setting at each request's head; FALSE as before", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  ad <- aitpl_study(root)
  d1 <- file.path(root, "with")
  d0 <- file.path(root, "without")
  copy_init_series(d1)
  r1 <- tfl_ai_prepare(unit = "toc", d1, aitpl_book(), adam = ad, quiet = TRUE, size = 3L)
  copy_init_series(d0)
  r0 <- tfl_ai_prepare(unit = "toc", d0, aitpl_book(), adam = ad, quiet = TRUE, size = 3L, templates = FALSE)
  expect_true(r1$templates)
  expect_false(r0$templates)
  expect_identical(r1$requests$request, r0$requests$request)
  expect_error(tfl_ai_prepare(unit = "toc", d0, aitpl_book(), adam = ad, quiet = TRUE, templates = "prefer"),
               "TRUE .* or FALSE")
  for (i in seq_len(nrow(r1$requests))) {
    with <- readLines(file.path(d1, r1$requests$file[i]), encoding = "UTF-8")
    without <- readLines(file.path(d0, r0$requests$file[i]), encoding = "UTF-8")
    at <- match("<!-- templates: TRUE -->", with)
    expect_false(is.na(at))
    expect_false(any(grepl("templates:", without, fixed = TRUE)))
    expect_false(any(grepl("## Templates first", without, fixed = TRUE)))
    # the same request but the setting's line and the templates' part
    ts <- grep("^Templates: ", with)[1L]
    sep <- ts + match(TRUE, grepl("^## ", with[-seq_len(ts)]))
    keep <- with[-c(at, seq(ts, sep - 1L))]
    expect_identical(keep[keep != ""], without[without != ""], info = r1$requests$request[i])
  }
  # a table's request names the likely table templates, a figure's the figures'
  t1 <- paste(readLines(file.path(d1, "ai", "requests", "ae-1.md"), encoding = "UTF-8"), collapse = "
")
  expect_match(t1, "- T-14-3-1: `tflspec_v1/t_ae_soc_pt`", fixed = TRUE)
  expect_false(grepl("`km`", t1, fixed = TRUE))
  f1 <- paste(readLines(file.path(d1, "ai", "requests", "figure-1.md"), encoding = "UTF-8"), collapse = "
")
  expect_match(f1, "- F-14-2-2: [^
]*`tflspec_v1/f_km")
  expect_false(grepl("`demog`", f1, fixed = TRUE))
  # all of them, with their arguments, in the file every request names
  tp <- paste(readLines(file.path(d1, "ai", "templates.md"), encoding = "UTF-8"), collapse = "
")
  expect_match(tp, "- `tflspec_v1/t_hierarchy`: Records by hierarchy (table, series tflspec_v1)", fixed = TRUE)
  expect_false(grepl("- `hierarchical`:", tp, fixed = TRUE))
  expect_match(tp, "  - `population` [target]*", fixed = TRUE)
  expect_match(tp, "  - `where` [target] (r)", fixed = TRUE)
  expect_match(tp, "- `tflspec_v1/f_km`:", fixed = TRUE)
  # the agent's instructions say it too
  da <- file.path(root, "agent")
  copy_init_series(da)
  ra <- tfl_ai_prepare(unit = "toc", da, aitpl_book(), adam = ad, quiet = TRUE, size = 3L)
  ag <- readLines(file.path(da, "ai", "AGENTS.md"), encoding = "UTF-8")
  expect_true(any(grepl("## Templates first", ag, fixed = TRUE)))
  expect_match(ra$agent_prompt, "template where one fits", fixed = TRUE)
  db <- file.path(root, "agent0")
  copy_init_series(db)
  rb <- tfl_ai_prepare(unit = "toc", db, aitpl_book(), adam = ad, quiet = TRUE, size = 3L, templates = FALSE)
  expect_false(any(grepl("## Templates first", readLines(file.path(db, "ai", "AGENTS.md")), fixed = TRUE)))
  expect_false(grepl("template", rb$agent_prompt, fixed = TRUE))
})

test_that("answers with templates: checked, written, built (RTF, PNG); a bad argument a repair", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if_not_installed("rtfreporter")
  skip_if_not_installed("ggsurvfit")
  root <- withr::local_tempdir()
  ad <- aitpl_study(root)
  d <- file.path(root, "study")
  copy_init_series(d)
  r <- tfl_ai_prepare(unit = "toc", d, aitpl_book(), adam = ad, quiet = TRUE, size = 3L)
  ai_drafts_from_answer(d, aitpl_answer(
    "tflspec_ai: {task: table, version: 1, outputs: [T-14-1-1]}",
    "outputs:",
    "  - id: T-14-1-1",
    "    kind: table",
    "    label: Demographic and Baseline Characteristics",
"    template: {name: tflspec_v1/t_dm_baseline, from: ADSL, population: SAF, by: TRT01A, continuous: AGE, categorical: [AGEGR1, SEX, RACE]}",
    "    page: {titles: {\"1\": {center: Table 14.1.1}}}",
    "assumptions: []"), "table")
  ai_drafts_from_answer(d, aitpl_answer(
    "tflspec_ai: {task: table, version: 1, outputs: [T-14-3-1]}",
    "outputs:",
    "  - id: T-14-3-1",
    "    kind: table",
    "    label: Treatment-Emergent Adverse Events by System Organ Class and Preferred Term",
"    template: {name: tflspec_v1/t_hierarchy, population: SAF, from: ADAE, by: TRT01A, hierarchy: [AEBODSYS, AEDECOD], where: TRTEMFL == \"Y\", any_row: true, any_row_label: Any TEAE}",
    "    content:",
    "      - plan_paginate_rows: {max_rows: 18}",
    "    page: {titles: {\"1\": {center: Table 14.3.1}}}",
    "assumptions: []"), "table")
  ai_drafts_from_answer(d, aitpl_answer(
    "tflspec_ai: {task: table, version: 1, outputs: [T-14-3-5]}",
    "outputs:",
    "  - id: T-14-3-5",
    "    kind: table",
    "    label: Laboratory values and change from baseline",
"    template:",
    "      name: tflspec_v1/t_by_visit", "      population: SAF",
    "      from: ADLB", "      by: TRT01A", "      param: [ALT, AST]", "      colour: red",
    "    page: {titles: {\"1\": {center: Table 14.3.5}}}",
    "assumptions: []"), "table")
  ai_drafts_from_answer(d, aitpl_answer(
    "tflspec_ai: {task: figure, version: 1, output_id: F-14-2-2}",
    "template: {name: tflspec_v1/f_km, from: ADTTE, population: ITT, param: OS, by: TRT01A, time_unit: months, median_line: true, x_label: Months since randomisation}",
    "assumptions: []"), "figure")
  res <- suppressMessages(tfl_ai_run(d))
  rp <- res$reports
  st <- stats::setNames(rp$status, rp$output_id)
  # (built: tfl_check_spec()'s warnings reach the status since 6-4-3-3, and do not stop the build)
  expect_true(all(st[c("T-14-1-1", "T-14-3-1", "F-14-2-2")] %in% c("ok", "warning")),
              info = paste(rp$output_id, rp$status, rp$first, collapse = " | "))
  for (id in c("T-14-1-1", "T-14-3-1", "F-14-2-2")) {
    expect_true(file.exists(file.path(d, rp$rtf[rp$output_id == id])), info = id)
  }
  expect_true(file.exists(file.path(d, rp$png[rp$output_id == "F-14-2-2"])))
  # the report file keeps the template, as answered
  y <- yaml::read_yaml(file.path(d, "ai", "spec", "outputs", "T-14-3-1.yml"))
  expect_identical(y$template$name, "tflspec_v1/t_hierarchy")
  # a template figure keeps the arguments it was answered with
  y <- yaml::read_yaml(file.path(d, "ai", "spec", "outputs", "F-14-2-2.yml"))
  expect_identical(y$template$x_label %||% y$template$args$x_label, "Months since randomisation")
  # a bad argument: an error that names the template's parameters, a repair
  expect_identical(unname(st["T-14-3-5"]), "error")
  expect_match(rp$first[rp$output_id == "T-14-3-5"],
               "colour is not an argument of template tflspec_v1/t_by_visit; its parameters are population",
               fixed = TRUE)
  expect_true(file.exists(file.path(d, "ai", "repairs", "labs-1.md")))
  # the repaired answer: built
  f <- file.path(d, "ai", "spec", "outputs", "T-14-3-5.yml")
  a <- readLines(f, encoding = "UTF-8")
  a <- sub(", colour: red", "", a, fixed = TRUE)
  writeLines(a[!grepl("^[[:space:]]*colour: red[[:space:]]*$", a)], f)
  res <- suppressMessages(tfl_ai_run(d))
  rp <- res$reports
  expect_identical(rp$status[rp$output_id == "T-14-3-5"], "ok")
  expect_true(file.exists(file.path(d, rp$rtf[rp$output_id == "T-14-3-5"])))
  status <- readLines(file.path(d, "ai", "status.md"), encoding = "UTF-8")
  expect_true("templates: TRUE" %in% status)
  # the comparison: one row a report, what it was answered with, its values,
  # its check, its repairs
  ai_drafts_from_answer(d, aitpl_answer(
    "tflspec_ai: {task: table, version: 1, outputs: [T-14-2-1]}",
    "outputs:",
    "  - id: T-14-2-1",
    "    kind: table",
    "    template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
    "    label: Sex by arm",
    "    data:",
    "      - {id: adsl_sub, from: ADSL, population: ITT}",
    "    analysis:",
    "      - {id: SEX, method: categorical, data: adsl_sub, by: [TRT01A], variables: [SEX]}",
    "    content:",
    "      - table_plan: {cols: TRT01A, rows: {group: variable}}",
    "    page: {titles: {\"1\": {center: Table 14.2.1}}}",
    "assumptions: []"), "table")
  cmp <- tfl_ai_compare(d)
  expect_true(file.exists(file.path(d, "ai", "compare.csv")))
  expect_identical(names(cmp), c("output_id", "request", "templates", "answered_with", "values",
                                 "check", "repairs"))
  expect_setequal(cmp$output_id, r$toc$toc_id)
  by_id <- function(col) stats::setNames(cmp[[col]], cmp$output_id)
  expect_identical(unname(by_id("answered_with")[c("T-14-1-1", "T-14-3-1", "T-14-3-5", "F-14-2-2",
                                                   "T-14-2-1")]),
                   c("template:tflspec_v1/t_dm_baseline", "template:tflspec_v1/t_hierarchy",
                     "template:tflspec_v1/t_by_visit", "template:tflspec_v1/f_km", "code"))
  expect_true(all(cmp$templates))
  expect_identical(unname(by_id("repairs")[c("T-14-3-5", "T-14-1-1")]), c(1L, 0L))
  expect_true(all(cmp$check %in% c("ok", "warning")))
  expect_true(by_id("values")[["T-14-2-1"]] > by_id("values")[["T-14-1-1"]])
  expect_identical(utils::read.csv(file.path(d, "ai", "compare.csv"), stringsAsFactors = FALSE)$output_id,
                   cmp$output_id)
  # an unknown template
  bad <- tfl_ai_parse(aitpl_answer(
    "tflspec_ai: {task: table, version: 1, outputs: [T-1]}",
    "outputs:", "  - {id: T-1, kind: table, template: {name: demo}}", "assumptions: []"), "table")
  p <- tfl_ai_check(bad, tfl_ai_context("table", outputs = "T-1"))
  expect_true(any(grepl("'demo' is not a template of the study's series", p$problem, fixed = TRUE)),
              info = paste(p$problem, collapse = " | "))
  # a figure report in a table answer: its kind said, not its template
  fig <- tfl_ai_parse(aitpl_answer(
    "tflspec_ai: {task: table, version: 1, outputs: [F-1]}",
    "outputs:", "  - {id: F-1, kind: figure, template: {name: tflspec_v1/f_km, by: TRT01A}}", "assumptions: []"), "table")
  p <- tfl_ai_check(fig, tfl_ai_context("table", outputs = "F-1"))
  expect_true(any(grepl("F-1 is figure; this task writes tables and listings", p$problem, fixed = TRUE)),
              info = paste(p$problem, collapse = " | "))
  expect_false(any(grepl("is not a template", p$problem, fixed = TRUE)))
})

test_that("what every request repeats is a file, written once", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  ad <- aitpl_study(root)
  d1 <- file.path(root, "with")
  d0 <- file.path(root, "without")
  copy_init_series(d1)
  r1 <- tfl_ai_prepare(unit = "toc", d1, aitpl_book(), adam = ad, quiet = TRUE, size = 3L)
  copy_init_series(d0)
  r0 <- tfl_ai_prepare(unit = "toc", d0, aitpl_book(), adam = ad, quiet = TRUE, size = 3L, templates = FALSE)
  for (f in c("ai/instructions-table.md", "ai/instructions-figure.md", "ai/templates.md")) {
    expect_true(f %in% r1$files, info = f)
  }
  expect_false(file.exists(file.path(d0, "ai", "templates.md")))
  # the instructions once, with the header's place holders; no template list
  it <- readLines(file.path(d1, "ai", "instructions-table.md"), encoding = "UTF-8")
  expect_true(any(grepl("outputs: [\"<id>\", \"<id>\"]", it, fixed = TRUE)))
  expect_false(any(grepl("### The templates", it, fixed = TRUE)))
  expect_identical(it, readLines(file.path(d0, "ai", "instructions-table.md"), encoding = "UTF-8"))
  tp <- paste(readLines(file.path(d1, "ai", "templates.md"), encoding = "UTF-8"), collapse = "\n")
  expect_match(tp, "- `tflspec_v1/t_hierarchy`: Records by hierarchy", fixed = TRUE)
  expect_match(tp, "- `tflspec_v1/f_km`:", fixed = TRUE)
  expect_match(tp, "as the schema of `instructions-table.md` says", fixed = TRUE)
  # a request: the files named, its header, the likely templates; no copies
  ae <- paste(readLines(file.path(d1, "ai", "requests", "ae-1.md"), encoding = "UTF-8"), collapse = "\n")
  expect_lt(nchar(ae), 8000)
  expect_match(ae, "Follow `instructions-table.md`", fixed = TRUE)
  expect_match(ae, "- T-14-3-1: `tflspec_v1/t_ae_soc_pt`", fixed = TRUE)
  expect_match(ae, "`adam_summary.md`: name only", fixed = TRUE)
  expect_false(grepl("```yaml", ae, fixed = TRUE))
  expect_false(grepl("### ADSL", ae, fixed = TRUE))
  fg <- paste(readLines(file.path(d1, "ai", "requests", "figure-1.md"), encoding = "UTF-8"), collapse = "\n")
  expect_match(fg, "Follow `instructions-figure.md`", fixed = TRUE)
  expect_match(fg, "- F-14-2-2: `tflspec_v1/f_km", fixed = TRUE)
  ae0 <- paste(readLines(file.path(d0, "ai", "requests", "ae-1.md"), encoding = "UTF-8"), collapse = "\n")
  expect_false(grepl("templates", ae0, fixed = TRUE))
  # AGENTS.md says to read them
  ag <- paste(readLines(file.path(d1, "ai", "AGENTS.md"), encoding = "UTF-8"), collapse = "\n")
  expect_match(ag, "`instructions-table.md`", fixed = TRUE)
  expect_match(ag, "Read `templates.md` once", fixed = TRUE)
  expect_identical(readLines(file.path(d1, ".github", "copilot-instructions.md")),
                   readLines(file.path(d1, "AGENTS.md")))
  # the likely templates, from a title
  # (by the labels: "Demographics", then t_shift's "Shift from baseline";
  # only the series' templates, 6-3-3-4; no sample, 6-3-3-3)
  expect_identical(.ai_templates_likely("Demographic and Baseline Characteristics", "table")[1:2],
                   c("tflspec_v1/t_dm_baseline", "tflspec_v1/t_shift"))
  expect_false("demog" %in% .ai_templates_likely("Demographic and Baseline Characteristics", "table"))
  expect_identical(.ai_templates_likely("Listing of Deaths", "table"), "tflspec_v1/l_records")
  expect_identical(.ai_templates_likely("", "table"), character())
  # the maximum severity table (SR1512) is proposed for a title that asks for the adverse events by SOC
  # and PT and by severity (severity, intensity, the maximum); not for severity alone, a plain SOC/PT
  # title, or a toxicity grade (worst_var would have to be changed)
  sev <- "tflspec_v1/t_ae_sev_soc_pt"
  for (t in c("Adverse events by SOC, PT and maximum severity", "TEAEs by SOC / PT and severity",
              "Adverse events by system organ class, preferred term and intensity",
              "\u5668\u5b98\u5225\u5927\u5206\u985e\u30fb\u57fa\u672c\u8a9e\u5225\u306e\u6700\u5927\u91cd\u75c7\u5ea6\u5225\u6709\u5bb3\u4e8b\u8c61")) {
    expect_true(sev %in% .ai_templates_likely(t, "table"), info = t)
  }
  for (t in c("TEAEs by SOC / PT", "Adverse events by SOC and PT", "Serious adverse events by SOC and PT",
              "Treatment-related adverse events by SOC and PT", "Summary of adverse events", "TEAEs by severity",
              "Adverse events by maximum severity", "Adverse events by toxicity grade",
              "Adverse events by SOC, PT and toxicity grade", "Laboratory shift to grade 3 or 4",
              "Most common adverse events by preferred term")) {
    expect_false(sev %in% .ai_templates_likely(t, "table"), info = t)
  }
  # the seven ready-made tables (SR1450 to SR1458): each for its own title, never for a neighbour's
  tier3 <- list(
    "Overview of adverse events" = "t_ae_overview", "Summary of adverse events" = "t_ae_overview",
    "Adverse events by SOC and PT" = "t_ae_soc_pt", "TEAEs by SOC / PT" = "t_ae_soc_pt",
    "Serious adverse events by SOC and PT" = "t_ae_ser_soc_pt",
    "Treatment-related adverse events by SOC and PT" = "t_ae_related_soc_pt",
    "Adverse events leading to discontinuation by SOC and PT" = "t_ae_disc_soc_pt",
    "Laboratory values by visit" = "t_lab_by_visit", "Vital signs by visit" = "t_vs_by_visit",
    "\u6709\u5bb3\u4e8b\u8c61\u306e\u6982\u8981" = "t_ae_overview",
    "\u6709\u5bb3\u4e8b\u8c61\uff08SOC\u30fbPT \u5225\uff09" = "t_ae_soc_pt",
    "\u91cd\u7be4\u306a\u6709\u5bb3\u4e8b\u8c61\uff08SOC\u30fbPT \u5225\uff09" = "t_ae_ser_soc_pt",
    "\u95a2\u9023\u3042\u308a\u306e\u6709\u5bb3\u4e8b\u8c61\uff08SOC\u30fbPT \u5225\uff09" = "t_ae_related_soc_pt",
    "\u4e2d\u6b62\u306b\u81f3\u3063\u305f\u6709\u5bb3\u4e8b\u8c61\uff08SOC\u30fbPT \u5225\uff09" = "t_ae_disc_soc_pt",
    "\u691c\u67fb\u5024\uff08\u6765\u9662\u5225\uff09" = "t_lab_by_visit",
    "\u30d0\u30a4\u30bf\u30eb\u30b5\u30a4\u30f3\uff08\u6765\u9662\u5225\uff09" = "t_vs_by_visit")
  all7 <- paste0("tflspec_v1/", c("t_ae_overview", "t_ae_soc_pt", "t_ae_ser_soc_pt", "t_ae_related_soc_pt",
                                  "t_ae_disc_soc_pt", "t_lab_by_visit", "t_vs_by_visit"))
  for (t in names(tier3)) {
    got <- intersect(.ai_templates_likely(t, "table"), all7)
    expect_identical(got, paste0("tflspec_v1/", tier3[[t]]), info = t)
  }
  # (no ready-made table for a neighbour's title)
  for (t in c("TEAEs by severity", "Adverse events by maximum severity", "Adverse events by toxicity grade",
              "Laboratory shift table", "Laboratory shift to grade 3 or 4", "Vital signs, change from baseline",
              "Most common adverse events by preferred term", "Demographic and Baseline Characteristics")) {
    expect_identical(intersect(.ai_templates_likely(t, "table"), all7), character(), info = t)
  }
})

test_that("tfl_ai_compare(): a study without templates; no answer; a repair counted once", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  ad <- aitpl_study(root)
  d <- file.path(root, "study")
  copy_init_series(d)
  r <- tfl_ai_prepare(unit = "toc", d, aitpl_book(), adam = ad, quiet = TRUE, size = 3L, templates = FALSE)
  cmp <- tfl_ai_compare(d, file = NULL)
  expect_false(file.exists(file.path(d, "ai", "compare.csv")))
  expect_setequal(cmp$output_id, r$toc$toc_id)
  expect_false(any(cmp$templates))
  expect_true(all(is.na(cmp$answered_with)))
  expect_true(all(cmp$check == "no answer"))
  expect_true(all(cmp$repairs == 0L))
  # a draft with an error: a repair, logged once however often it is read
  ai_drafts_from_answer(d, aitpl_answer(
    "tflspec_ai: {task: table, version: 1, outputs: [T-14-1-1]}",
    "outputs:",
    "  - id: T-14-1-1",
    "    kind: table",
    "    template: {name: demo}",
    "assumptions: []"), "table")
  for (i in 1:2) suppressMessages(tfl_ai_collect_answers(d))
  cmp <- tfl_ai_compare(d)
  expect_true(file.exists(file.path(d, "ai", "compare.csv")))
  at <- cmp$output_id == "T-14-1-1"
  expect_identical(cmp$check[at], "error")
  expect_identical(cmp$repairs[at], 1L)
  expect_true(all(cmp$repairs[!at] == 0L))
})

test_that("a listing drafted from the series' listing template is checked as a template, a code SPEC as before", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  ad <- aitpl_study(root)
  d <- file.path(root, "study")
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, aitpl_book(), adam = ad, quiet = TRUE, size = 3L)
  tpl <- tfl_ai_parse(aitpl_answer(
    "tflspec_ai: {task: table, version: 1, outputs: [L-1]}",
    "outputs:",
    "  - id: L-1",
    "    kind: listing",
    "    label: Listing of adverse events",
    "    template:",
    "      name: tflspec_v1/l_records",
    "      from: ADAE",
    "      columns:",
    "        - {vars: [USUBJID], label: Subject}",
    "        - {vars: [AEDECOD], label: Term}",
    "    page: {titles: {\"1\": {center: Listing 16.2.1}}}",
    "assumptions: []"), "table")
  ctx <- tfl_ai_context("table", outputs = "L-1", study_dir = d)
  p <- tfl_ai_check(tpl, ctx)
  expect_false(any(p$severity == "error"), info = paste(p$problem, collapse = "; "))
  expect_false(any(grepl("no analysis set", p$problem, fixed = TRUE)))
  # a code SPEC listing without an analysis set: still the error
  code <- tfl_ai_parse(aitpl_answer(
    "tflspec_ai: {task: table, version: 1, outputs: [L-1]}",
    "outputs:",
    "  - id: L-1",
    "    kind: listing",
    "    template: {name: tflspec_v1/page_standard}",
    "    label: Listing of adverse events",
    "    data: [{id: adae_sub, from: ADAE}]",
    "    content:",
    "      - plan_listing: {cols: [{listing_col: {vars: [USUBJID]}}]}",
    "    page: {titles: {\"1\": {center: Listing 16.2.1}}}",
    "assumptions: []"), "table")
  pc <- tfl_ai_check(code, ctx)
  expect_true(any(grepl("the listing names no analysis set", pc$problem, fixed = TRUE)))
})

test_that("a listing drafted from the series' listing template is built (RTF)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
  root <- withr::local_tempdir()
  ad <- aitpl_study(root)
  d <- file.path(root, "study")
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, aitpl_book(), adam = ad, quiet = TRUE, size = 3L)
  # (the study's TOC has no listing: the row T-14-2-1 is answered as one)
  ai_drafts_from_answer(d, aitpl_answer(
    "tflspec_ai: {task: table, version: 1, outputs: [T-14-2-1]}",
    "outputs:",
    "  - id: T-14-2-1",
    "    kind: listing",
    "    label: Listing of adverse events",
"    template:",
    "      name: tflspec_v1/l_records",
    "      from: ADAE",
    "      columns:",
    "        - {vars: [USUBJID], label: Subject}",
    "        - {vars: [AEDECOD], label: Preferred term}",
    "    page: {titles: {\"1\": {center: Listing 16.2.1}}}",
    "assumptions: []"), "table")
  res <- suppressMessages(tfl_ai_run(d))
  rp <- res$reports
  # (built: tfl_check_spec()'s warnings reach the status since 6-4-3-3, and do not stop the build)
  expect_true(rp$status[rp$output_id == "T-14-2-1"] %in% c("ok", "warning"))
  expect_true(file.exists(file.path(d, rp$rtf[rp$output_id == "T-14-2-1"])))
})

# shift's `levels` and `worst` against the data's values (#636)
aitpl_shift_answer <- function(template = "shift", args = "levels: [Low, Normal, High]", codelists = FALSE,
                                cl_vars = c("ANRIND", "BNRIND"), cl_missing = FALSE) {
  cl <- c("    codelists:",
          paste0("      ", cl_vars,
                 ": [{value: LOW, label: Low}, {value: NORMAL, label: Normal}, {value: HIGH, label: High}",
                 if (cl_missing) ", {value: Missing, label: Missing}", "]"))
  tfl_ai_parse(aitpl_answer(
    "tflspec_ai: {task: table, version: 1, outputs: [T-14-3-4]}",
    "outputs:",
    "  - id: T-14-3-4",
    "    kind: table",
    "    label: Shift table",
    if (codelists) cl,
    "    template:",
    sprintf("      name: %s", template), "      population: SAF",
    paste0("      ", args),
    "assumptions: []"), "table")
}
aitpl_shift_check <- function(..., datasets = TRUE, study_dir = NULL) {
  ds <- if (datasets) tfl_ai_adam_summary(list(ADLB = tflspec::adlb, ADSL = tflspec::adsl))
  p <- tfl_ai_check(aitpl_shift_answer(...),
                    tfl_ai_context("table", outputs = "T-14-3-4", datasets = ds, study_dir = study_dir))
  p[grepl("template args (levels|worst)", p$where), , drop = FALSE]
}

# a draft's levels covered by its own code lists only: no layer gives a
# report a list, the study's (defaults.yml codelists:) are study$codelists
# (#647, canon 2026-11-17)
aitpl_layer_study <- function(defaults = NULL, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  write_study_yml(d, "study_id: CL-1")
  copy_init_series(d)
  if (length(defaults)) {
    writeLines(c("codelists:", paste0("  ", defaults)), file.path(d, "spec", "defaults.yml"))
  }
  d
}
aitpl_layer_lists <- paste0(c("ANRIND", "BNRIND"),
  ": [{value: LOW, label: Low}, {value: NORMAL, label: Normal}, {value: HIGH, label: High}]")

test_that("6-3-3-3: the likely templates by kind and title, the series' first on a tie, no ai: false sample", {
  skip_on_cran()
  dm <- .ai_templates_likely("Demographic and Baseline Characteristics", "table")
  expect_identical(dm[[1L]], "tflspec_v1/t_dm_baseline")
  expect_false(any(grepl("/sample_", dm, fixed = TRUE)))
  expect_identical(.ai_templates_likely("Listing of Deaths", "table")[[1L]], "tflspec_v1/l_records")
})

test_that("the template prompts: required arguments always, the others only when they differ from the default (canon 12-11)", {
  for (f in c("templates-table", "templates-figure")) {
    txt <- .ai_prompt_file(f)
    expect_match(txt, "Always give the required arguments", fixed = TRUE, info = f)
    expect_match(txt, "only when it differs from the default", fixed = TRUE, info = f)
    expect_false(grepl("asks to differ from the default", txt, fixed = TRUE), info = f)
  }
  # the figure example gives the efficacy set of its required `population`
  expect_match(.ai_prompt_file("templates-figure"), "name: tflspec_v1/f_km\n  from: ADTTE\n  subject_from: ADSL\n  population: FAS", fixed = TRUE)
})
