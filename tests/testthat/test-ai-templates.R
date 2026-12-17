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
  expect_match(t1, "- T-14-3-1: [^
]*`ae_pt_freq`")
  expect_false(grepl("`km`", t1, fixed = TRUE))
  f1 <- paste(readLines(file.path(d1, "ai", "requests", "figure-1.md"), encoding = "UTF-8"), collapse = "
")
  expect_match(f1, "- F-14-2-2: [^
]*`tflspec_v1/f_km")
  expect_false(grepl("`demog`", f1, fixed = TRUE))
  # all of them, with their arguments, in the file every request names
  tp <- paste(readLines(file.path(d1, "ai", "templates.md"), encoding = "UTF-8"), collapse = "
")
  expect_match(tp, "- `hierarchical`: Counts by a hierarchy, such as adverse events by SOC and PT (table, layout hierarchical)", fixed = TRUE)
  expect_match(tp, "  - `population` [target]*", fixed = TRUE)
  expect_match(tp, "  - `where` [target] (text)", fixed = TRUE)
  expect_match(tp, "- `km`:", fixed = TRUE)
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
"    template: {name: demog, population: SAF, by: TRT01A, continuous: AGE, categorical: [AGEGR1, SEX, RACE]}",
    "    page: {titles: {\"1\": {center: Table 14.1.1}}}",
    "assumptions: []"), "table")
  ai_drafts_from_answer(d, aitpl_answer(
    "tflspec_ai: {task: table, version: 1, outputs: [T-14-3-1]}",
    "outputs:",
    "  - id: T-14-3-1",
    "    kind: table",
    "    label: Treatment-Emergent Adverse Events by System Organ Class and Preferred Term",
"    template: {name: hierarchical, population: SAF, hierarchy: [AEBODSYS, AEDECOD], where: TRTEMFL == \"Y\", any_row: true, any_row_label: Any TEAE}",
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
    "      name: param_change", "      population: SAF",
    "      data: ADLB", "      by: TRT01A", "      params: [ALT, AST]", "      visits: [CYCLE 2 DAY 1]", "      param_order: ~", "      colour: red",
    "    page: {titles: {\"1\": {center: Table 14.3.5}}}",
    "assumptions: []"), "table")
  ai_drafts_from_answer(d, aitpl_answer(
    "tflspec_ai: {task: figure, version: 1, output_id: F-14-2-2}",
    "data: [{step: read, dataset: ADTTE}, {step: param, value: OS}]",
    "template: {name: km, by: TRT01A, time_unit: months, y_type: survival, median_line: true, risk_table: true, ci: none, pvalue: true, censor_marks: true, legend: inside}",
    "plot: {x_label: Months since randomisation, legend: bottom}",
    "layers:",
    "  - {layer: geom_hline, yintercept: 0.5, linetype: dashed}",
    "assumptions: []"), "figure")
  res <- suppressMessages(tfl_ai_run(d))
  rp <- res$reports
  st <- stats::setNames(rp$status, rp$output_id)
  # (built: tfl_check_spec()'s warnings reach the status since 6-4-3-3, and do not stop the build)
  expect_true(all(st[c("T-14-1-1", "T-14-3-1", "F-14-2-2")] %in% c("ok", "warning")))
  for (id in c("T-14-1-1", "T-14-3-1", "F-14-2-2")) {
    expect_true(file.exists(file.path(d, rp$rtf[rp$output_id == id])), info = id)
  }
  expect_true(file.exists(file.path(d, rp$png[rp$output_id == "F-14-2-2"])))
  # the report file keeps the template, as answered
  y <- yaml::read_yaml(file.path(d, "ai", "spec", "outputs", "T-14-3-1.yml"))
  expect_identical(y$template$name, "hierarchical")
  # a template figure keeps its own settings, over the template's
  y <- yaml::read_yaml(file.path(d, "ai", "spec", "outputs", "F-14-2-2.yml"))
  expect_identical(y$plot$x_label, "Months since randomisation")
  ro <- tflspec::tfl_resolve_output(tflspec::tfl_read_output(file.path(d, "ai", "spec", "outputs", "F-14-2-2.yml")),
                           tflspec::tfl_read_study_spec(d))
  expect_identical(ro$plot$x_label, "Months since randomisation")
  # a bad argument: an error that names the template's parameters, a repair
  expect_identical(unname(st["T-14-3-5"]), "error")
  expect_match(rp$first[rp$output_id == "T-14-3-5"],
               "colour is not an argument of template param_change; its parameters are population",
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
                   c("template:demog", "template:hierarchical", "template:param_change",
                     "template:km", "code"))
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
  expect_true(any(grepl("'demo' is not a template; the templates are", p$problem, fixed = TRUE)),
              info = paste(p$problem, collapse = " | "))
  # a figure report in a table answer: its kind said, not its template
  fig <- tfl_ai_parse(aitpl_answer(
    "tflspec_ai: {task: table, version: 1, outputs: [F-1]}",
    "outputs:", "  - {id: F-1, kind: figure, template: {name: km, by: TRT01A}}", "assumptions: []"), "table")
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
  expect_match(tp, "- `hierarchical`: Counts by a hierarchy", fixed = TRUE)
  expect_match(tp, "- `km`:", fixed = TRUE)
  expect_match(tp, "as the schema of `instructions-table.md` says", fixed = TRUE)
  # a request: the files named, its header, the likely templates; no copies
  ae <- paste(readLines(file.path(d1, "ai", "requests", "ae-1.md"), encoding = "UTF-8"), collapse = "\n")
  expect_lt(nchar(ae), 8000)
  expect_match(ae, "Follow `instructions-table.md`", fixed = TRUE)
  expect_match(ae, "- T-14-3-1: [^\n]*`ae_pt_freq`")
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
  # (by the labels: "Demographics", and t_shift's "Shift from baseline" ties
  # with demog's "Demographics", the series' first; no sample, 6-3-3-3)
  expect_identical(.ai_templates_likely("Demographic and Baseline Characteristics", "table"),
                   c("tflspec_v1/t_dm_baseline", "tflspec_v1/t_shift", "demog"))
  # (the series' listing template ties with the registry's: the series' first)
  expect_identical(.ai_templates_likely("Listing of Deaths", "table"),
                   c("tflspec_v1/l_records", "listing"))
  expect_identical(.ai_templates_likely("", "table"), character())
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

test_that("templates.md carries the facts a trial found only by building", {
  txt <- .ai_templates_list(c("table", "listing", "figure"))
  note <- function(tpl) {
    i <- grep(sprintf("^- `%s`:", tpl), txt)
    expect_length(i, 1L)
    nxt <- grep("^- ", txt)
    nxt <- nxt[nxt > i]
    j <- if (length(nxt)) nxt[1L] - 1L else length(txt)
    paste(txt[i:j][grepl("^  - note: ", txt[i:j])], collapse = " ")
  }
  expect_match(note("param_change"), "ONTRTFL == \"Y\" | ABLFL == \"Y\"", fixed = TRUE)
  expect_match(note("shift"), "need not be in the code list", fixed = TRUE)
  expect_match(note("shift"), "`levels` are the data's values", fixed = TRUE)
  expect_match(note("shift"), "give the report's `codelists` for both the post and the baseline", fixed = TRUE)
  expect_no_match(note("shift"), "codes or its labels", fixed = TRUE)
  expect_match(note("shift"), "`Missing` and `Total` are the template's rows: not in `levels`", fixed = TRUE)
  expect_match(note("lab_shift"), "`Missing` and `Total` are the template's rows: not in `levels`", fixed = TRUE)
  expect_match(note("lab_shift"), "`levels` are the data's values", fixed = TRUE)
  expect_no_match(note("lab_shift"), "codes or its labels", fixed = TRUE)
  # (the short list, names only, has none)
  expect_false(any(grepl("note:", .ai_templates_list("table", short = TRUE), fixed = TRUE)))
})

test_that("a listing drafted from the listing template is checked as a template, a code SPEC as before", {
  tpl <- tfl_ai_parse(aitpl_answer(
    "tflspec_ai: {task: table, version: 1, outputs: [L-1]}",
    "outputs:",
    "  - id: L-1",
    "    kind: listing",
    "    label: Listing of adverse events",
    "    template:",
    "      name: listing",
    "      data: ADAE",
    "      columns:",
    "        - {vars: [USUBJID], label: Subject}",
    "        - {vars: [AEDECOD], label: Term}",
    "    page: {titles: {\"1\": {center: Listing 16.2.1}}}",
    "assumptions: []"), "table")
  ctx <- tfl_ai_context("table", outputs = "L-1")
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

test_that("a listing drafted from the listing template is built (RTF)", {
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
    "      name: listing",
    "      data: ADAE",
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

test_that("shift: `levels` that match no value of the data are an error, unless a code list gives the text (#636)", {
  # the data's ANRIND values: HIGH, LOW, NORMAL (tflspec::adlb)
  expect_setequal(unique(tflspec::adlb$ANRIND), c("HIGH", "LOW", "NORMAL"))
  p <- aitpl_shift_check()
  expect_identical(p$severity, "error")
  expect_match(p$problem, "Low, Normal, High match no value of ADLB.ANRIND (HIGH, LOW, NORMAL)", fixed = TRUE)
  expect_match(p$problem, "`levels` are the data's values; for other printed text give `codelists` with value and label",
               fixed = TRUE)
  # a code list for both columns: the labels are the printed text
  expect_identical(nrow(aitpl_shift_check(codelists = TRUE)), 0L)
  # a list for one column only leaves the other unmatched: the same silent failure
  for (v in c("ANRIND", "BNRIND")) {
    p <- aitpl_shift_check(codelists = TRUE, cl_vars = v)
    expect_identical(p$severity, "error", info = v)
    expect_match(p$problem, "both ANRIND and BNRIND", fixed = TRUE)
  }
  # the data's values
  expect_identical(nrow(aitpl_shift_check(args = "levels: [LOW, NORMAL, HIGH]")), 0L)
  # a value the data lacks, besides: said, but a shell may have one
  p <- aitpl_shift_check(args = "levels: [LOW, NORMAL, HIGH, VERY HIGH]")
  expect_identical(p$severity, "warning")
  expect_match(p$problem, "VERY HIGH match no value", fixed = TRUE)
  expect_match(p$problem, "will not print", fixed = TRUE)
  # the data not known: nothing to say
  expect_identical(nrow(aitpl_shift_check(datasets = FALSE)), 0L)
  # lab_shift: its post / baseline are ANRIND / BNRIND
  p <- aitpl_shift_check("lab_shift", c("visit: Week 4", "params: [ALT]", "levels: [Low, Normal, High]"))
  expect_identical(p$severity, "error")
  expect_match(p$problem, "of template lab_shift", fixed = TRUE)
})

test_that("shift: `worst` is matched with the data's values, a code list's label does not count (#636)", {
  p <- aitpl_shift_check(args = "worst: [Low, Normal, High]", codelists = TRUE)
  expect_identical(p$severity, "error")
  expect_match(p$problem, "worst of template shift: Low, Normal, High match no value", fixed = TRUE)
  expect_identical(nrow(aitpl_shift_check(args = "worst: [HIGH, LOW, NORMAL]", codelists = TRUE)), 0L)
  p <- aitpl_shift_check(args = "worst: [HIGH, LOW, Normal]")
  expect_identical(p$severity, "warning")
  # (an unmatched `worst` entry ranks nothing: not "will not print")
  expect_match(p$problem, "Normal match no value", fixed = TRUE)
  expect_match(p$problem, "they rank nothing, so check the order", fixed = TRUE)
  expect_no_match(p$problem, "will not print", fixed = TRUE)
})

test_that("shift: `Missing` and `Total` in `levels` are the template's rows: an error, whatever the code lists or `worst` (#636)", {
  for (cl in c(FALSE, TRUE)) {
    # (`Missing` is the template's row when `missing_label` is given)
    p <- aitpl_shift_check(args = c("levels: [LOW, NORMAL, HIGH, Missing]", "missing_label: Missing"),
                           codelists = cl, cl_missing = cl)
    expect_identical(p$severity, "error", info = cl)
    expect_match(p$problem, "`Missing` is a row the template adds: leave it out of `levels`", fixed = TRUE)
  }
  # (worst unset; Total; a label of the report's own)
  p <- aitpl_shift_check(args = c("levels: [LOW, NORMAL, HIGH, Total]", "worst: ~"))
  expect_match(p$problem, "`Total` is a row the template adds", fixed = TRUE)
  p <- aitpl_shift_check(args = c("levels: [LOW, NORMAL, HIGH, Absent]", "missing_label: Absent"))
  expect_match(p$problem, "`Absent` is a row the template adds", fixed = TRUE)
  # (the others of the entries are still judged)
  p <- aitpl_shift_check(args = c("levels: [Low, Missing]", "missing_label: Missing"))
  expect_length(p$problem, 2L)
  # nothing more to say of the data's values with them left out
  expect_identical(nrow(aitpl_shift_check(args = "levels: [LOW, NORMAL, HIGH]")), 0L)
})

test_that("shift, lab_shift: a draft with `post_header` passes the kit check; the note names it (#642)", {
  ds <- tfl_ai_adam_summary(list(ADLB = tflspec::adlb, ADSL = tflspec::adsl))
  ctx <- tfl_ai_context("table", outputs = "T-14-3-4", datasets = ds)
  ok <- c("levels: [LOW, NORMAL, HIGH]", "post_header: 'Worst post-baseline [a]: {col}'")
  p <- tfl_ai_check(aitpl_shift_answer(args = ok), ctx)
  expect_identical(nrow(p[grepl("template args", p$where), , drop = FALSE]), 0L)
  p <- tfl_ai_check(aitpl_shift_answer("lab_shift", c("visit: Week 4", "params: [ALT]", ok)), ctx)
  expect_identical(nrow(p[grepl("template args", p$where), , drop = FALSE]), 0L)
  # an argument the template lacks is said (the check is looking)
  bad <- tfl_ai_check(aitpl_shift_answer(args = c(ok[1L], "post_heading: x")), ctx)
  expect_true(any(grepl("post_heading", bad$problem, fixed = TRUE)))
  expect_match(.ai_tpl_notes$shift, "`post_header`", fixed = TRUE)
  expect_match(.ai_tpl_notes$lab_shift, "`post_header`", fixed = TRUE)
})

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

test_that("shift: `levels` are covered by the draft's own code lists, not the study's (#647)", {
  skip_on_cran()
  # the study's own lists (defaults.yml codelists:) are no layer's: not the draft's
  d <- aitpl_layer_study(defaults = aitpl_layer_lists)
  p <- aitpl_shift_check(study_dir = d)
  expect_identical(p$severity, "error")
  # the draft's own lists: covered
  expect_identical(nrow(aitpl_shift_check(codelists = TRUE, study_dir = d)), 0L)
  # one column's own list only: the error of the other column
  p <- aitpl_shift_check(codelists = TRUE, cl_vars = "ANRIND", study_dir = d)
  expect_identical(p$severity, "error")
  expect_match(p$problem, "both ANRIND and BNRIND", fixed = TRUE)
})

test_that("shift: a study that cannot be read does not stop the check of the draft's own lists (#647)", {
  skip_on_cran()
  d <- aitpl_layer_study(defaults = aitpl_layer_lists)
  ctx <- tfl_ai_context("table", outputs = "T-14-3-4", study_dir = d,
                        datasets = tfl_ai_adam_summary(list(ADLB = tflspec::adlb, ADSL = tflspec::adsl)))
  # (read when the context was made; not readable when the answer is checked)
  writeLines("codelists: [", file.path(d, "spec", "defaults.yml"))
  expect_error(tflspec::tfl_read_study_spec(d))
  chk <- function(codelists = FALSE) {
    p <- tfl_ai_check(aitpl_shift_answer(codelists = codelists), ctx)
    p[grepl("template args (levels|worst)", p$where), , drop = FALSE]
  }
  expect_identical(chk()$severity, "error")
  expect_identical(nrow(chk(codelists = TRUE)), 0L)
})

test_that("templates.md never cuts a default, and lists km's look as its parameters", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("ggsurvfit")
  txt <- .ai_templates_list(c("table", "listing", "figure"))
  # (every default is there whole: a cut one ends in "...")
  for (n in tflspec::tfl_templates()$name) {
    for (x in tflspec:::.tpl_shown(tflspec::tfl_template_params(n))) {
      v <- .ai_tpl_value(x$default)
      expect_true(any(grepl(v, txt, fixed = TRUE)), info = paste(n, x$name))
    }
  }
  expect_false(any(grepl("= [^:]*[.][.][.]$", txt)))
  # a long default is whole, on the line under its parameter
  i <- grep("^  - `cells`.*whole, on the next line", txt)
  expect_true(length(i) >= 1L)
  expect_match(txt[i[1L] + 1L], "^    ")
  expect_true(any(grepl("cells", txt, fixed = TRUE)))
  # km: risk_title and the look are parameters, listed as such
  for (nm in "km") {
    at <- grep(sprintf("^- `%s`:", nm), txt)
    expect_length(at, 1L)
    nxt <- grep("^- ", txt)
    blk <- txt[at:(c(nxt[nxt > at], length(txt) + 1L)[1L] - 1L)]
    blk <- paste(blk, collapse = "
")
    expect_match(blk, "(^|
)  - `risk_title`", info = nm)
    expect_match(blk, "(^|
)  - `censor_shape`", info = nm)
  }
  # a report written as the block says passes the draft check
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  tplfig_study(d, c("adsl", "adtte"), "AIT-1")
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output("F-9-ait", "figure", label = "KM",
                  data = list(steps = list(list(step = "read", dataset = "ADTTE"),
                                           list(step = "param", value = "PFS"))),
                  template = c(list(name = "km"), km_survival_args(by = "TRT01A"))), "SAF")
  o$plot <- list(risk_title = "Number at risk")
  tflspec::tfl_write_output(o, file.path(d, "spec", "outputs", "F-9-ait.yml"))
  p <- suppressMessages(suppressWarnings(tflspec::tfl_check_spec(d)))
  expect_identical(nrow(p[p$level == "error", , drop = FALSE]), 0L)
  # and a look key under plot: is the error the block says
  o$plot <- list(risk_title = "Number at risk", censor_shape = 2)
  tflspec::tfl_write_output(o, file.path(d, "spec", "outputs", "F-9-ait.yml"))
  p <- suppressMessages(suppressWarnings(tflspec::tfl_check_spec(d)))
  expect_identical(p$item[p$level == "error"], "plot$censor_shape")
  expect_identical(tflspec::tfl_check_fig_design(tflspec:::.fig_design_of_output(o))$field, "censor_shape")
})

test_that("6-3-3-3: the likely templates by kind and title, the series' first on a tie, no ai: false sample", {
  skip_on_cran()
  dm <- .ai_templates_likely("Demographic and Baseline Characteristics", "table")
  expect_identical(dm[[1L]], "tflspec_v1/t_dm_baseline")
  expect_false(any(grepl("/sample_", dm, fixed = TRUE)))
  expect_identical(.ai_templates_likely("Listing of Deaths", "table")[[1L]], "tflspec_v1/l_records")
})

test_that("a template is offered to the agent only when its `ai` flag is TRUE", {
  skip_on_cran()
  withr::defer(suppressWarnings(rm(list = "aiflag_zq", envir = tflspec:::.tpl_registry)))
  reg <- function(ai) tflspec::tfl_template("aiflag_zq", kind = "table", layout = "summary",
    params = list(tflspec::tfl_param("population", "SAF")),
    body = function(a, ctx) tflspec::tfl_template_expand("summary",
      list(by = "TRT01A", population = a$population, continuous = "AGE"),
      codelists = ctx$codelists, population = ctx$population),
    label = "Aiflag zq", call = "aiflag_zq", ai = ai)
  shown <- function() {
    c(any(grepl("`aiflag_zq`", .ai_templates_file_text(), fixed = TRUE)),
      "aiflag_zq" %in% .ai_templates_likely("Aiflag zq", "table"),
      "aiflag_zq" %in% .ai_templates_shown()$name)
  }
  reg(FALSE)
  expect_true("aiflag_zq" %in% tflspec::tfl_templates()$name)
  expect_identical(shown(), c(FALSE, FALSE, FALSE))
  suppressMessages(reg(TRUE))
  expect_identical(shown(), c(TRUE, TRUE, TRUE))
})

test_that("the template prompts: required arguments always, the others only when they differ from the default (canon 12-11)", {
  for (f in c("templates-table", "templates-figure")) {
    txt <- .ai_prompt_file(f)
    expect_match(txt, "Always give the required arguments", fixed = TRUE, info = f)
    expect_match(txt, "only when it differs from the default", fixed = TRUE, info = f)
    expect_false(grepl("asks to differ from the default", txt, fixed = TRUE), info = f)
  }
  # the figure example gives the efficacy set of its required `population`
  expect_match(.ai_prompt_file("templates-figure"), "name: tflspec_v1/f_km_fn\n  from: ADTTE\n  subject_from: ADSL\n  population: FAS", fixed = TRUE)
})
