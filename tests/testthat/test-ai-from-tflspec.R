# Checks of the AI kit that were in tflspec's own tests (moved with the kit, tflspec PR-2)

# a study folder of the data.yml the tflspec tests used (ADSL, ADVS, two sets)
afts_dir <- function(outs, toc = NULL) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c("datasets:", "  - dataset: ADSL", "    path: data/adsl.rds",
               "  - dataset: ADVS", "    path: data/advs.rds",
               "populations:", "  - id: SAF", "    dataset: ADSL", "    where: !r SAFFL == \"Y\"",
               "  - id: SCRF", "    dataset: ADSL", "    where: !r SCRNFL == \"Y\""),
             file.path(d, "spec", "data.yml"))
  if (!is.null(toc)) writeLines(toc, file.path(d, "spec", "toc.yml"))
  for (o in outs) tflspec::tfl_write_output(o, file.path(d, "spec", "outputs", paste0(o$id, ".yml")))
  d
}

# a data frame with its factors as text, for write_xpt()
afts_chr <- function(x) {
  for (v in names(x)) if (is.factor(x[[v]])) x[[v]] <- as.character(x[[v]])
  x
}

afts_book <- function() system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner")

# ---- the drafts, the TOC, the figures ----------------------------------------

test_that("the AI's TOC lines and draft rows read the report's set where its data keeps it (S3)", {
  l <- spec_output("listing", "L-1", label = "Records", content = list(tflspec::tfl_item("plan_listing", list(
    cols = list(tflspec::tfl_call("listing_col", list(vars = "USUBJID")))))))
  l$data <- list(source = "dataset", data = "advs_sub")
  l$ard$analysis_data <- list(list(id = "advs_sub", from = "ADVS", population = "SAF"))
  d <- afts_dir(list(l))
  expect_identical(.ai_draft_rows(d)$population, "SAF")
  expect_identical(.ai_toc_add(d, "L-1"), "L-1")
  toc <- yaml::read_yaml(file.path(d, "spec", "toc.yml"))$outputs
  expect_identical(toc[[1L]]$population, "SAF")
})

test_that("the agent's instructions say the study's header prints the titles (the page: titles rule)", {
  tokens <- c("OUTPUT_LABEL", "OUTPUT_TITLE", "OUTPUT_POPULATION")
  expect_match(.ai_titles_text(tokens), "no `page: titles`", fixed = TRUE)
  expect_match(.ai_titles_text(character()), "`page: titles`, from the shell", fixed = TRUE)
  expect_match(.ai_titles_text(character()), "the TOC's title only when none", fixed = TRUE)
  # a line the general conventions ask of every output is written when a shell leaves it out (#960)
  expect_match(.ai_titles_text(character()), "general conventions ask of every output", fixed = TRUE)
})

test_that("the kit prints a map of name and text as a mapping, and checks the list form", {
  txt <- strsplit(.ai_templates_file_text(), "\n", fixed = TRUE)[[1L]]   # (ai/templates.md)
  expect_true(any(grepl("`param_labels` (mapping, name: text) = ~", txt, fixed = TRUE)))
  expect_true(any(grepl("`subgroup_labels` (mapping, name: text) = ~", txt, fixed = TRUE)))
  expect_true(any(grepl("`worst_by` (mapping, name: text)", txt, fixed = TRUE)))
  expect_false(any(grepl("list {name, text}", txt, fixed = TRUE)))
  expect_true(any(grepl("`flags` (list, several {id, label, where})", txt, fixed = TRUE)))
  expect_true(any(grepl("`cells` (list {label, template})", txt, fixed = TRUE)))
  chk <- function(args) {
    a <- tfl_ai_parse(paste(c("```yaml", "tflspec_ai: {task: table, version: 1, outputs: [T-1]}",
      "outputs:", "  - id: T-1", "    kind: table",
      # (the arguments beside `name:`, the one form)
      paste0("    template: {name: shift, ", substring(args, 2L)), "assumptions: []", "```"),
      collapse = "\n"), "table")
    tfl_ai_check(a, tfl_ai_context("table", outputs = "T-1"))
  }
  p <- chk("{population: SAF, param_labels: [{name: ALT, text: Alanine Aminotransferase (U/L)}]}")
  expect_false(any(grepl("plan_labels|param_labels", p$problem)), info = paste(p$problem, collapse = "; "))
  p <- chk("{population: SAF, param_labels: [{name: ALT}]}")
  expect_true(any(grepl("param_labels", p$problem, fixed = TRUE) & p$severity == "error"))
  expect_false(any(grepl("plan_labels", p$problem, fixed = TRUE)))
  expect_true(any(grepl("mapping", p$problem, fixed = TRUE)))
})

test_that("the AI's list names a template once, with no aliases line (tflspec#1164)", {
  l <- .ai_templates_list("table")
  expect_identical(sum(grepl("^- `ae_pt_freq`", l)), 1L)
  expect_false(any(grepl("aliases", l, fixed = TRUE)))
  p <- .ai_check_template(list(name = "stf_t15_ae_common",
                               args = list(population = "SAF")), "T-1")
  expect_true(any(p$severity == "error"))
})

test_that("ai/templates.md: a parameter that refers to the study standard says so", {
  txt <- paste(.ai_templates_list("table"), collapse = "\n")
  expect_match(txt, "`sd_missing` (text) = study: settings.sd_missing, else -", fixed = TRUE)
  expect_match(txt, "study: plan_cells.categorical, plan_cells.default, no fallback", fixed = TRUE)
  expect_match(paste(.ai_templates_file_text(), collapse = "\n"),
               "study: <key>, else <fallback>", fixed = TRUE)
})

# ---- the study files and the runs ---------------------------------------------

test_that("the AI kit's files carry the current spec_version: an answer's study.yml, the blank study, a new study", {
  d <- withr::local_tempdir()
  v <- tflspec::.spec_version
  # an answer's study.yml without the line gets it
  ans <- c("### study.yml", "", "```yaml", "study_id: U-1", "```", "")
  suppressMessages(tfl_ai_unpack(ans, d))
  expect_identical(readLines(file.path(d, "study.yml"))[1L], paste0("spec_version: ", v))
  expect_identical(tflspec::tfl_read_study_spec(d)$study$study_id, "U-1")
  # one with it keeps its own
  ans[4L] <- paste0("spec_version: ", v, "\nstudy_id: U-2")
  suppressMessages(tfl_ai_unpack(ans, d, overwrite = TRUE))
  expect_identical(sum(grepl("^spec_version:", readLines(file.path(d, "study.yml")))), 1L)
  # the AI kit's blank study says it
  expect_true(paste0("spec_version: ", v) %in% trimws(sub("#.*", "", .ai_blank_spec_md())))
  # a new study's
  skip_if_not_installed("haven")
  s <- file.path(d, "new")
  dir.create(file.path(s, "adam"), recursive = TRUE)
  haven::write_xpt(afts_chr(tflspec::adsl), file.path(s, "adam", "adsl.xpt"))
  suppressMessages(tfl_ai_study_init(s, adam = "adam", study_id = "N-1"))
  expect_identical(tflspec::tfl_read_study_spec(s)$study$spec_version, v)
})

test_that("tfl_ai_prepare(): the code at the top of each shell goes to the TOC entry (shell_code)", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("haven")
  f <- tempfile(fileext = ".xlsx")
  d <- tempfile()
  on.exit(unlink(c(f, d), recursive = TRUE), add = TRUE)
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "TOC")
  openxlsx::writeData(wb, "TOC", data.frame(`Output No.` = paste("Table", c("14.1.1", "14.1.2")),
                                            Title = c("Demographics", "Disposition"),
                                            check.names = FALSE), startRow = 2)
  body <- list(t(c("", "Placebo", "Drug X")), t(c("n", "xx", "xx")), t(c("Mean (SD)", "xx.x", "xx.x")))
  codes <- c("141_t_dem_01", NA)
  for (k in 1:2) {
    s <- sprintf("t.14.1.%d", k)
    openxlsx::addWorksheet(wb, s)
    lines <- c(if (!is.na(codes[k])) list(codes[k]),
               list(sprintf("Table 14.1.%d  Title", k), "Safety"), body)
    for (j in seq_along(lines)) openxlsx::writeData(wb, s, lines[[j]], startRow = j, colNames = FALSE)
  }
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(afts_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  copy_series_templates(d, series = "tflspec_v1")
  invisible(tfl_ai_prepare(d, f, adam = "adam", quiet = TRUE, templates = FALSE))
  toc <- yaml::read_yaml(file.path(d, "spec", "toc.yml"))$outputs
  sc <- vapply(toc, function(e) e$shell_code %||% NA_character_, "")
  expect_identical(unname(sc), c("141_t_dem_01", NA))
})

# A fictional ADPC for the template pk_conc: the safety subjects of two arms,
# one analyte, a sample at each time point; Pre-Dose and some late samples BLQ
afts_pk_times <- c("Pre-Dose", "0.5 hr", "1 hr", "2 hr", "4 hr", "8 hr", "24 hr")
afts_pk_adpc <- function(adsl) {
  sl <- adsl[adsl$SAFFL == "Y", ]
  sl <- sl[sl$TRT01A %in% unique(sl$TRT01A)[1:2], ][1:12, ]
  tn <- c(0, 0.5, 1, 2, 4, 8, 24)
  set.seed(565)
  d <- do.call(rbind, lapply(seq_len(nrow(sl)), function(i) {
    v <- round(100 * (exp(-0.2 * tn) - exp(-1.5 * tn)) * exp(stats::rnorm(7, 0, 0.2)), 3)
    blq <- tn == 0 | (tn == 24 & i %% 3 == 0)
    v[blq] <- ifelse(tn[blq] == 0, 0, NA)
    data.frame(STUDYID = sl$STUDYID[i], USUBJID = sl$USUBJID[i], AGE = sl$AGE[i], SEX = sl$SEX[i],
               TRT01A = sl$TRT01A[i], PARAMCD = "DRUGX", PARAM = "Drug X (ng/mL)",
               ATPT = afts_pk_times, ATPTN = tn, AVAL = v, BLQFL = ifelse(blq, "Y", ""),
               stringsAsFactors = FALSE)
  }))
  d[order(d$USUBJID, d$ATPT), ]
}

test_that("an AI draft with pk_conc builds in tfl_ai_run(): the parts' objects, its widths", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  skip_if_not(exists("plan_append", envir = asNamespace("rtfreporter")),
              "rtfreporter without the parts verb")
  root <- withr::local_tempdir()
  ad <- file.path(root, "adam")
  dir.create(ad)
  for (x in c("adsl", "adae", "adrs", "adlb", "adtte")) {
    haven::write_xpt(afts_chr(getExportedValue("tflspec", x)), file.path(ad, paste0(x, ".xpt")))
  }
  haven::write_xpt(afts_chr(afts_pk_adpc(tflspec::adsl)), file.path(ad, "adpc.xpt"))
  d <- file.path(root, "study")
  copy_series_templates(d, series = "tflspec_v1")
  tfl_ai_prepare(unit = "toc", d, afts_book(), adam = ad, quiet = TRUE, size = 3L)
  # (the labs request answered with the template, as an agent would)
  ai_drafts_from_answer(d, paste(c("```yaml",
    "tflspec_ai: {task: table, version: 1, outputs: [T-14-3-5]}",
    "outputs:",
    "  - id: T-14-3-5",
    "    kind: table",
    "    label: Drug X Plasma Concentrations by Subject",
    "    template: {name: pk_conc, population: SAF, blq: BLQFL == \"Y\", split_at: 4 hr}",
    "    page: {titles: {\"1\": {center: Table 14.3.5}}}",
    "assumptions: []", "```"), collapse = "\n"), "table")
  res <- suppressMessages(tfl_ai_run(d, requests = "labs-1"))
  rp <- res$reports[res$reports$output_id == "T-14-3-5", ]
  # (built: tfl_check_spec()'s warnings reach the status since 6-4-3-3, and do not stop the build)
  expect_true(rp$status %in% c("ok", "warning"), info = rp$first)
  expect_true(file.exists(file.path(d, rp$rtf)))
  rtf <- paste(readLines(file.path(d, rp$rtf), warn = FALSE), collapse = "\n")
  expect_match(rtf, "Summary Statistics", fixed = TRUE)
  # its widths are the style's: standard_table_style's plan_columns (40 / 18,
  # canon 12-06) is in the resolved report, so the AI writes none of its
  # own into its file (the style's fixed widths win over "auto")
  f <- file.path(d, "ai", "spec", "outputs", "T-14-3-5.yml")
  y <- yaml::read_yaml(f)
  expect_length(Filter(function(it) "plan_columns" %in% names(it), y$content), 0L)
  ro <- tflspec::tfl_resolve_output(tflspec::tfl_read_output(f), tflspec::tfl_read_study_spec(d))
  pc <- Filter(function(it) identical(it$fn, "plan_columns"), ro$content)
  expect_length(pc, 1L)
  expect_equal(pc[[1L]]$args$widths, list(row_label = 40, .values = 18))
})
