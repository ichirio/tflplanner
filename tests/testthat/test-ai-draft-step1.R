# AI drafts (#431), step 1 of the tab: the TOC and the ADaM read, a new study
# written and registered, its requests; the fields when the study changes.

# (slow: a study is prepared with tflspec -- run on CI and locally with
# NOT_CRAN=true, not in CRAN's check)
skip_on_cran()
skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)
skip_if_not_installed("haven")
# (the study is prepared here, before the first test: helper-ai-draft-study.R)
invisible(ai_prepared)

test_that("a dry run reads the TOC and the ADaM summary, and writes nothing", {
  local_home()
  dir <- file.path(studies_root(), "DRY-1")
  p <- .ai_prepare(dir, ai_toc, ai_adam, list(size = 3L), dry_run = TRUE)
  expect_s3_class(p, "tfl_ai_prepared")
  expect_true(p$dry_run)
  expect_identical(sort(p$toc$toc_id), c("F-14-2-2", "T-14-1-1", "T-14-2-1", "T-14-3-1", "T-14-3-5"))
  expect_true(all(p$toc$shell_found))
  expect_identical(sort(p$adam$datasets$dataset), c("ADAE", "ADLB", "ADRS", "ADSL", "ADTTE"))
  # (a request a shell sheet: the Safety sheet's two TOC items in one)
  expect_identical(nrow(p$requests), 4L)
  expect_identical(p$counts[["shells"]], 4L)
  expect_identical(p$counts[["toc_items"]], 5L)
  expect_false(dir.exists(dir))
  # the TOC sheet named wrong: the TOC of that sheet, one report
  p2 <- .ai_prepare(dir, ai_toc, ai_adam, list(toc_sheet = "T14.1.1"), dry_run = TRUE)
  expect_identical(nrow(p2$toc), 1L)
  expect_error(.ai_prepare(dir, ai_toc, file.path(tempdir(), "no-such-adam")), "No ADaM folder")
  expect_identical(.ai_adam_files(ai_adam), c("adae.xpt", "adlb.xpt", "adrs.xpt", "adsl.xpt", "adtte.rds"))
  expect_null(.ai_adam_files(file.path(tempdir(), "no-such-adam")))
})

test_that("a new study: written by tfl_ai_prepare(), then registered; its ID checked first", {
  local_home()
  expect_match(.ai_new_study_problem(""), "Give the study an ID")
  expect_match(.ai_new_study_problem("a b"), "letters, digits")
  up <- file.path(tempdir(), "0.xlsx")
  file.copy(ai_toc, up, overwrite = TRUE)
  out <- .ai_new_study("NEW-1", up, "onco_toc_shell.xlsx", ai_adam,
                       list(size = 3L, datasets = c("ADSL", "ADAE")), title = "A new study", series = test_series)
  s <- out$study
  expect_s3_class(s, "rtfstudy")
  expect_identical(s$meta$study_id, "NEW-1")
  expect_identical(s$meta$title, "A new study")
  expect_true("NEW-1" %in% list_studies()$study_id)
  # the workbook kept beside the requests, under its own name
  expect_true(file.exists(file.path(s$path, "docs", "onco_toc_shell.xlsx")))
  expect_identical(.ai_requests(s$path)$request, out$prepared$requests$request)
  # only the datasets ticked are sent
  sent <- paste(readLines(file.path(s$path, "ai", "adam_summary.md"), encoding = "UTF-8"),
                collapse = "\n")
  expect_match(sent, "ADAE", fixed = TRUE)
  expect_no_match(sent, "ADLB", fixed = TRUE)
  expect_true(file.exists(file.path(s$path, "spec", "data.yml")))
  expect_match(.ai_new_study_problem("NEW-1"), "already registered")
  # a failure leaves no folder behind
  expect_error(.ai_new_study("NEW-2", up, "x.xlsx", file.path(tempdir(), "no-such-adam"), series = test_series))
  expect_false(dir.exists(file.path(studies_root(), "NEW-2")))
})

test_that("a new study's requests describe the series chosen, copied before they are written", {
  local_home()
  # a company series: tflspec_v1 under another name, its page without the title line
  src <- file.path(tempfile("series-"), "acme_v1")
  dir.create(dirname(src))
  file.copy(tflspec::tfl_series_dir("tflspec_v1"), dirname(src), recursive = TRUE)
  file.rename(file.path(dirname(src), "tflspec_v1"), src)
  y <- readLines(file.path(src, "series.yml"), encoding = "UTF-8")
  writeLines(sub("^name: tflspec_v1$", "name: acme_v1", y), file.path(src, "series.yml"), useBytes = TRUE)
  withr::local_options(tflspec.series_dir = dirname(src))
  .arg_defs_reset()
  withr::defer(.arg_defs_reset())
  up <- file.path(tempdir(), "0s.xlsx")
  file.copy(ai_toc, up, overwrite = TRUE)
  out <- .ai_new_study("SER-1", up, "onco_toc_shell.xlsx", ai_adam,
                       list(size = 3L, datasets = c("ADSL", "ADAE")), series = "acme_v1")
  d <- out$study$path
  expect_true(file.exists(file.path(d, "spec", "series", "acme_v1", "series.yml")))
  expect_false(dir.exists(file.path(d, "spec", "series", "tflspec_v1")))
  ai <- unlist(lapply(list.files(file.path(d, "ai"), "[.]md$", full.names = TRUE, recursive = TRUE),
                      readLines, encoding = "UTF-8", warn = FALSE))
  expect_true(any(grepl("acme_v1/style_table", ai, fixed = TRUE)))
})

test_that("the requests written into a study open: its study.yml and spec kept", {
  local_home()
  path <- ai_study()
  before <- tools::md5sum(file.path(path, c("study.yml", "spec/data.yml")))
  unlink(file.path(path, "ai", "requests"), recursive = TRUE)
  p <- .ai_write_requests(path, ai_toc, "onco_toc_shell.xlsx", ai_adam, list(size = 2L))
  expect_false(p$dry_run)
  expect_identical(unname(tools::md5sum(file.path(path, c("study.yml", "spec/data.yml")))),
                   unname(before))
  r <- .ai_requests(path)
  expect_identical(nrow(r), nrow(p$requests))
  expect_false(file.exists(file.path(path, "ai", "requests", "00-instructions.md")))
  expect_true(all(spec_status("XYZ-1")$status == "same"))
  # the templates listed (the default), or not (templates = FALSE)
  # (in the request's head, under the note for the agent)
  first <- function() readLines(file.path(path, "ai", "requests", paste0(r$request[1], ".md")), 10L)
  expect_true("<!-- templates: TRUE -->" %in% first())
  .ai_write_requests(path, ai_toc, "onco_toc_shell.xlsx", ai_adam,
                     list(size = 2L, templates = FALSE))
  expect_false("<!-- templates: TRUE -->" %in% first())
  # the study's ADaM folder, from its data catalog
  s <- open_study("XYZ-1")
  expect_identical(.ai_adam_default(s), normalizePath(file.path(path, "adam"), "/"))
})

test_that("step 1 in the app: read, then a new study written, registered and open; step 2 lists its requests", {
  local_home()
  ai_study()
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  shiny::testServer(server_for("XYZ-1"), {
    rv <- session$userData$rv
    ai <- session$userData$ai
    session$setInputs(`ai-study_mode` = "new", `ai-new_id` = "NEW-9", `ai-new_title` = "Nine",
                      `ai-new_series` = test_series,
                      `ai-toc_path` = ai_toc, `ai-adam_dir` = ai_adam,
                      `ai-language` = "English", `ai-max_levels` = 15)
    expect_null(ai$prepared())
    session$setInputs(`ai-read` = 1)
    p <- ai$prepared()
    expect_true(p$dry_run)
    expect_identical(nrow(p$toc), 5L)
    expect_false(dir.exists(file.path(studies_root(), "NEW-9")))
    expect_match(output$`ai-toc_head`$html, "4 shells, 5 TOC items, 0 of them with no shell",
                 fixed = TRUE)
    session$setInputs(`ai-datasets` = c("ADSL", "ADAE"), `ai-write` = 1)
    expect_identical(rv$study$meta$study_id, "NEW-9")
    expect_false(ai$prepared()$dry_run)
    expect_identical(nrow(ai$requests()), 4L)
    # the open study again: Write asks first (its requests are there)
    session$setInputs(`ai-study_mode` = "open", `ai-read` = 2)
    expect_true(ai$prepared()$dry_run)
  })
})

test_that("the workbook by its path: checked, then copied into the study's docs/ like Browse...", {
  local_home()
  expect_null(.ai_toc_problem(ai_toc))
  expect_match(.ai_toc_problem(file.path(tempdir(), "none.xlsx")), "No file")
  expect_match(.ai_toc_problem(""), "Choose the TOC")
  txt <- tempfile(fileext = ".txt")
  writeLines("x", txt)
  expect_match(.ai_toc_problem(txt), ".xlsx or .xlsm")
  # a workbook in a folder of its own, outside the studies
  d <- file.path(tempdir(), "toc-elsewhere")
  dir.create(d, showWarnings = FALSE)
  file.copy(ai_toc, file.path(d, "TOC_SHELL.xlsx"), overwrite = TRUE)
  out <- .ai_new_study("PATH-1", file.path(d, "TOC_SHELL.xlsx"), "TOC_SHELL.xlsx", ai_adam,
                       list(size = 3L), series = test_series)
  kept <- file.path(out$study$path, "docs", "TOC_SHELL.xlsx")
  expect_true(file.exists(kept))
  expect_identical(unname(tools::md5sum(kept)), unname(tools::md5sum(ai_toc)))
  expect_error(.ai_new_study("PATH-2", file.path(d, "gone.xlsx"), "gone.xlsx", ai_adam, series = test_series),
               "No file")
  expect_false(dir.exists(file.path(studies_root(), "PATH-2")))
})

test_that("step 1 in the app: the path given after an upload is the one read", {
  local_home()
  ai_study()
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  shiny::testServer(server_for("XYZ-1"), {
    session$setInputs(`ai-toc_path` = file.path(tempdir(), "missing.xlsx"))
    expect_match(output$`ai-toc_check`$html, "No file", fixed = TRUE)
    session$setInputs(`ai-toc_path` = ai_toc)
    expect_match(output$`ai-toc_check`$html, "onco_toc_shell.xlsx", fixed = TRUE)
  })
})

test_that("Browse... fills the path from the computer's dialog; cancelled, nothing changes", {
  local_home()
  ai_study()
  old <- options(tflplanner.ai_drafts = TRUE,
                 tflplanner.choose_dir = function(default) ai_adam,
                 tflplanner.choose_file = function(default) character())
  on.exit(options(old), add = TRUE)
  expect_identical(.ai_choose_dir(), ai_adam)
  expect_true(is.na(.ai_choose_file()))
  shiny::testServer(server_for("XYZ-1"), {
    session$setInputs(`ai-adam_dir` = "", `ai-toc_path` = "")
    session$setInputs(`ai-adam_browse` = 1)
    # (the field is set on the page; what it sends back is the typed value)
    session$setInputs(`ai-toc_browse` = 1)
    expect_identical(input$`ai-toc_path`, "")
  })
  # no dialog on a server
  options(tflplanner.file_dialog = FALSE)
  expect_false(.ai_dialog_ok())
  expect_false(grepl("ai-adam_browse", as.character(app_ui("en")), fixed = TRUE))
  options(tflplanner.file_dialog = NULL)
})

# the updates the server sends to the fields (shiny's update*Input() mocked):
# the last of each field, by its id in the tab
ai_catch_updates <- function(env = parent.frame()) {
  sent <- new.env()
  keep <- function(id, ...) assign(id, list(...), envir = sent)
  testthat::local_mocked_bindings(
    updateTextInput = function(session, inputId, label = NULL, value = NULL, placeholder = NULL) {
      keep(inputId, value = value)
    },
    updateTextAreaInput = function(session, inputId, label = NULL, value = NULL, ...) keep(inputId, value = value),
    updateSelectInput = function(session, inputId, label = NULL, choices = NULL,
                                 selected = NULL) {
      keep(inputId, choices = choices, selected = selected)
    },
    updateSelectizeInput = function(session, inputId, label = NULL, choices = NULL,
                                    selected = NULL, options = list(), server = FALSE) {
      keep(inputId, choices = choices, selected = selected)
    },
    .package = "shiny", .env = env)
  testthat::local_mocked_bindings(.text_unless_typed = function(session, id, value) keep(id, value = value), .env = env)
  sent
}

test_that("Browse... opens in the study's folder: the path given, the study's, studies_root", {
  local_home()
  root <- studies_root()
  open <- file.path(root, "OPEN-1")
  dir.create(file.path(open, "data", "adam"), recursive = TRUE)
  dir.create(file.path(root, "NEW-1", "docs"), recursive = TRUE)
  norm <- function(d) normalizePath(d, "/")
  # the open study: its data/adam; its folder for the workbooks (no docs/)
  expect_identical(.ai_browse_start("adam", "", study_dir = open, root = root),
                   norm(file.path(open, "data", "adam")))
  expect_identical(.ai_browse_start("toc", "", study_dir = open, root = root), norm(open))
  # a new study: studies_root/<ID>/docs when there; its folder; else studies_root
  expect_identical(.ai_browse_start("toc", "", root = root, new_id = "NEW-1"),
                   norm(file.path(root, "NEW-1", "docs")))
  expect_identical(.ai_browse_start("shells", "", root = root, new_id = "NEW-1"),
                   norm(file.path(root, "NEW-1", "docs")))
  expect_identical(.ai_browse_start("adam", "", root = root, new_id = "NEW-1"),
                   norm(file.path(root, "NEW-1")))
  expect_identical(.ai_browse_start("adam", "", root = root, new_id = "NONE-9"), norm(root))
  expect_identical(.ai_browse_start("adam", "", root = root, new_id = "../NEW-1"), norm(root))
  expect_identical(.ai_browse_start("adam", ""), norm(root))
  # the path given first: a file's folder, a folder; a path not there passed over
  wb <- file.path(tempdir(), "browse-start.xlsx")
  file.copy(ai_toc, wb, overwrite = TRUE)
  expect_identical(.ai_browse_start("toc", wb, study_dir = open, root = root), norm(tempdir()))
  expect_identical(.ai_browse_start("shells", paste0("C:/none/x.xlsx\n\"", wb, "\""), root = root),
                   norm(tempdir()))
  expect_identical(.ai_browse_start("adam", ai_adam, study_dir = open, root = root), ai_adam)
  expect_identical(.ai_browse_start("adam", file.path(tempdir(), "no-such"), study_dir = open,
                                    root = root), norm(file.path(open, "data", "adam")))
  # no studies_root: the home; no home either, none
  expect_identical(.ai_browse_start("adam", "", root = file.path(tempdir(), "no-root")),
                   norm(tflplanner_home()))
  expect_identical(.ai_browse_start("adam", "", root = file.path(tempdir(), "no-root"),
                                    home = file.path(tempdir(), "no-home")), "")
  # what the Windows dialog is given: a folder's mask, a file itself
  expect_identical(.ai_file_default(root, windows = TRUE),
                   paste0(normalizePath(root, "\\"), "\\*.*"))
  expect_identical(.ai_file_default(wb, windows = TRUE), normalizePath(wb, "\\"))
  expect_identical(.ai_file_default(root, windows = FALSE), file.path(root, "*.xlsx"))
  expect_identical(.ai_file_default(""), "")
})

test_that("Browse... in the app: the dialog is given the study's folder", {
  local_home()
  path <- ai_study()
  dir.create(file.path(studies_root(), "NEW-2", "docs"), recursive = TRUE)
  got <- new.env()
  old <- options(tflplanner.ai_drafts = TRUE,
                 tflplanner.choose_dir = function(default) {
                   got$dir <- default
                   NA_character_
                 },
                 tflplanner.choose_file = function(default) {
                   got$file <- default
                   NA_character_
                 },
                 tflplanner.choose_files = function(default) {
                   got$files <- default
                   character()
                 })
  on.exit(options(old), add = TRUE)
  shiny::testServer(server_for("XYZ-1"), {
    session$setInputs(`ai-study_mode` = "open", `ai-adam_dir` = "", `ai-toc_path` = "",
                      `ai-shell_paths` = "")
    session$setInputs(`ai-adam_browse` = 1)
    # (XYZ-1 has no data/adam: the study's folder)
    expect_identical(got$dir, normalizePath(path, "/"))
    session$setInputs(`ai-study_mode` = "new", `ai-new_id` = "NEW-2")
    session$setInputs(`ai-toc_browse` = 1, `ai-shells_browse` = 1)
    expect_identical(got$file, normalizePath(file.path(studies_root(), "NEW-2", "docs"), "/"))
    expect_identical(got$files, got$file)
    session$setInputs(`ai-adam_dir` = ai_adam, `ai-adam_browse` = 2)
    expect_identical(got$dir, ai_adam)
  })
})

test_that("Browse... for a file opens where step 1's other files are (the AI sample's inputs/)", {
  local_home()
  root <- studies_root()
  dir.create(file.path(root, "NEW-1", "docs"), recursive = TRUE)
  norm <- function(d) normalizePath(d, "/")
  inputs <- file.path(tempdir(), "browse-sample", "inputs")
  dir.create(inputs, recursive = TRUE, showWarnings = FALSE)
  toc <- file.path(inputs, "toc.xlsx")
  file.copy(ai_toc, toc, overwrite = TRUE)
  other <- file.path(tempdir(), "browse-other")
  dir.create(other, showWarnings = FALSE)
  sap <- file.path(other, "SAP.pdf")
  writeLines("x", sap)
  # the references: no path of their own -- the TOC's folder, not R's own
  expect_identical(.ai_browse_start("refs", "", root = root, new_id = "NEW-1", also = toc), norm(inputs))
  # the file given last first (a reference chosen just before)
  expect_identical(.ai_browse_start("refs", "", root = root, also = list(toc, "", sap)), norm(other))
  # a path of its own before the others
  expect_identical(.ai_browse_start("shells", toc, root = root, also = sap), norm(inputs))
  # none of them there: the study's docs/
  expect_identical(.ai_browse_start("refs", "", root = root, new_id = "NEW-1",
                                    also = c("C:/none/a.pdf", NA)),
                   norm(file.path(root, "NEW-1", "docs")))
})

test_that("Browse... for the references in the app: the dialog is given the TOC's folder", {
  local_home()
  ai_study()
  inputs <- file.path(tempdir(), "browse-sample2", "inputs")
  dir.create(inputs, recursive = TRUE, showWarnings = FALSE)
  toc <- file.path(inputs, "toc.xlsx")
  file.copy(ai_toc, toc, overwrite = TRUE)
  got <- new.env()
  old <- options(tflplanner.ai_drafts = TRUE,
                 tflplanner.choose_refs = function(default) {
                   got$refs <- default
                   character()
                 })
  on.exit(options(old), add = TRUE)
  shiny::testServer(server_for("XYZ-1"), {
    session$setInputs(`ai-study_mode` = "new", `ai-new_id` = "", `ai-toc_path` = toc,
                      `ai-shell_paths` = "", `ai-adam_spec` = "", `ai-ref_path` = "")
    session$setInputs(`ai-ref_browse` = 1)
    expect_identical(got$refs, normalizePath(inputs, "/"))
  })
})

test_that("New study > the AI sample: the study made at once, open in the AI tab, step 1 filled", {
  local_home()
  ai_study()
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  sent <- ai_catch_updates()
  shiny::testServer(server_for("XYZ-1"), {
    session$setInputs(ns_from = "ai_sample", ns_id = "aitest-02", ns_root = studies_root(),
                      ns_series = test_series, ns_ok = 1L)
    dir <- normalizePath(file.path(studies_root(), "aitest-02"), "/")
    expect_true("aitest-02" %in% list_studies()$study_id)
    expect_true(file.exists(file.path(dir, "study.yml")))
    expect_identical(sent$toc_path$value, file.path(dir, "docs", "toc.xlsx"))
    expect_identical(sent$adam_dir$value, file.path(dir, "data", "adam"))
    expect_identical(sent$adam_spec$value, file.path(dir, "docs", "adam_spec.xlsx"))
    # (a new study's ID is not set: the study is open)
    expect_null(sent$new_id)
  })
})

test_that("step 0's connection chosen before the requests are written: step 1 keeps its fields", {
  local_home()
  path <- ai_study()
  tfl_ai_api_connection_save("made-up", "anthropic")
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  sent <- ai_catch_updates()
  shiny::testServer(server_for("XYZ-1"), {
    session$setInputs(nav = "ai", `ai-toc_path` = file.path(path, "docs", "toc.xlsx"),
                      `ai-shell_paths` = file.path(path, "docs", "shells.xlsx"),
                      `ai-adam_spec` = file.path(path, "docs", "adam_spec.xlsx"))
    rm(list = ls(sent), envir = sent)
    session$setInputs(`ai-conn_study` = "made-up")
    expect_identical(yaml::read_yaml(file.path(path, "study.yml"))$ai$connection, "made-up")
    for (f in c("toc_path", "shell_paths", "adam_spec")) expect_null(sent[[f]], info = f)
  })
})

test_that("the ADaM folder put in: the chosen study's, following the ID; a folder given kept", {
  local_home()
  path <- ai_study()
  root <- studies_root()
  dir.create(file.path(root, "NEW-3", "data", "adam"), recursive = TRUE)
  dir.create(file.path(root, "NEW-4"), recursive = TRUE)
  new3 <- normalizePath(file.path(root, "NEW-3", "data", "adam"), "/")
  # the pure part
  expect_identical(.ai_adam_auto(NULL, "NEW-3", root), new3)
  expect_identical(.ai_adam_auto(NULL, "NEW-4", root), "")
  expect_identical(.ai_adam_auto(NULL, "", root), "")
  expect_identical(.ai_adam_auto(NULL, "..", root), "")
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  sent <- ai_catch_updates()
  shiny::testServer(server_for("XYZ-1"), {
    adam <- function() sent$adam_dir$value
    # a new study: its data/adam when there, else empty (not the open study's)
    session$setInputs(`ai-study_mode` = "new", `ai-new_id` = "NEW-3")
    expect_identical(adam(), new3)
    session$setInputs(`ai-adam_dir` = new3, `ai-new_id` = "NEW-4")
    expect_identical(adam(), "")
    session$setInputs(`ai-adam_dir` = "", `ai-new_id` = "NEW-3")
    expect_identical(adam(), new3)
    # the open study's (.ai_adam_default())
    session$setInputs(`ai-adam_dir` = new3, `ai-study_mode` = "open")
    expect_identical(adam(), .ai_adam_default(open_study("XYZ-1")))
    expect_true(nzchar(adam()))
    # a folder given: kept when the study or the ID changes
    rm(list = ls(sent), envir = sent)
    session$setInputs(`ai-adam_dir` = file.path(tempdir(), "mine"), `ai-study_mode` = "new",
                      `ai-new_id` = "NEW-4")
    session$setInputs(`ai-new_id` = "NEW-3")
    expect_null(sent$adam_dir)
  })
})

test_that("the sheets to choose from as soon as the workbook is given; the one chosen kept", {
  local_home()
  ai_study()
  sh <- readxl::excel_sheets(ai_toc)
  more <- file.path(tempdir(), "more_shells.xlsx")
  file.copy(ai_toc, more, overwrite = TRUE)
  s <- .ai_sheet_names(ai_toc, more)
  expect_identical(s$sheet, c(sh, sprintf("%s [more_shells.xlsx]", sh)))
  expect_identical(s$toc, rep(c(TRUE, FALSE), each = length(sh)))
  expect_identical(.ai_sheet_labels(s$sheet, s$book)[1L],
                   sprintf("%s [%s]", sh[1L], basename(ai_toc)))
  expect_identical(nrow(.ai_sheet_names(file.path(tempdir(), "none.xlsx"))), 0L)
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  sent <- ai_catch_updates()
  shiny::testServer(server_for("XYZ-1"), {
    session$setInputs(`ai-toc_path` = ai_toc)
    toc <- sent$toc_sheet
    expect_identical(unname(toc$choices), c("", sh))
    expect_identical(names(toc$choices)[1L], "guess")
    expect_identical(toc$selected, "")
    # the sheet chosen kept when the workbook is given again, with more shells
    session$setInputs(`ai-toc_sheet` = sh[1L], `ai-sheets` = sh[2L], `ai-toc_path` = "",
                      `ai-shell_paths` = more)
    session$setInputs(`ai-toc_path` = ai_toc)
    expect_identical(sent$toc_sheet$selected, sh[1L])
    expect_identical(unname(sent$toc_sheet$choices), c("", sh))
    expect_identical(unname(sent$sheets$choices), s$sheet)
    expect_identical(names(sent$sheets$choices), .ai_sheet_labels(s$sheet, s$book))
    expect_identical(sent$sheets$selected, sh[2L])
  })
})

test_that("step 1's labels: the language of the AI's questions and notes; no chat's fields", {
  local_home()
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  ui <- as.character(app_ui("en"))
  expect_match(ui, "Language of the AI's questions and notes (language)", fixed = TRUE)
  expect_match(ui, "1 Write the prompt", fixed = TRUE)
  expect_match(ui, "2 The agent writes the SPEC", fixed = TRUE)
  expect_match(ui, "3 Check the SPEC", fixed = TRUE)
  expect_match(ui, "4 Copy into the study", fixed = TRUE)
  # (the step bar on one line at 1100 px: each step's function is its tooltip)
  expect_match(ui, "<span title=\"tfl_ai_prepare\">1 Write the prompt</span>", fixed = TRUE)
  expect_match(ui, "<span title=\"tfl_ai_adopt\">4 Copy into the study</span>", fixed = TRUE)
  # (one way: no mode to choose, no chat's size, instructions or limits)
  for (id in c("ai-mode", "ai-size", "ai-instructions_each", "ai-workbook", "ai-max_chars",
               "ai-answer_text", "ai-questions", "ai-expected_outputs", "ai-run_all")) {
    expect_false(grepl(sprintf("id=\"%s\"", id), ui, fixed = TRUE), info = id)
  }
  expect_match(ui, "id=\"ai-status_reread\"", fixed = TRUE)
  expect_match(ui, "id=\"ai-list_new\"", fixed = TRUE)
  expect_match(as.character(app_ui("ja")), "AI の質問と注記の言語",
               fixed = TRUE)
})

test_that("the reports a request holds: one, the agent's; no chat's arguments given", {
  local_home()
  ai_study()
  expect_identical(.ai_size_default("agent"), 1)
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  got <- new.env()
  local_mocked_bindings(.ai_prepare = function(dir, toc, adam, args = list(), ...) {
    got$args <- args
    stop("read no further")
  })
  shiny::testServer(server_for("XYZ-1"), {
    session$setInputs(`ai-toc_path` = ai_toc, `ai-adam_dir` = ai_adam)
    session$setInputs(`ai-read` = 1)
    expect_identical(got$args$size, 1L)
    expect_false(any(c("mode", "route", "instructions", "agent_run", "workbook") %in% names(got$args)))
  })
})

test_that("the requests a dry run would write at another size", {
  toc <- data.frame(output_id = c("T-1", "T-2", "T-3", "T-4", "F-1"),
                    title = c("Adverse Events by SOC", "Adverse Events by PT", "Serious Adverse Events",
                              "Demographics", "KM plot"),
                    type = c("table", "table", "table", "table", "figure"), stringsAsFactors = FALSE)
  three <- .ai_dry_requests(toc, 3L)
  one <- .ai_dry_requests(toc, 1L)
  expect_identical(sum(three$n), 5L)
  expect_identical(sum(one$n), 5L)
  expect_gt(nrow(one), nrow(three))
  expect_identical(nrow(one), 5L)
  expect_true("figure-1" %in% three$request)
})

test_that("the requests to write: one report each; the workbook changed, read again", {
  local_home()
  ai_study()
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  got <- new.env()
  local_mocked_bindings(.ai_write_requests = function(path, toc, toc_name, adam, args = list(),
                                                      shells = list()) {
    got$size <- args$size
    stop("write no further")
  })
  shiny::testServer(server_for("XYZ-1"), {
    ai <- session$userData$ai
    session$setInputs(`ai-study_mode` = "open", `ai-toc_path` = ai_toc, `ai-adam_dir` = ai_adam,
                      `ai-add` = FALSE)
    session$setInputs(`ai-read` = 1)
    p1 <- ai$prepared()
    expect_true(p1$dry_run)
    expect_identical(p1$requests$request, c("T14.1.1", "T14.2.1", "Safety", "F14.2.2"))
    # (as tflspec's dry run counts them: its shells and TOC items)
    count <- function(p) sprintf("%d requests to write (%d shells, %d TOC items).", nrow(p$requests),
                                 p$counts[["shells"]], p$counts[["toc_items"]])
    expect_match(output$`ai-prep_status`$html, count(p1), fixed = TRUE)
    # (the study has requests: Write asks first, then writes at one a request)
    session$setInputs(`ai-write_ok` = 1)
    expect_identical(got$size, 1L)
    # another TOC sheet: read again first
    session$setInputs(`ai-toc_sheet` = "Safety")
    expect_match(output$`ai-prep_status`$html, "press \"Read and check\" again", fixed = TRUE)
    got$size <- NULL
    session$setInputs(`ai-write` = 1)
    expect_null(got$size)
    session$setInputs(`ai-toc_sheet` = "")
    expect_match(output$`ai-prep_status`$html, count(p1), fixed = TRUE)
  })
})

test_that("6-6-4-3-2: a summary edited by hand is replaced by step 1's write: the screen names it and where the old one is, until it is closed", {
  local_home()
  path <- ai_study()
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  f <- file.path(path, "ai", "adam_summary.md")
  said <- list()
  testthat::local_mocked_bindings(showNotification = function(ui, action = NULL, duration = 5, ...) {
    said[[length(said) + 1L]] <<- list(text = paste(as.character(ui), collapse = " "), duration = duration)
    "id"
  }, .package = "shiny")
  notice <- function() Filter(function(x) grepl("ai/adam_summary.md", x$text, fixed = TRUE), said)
  shiny::testServer(server_for("XYZ-1"), {
    session$setInputs(`ai-study_mode` = "open", `ai-toc_path` = ai_toc, `ai-adam_dir` = ai_adam, `ai-add` = FALSE)
    session$setInputs(`ai-read` = 1)
    # nobody edited it: no such notice
    session$setInputs(`ai-write_ok` = 1)
    expect_length(notice(), 0L)
    cat("<!-- a value taken out -->\n", file = f, append = TRUE)
    session$setInputs(`ai-read` = 2)
    session$setInputs(`ai-write_ok` = 2)
    expect_length(notice(), 1L)
  })
  x <- notice()[[1L]]
  expect_identical(x$duration, NULL)
  at <- regmatches(x$text, regexpr("ai/[.]backup/[0-9]+-[0-9]+(-[0-9]+)?", x$text))
  expect_length(at, 1L)
  expect_match(paste(readLines(file.path(path, at, "ai", "adam_summary.md"), warn = FALSE), collapse = "\n"), "a value taken out", fixed = TRUE)
  expect_no_match(paste(readLines(f, warn = FALSE), collapse = "\n"), "a value taken out", fixed = TRUE)
})

# -- step 1 and a study change ----------------------------------------------

test_that("step 1: a study change empties it (the read, an upload), a cleared path field is cleared on the server", {
  local_home()
  ai_study()
  new_study("NEW-AI")
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  sent <- ai_catch_updates()
  shiny::testServer(server_for("XYZ-1"), {
    rv <- session$userData$rv
    ai <- session$userData$ai
    # the first study's step 1: the workbook and the shells given, read
    session$setInputs(`ai-study_mode` = "new", `ai-new_id` = "NEW-9", `ai-new_title` = "Nine",
                      `ai-new_series` = test_series, `ai-toc_path` = ai_toc, `ai-adam_dir` = ai_adam,
                      `ai-language` = "English", `ai-max_levels` = 15)
    session$setInputs(`ai-read` = 1)
    expect_false(is.null(ai$prepared()))
    session$setInputs(`ai-shell_paths` = ai_toc, `ai-adam_spec` = "A/spec.xlsx")
    expect_match(output$`ai-shells_check`$html, "Shells read from:", fixed = TRUE)
    # a path field cleared in the page is empty on the server: nothing read from it
    session$setInputs(`ai-shell_paths` = "")
    expect_null(output$`ai-shells_check`)
    # an upload from A ...
    up <- data.frame(name = "shells.xlsx", size = 1L, type = "x", datapath = ai_toc)
    session$setInputs(`ai-shell_files` = up)
    expect_match(output$`ai-shells_check`$html, "Shells read from: shells.xlsx", fixed = TRUE)
    # ... the study changed to B: the read is gone and the upload is A's, not read
    rv$study <- open_study("NEW-AI")
    session$flushReact()
    expect_null(ai$prepared())
    expect_null(output$`ai-shells_check`)
    # (the fields emptied: B has no step 1 settings of its own)
    expect_identical(sent$toc_path$value, "")
    expect_identical(sent$adam_spec$value, "")
    # another upload is read
    b <- file.path(tempdir(), "b.xlsx")
    file.copy(ai_toc, b, overwrite = TRUE)
    session$setInputs(`ai-shell_files` = data.frame(name = "b.xlsx", size = 1L, type = "x",
                                                    datapath = b))
    expect_match(output$`ai-shells_check`$html, "b.xlsx", fixed = TRUE)
  })
})

test_that("step 1: after a study change the datasets to send come from the new study only", {
  local_home()
  ai_study()
  new_study("NEW-AI")
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  # A has ADLB (B lacks it), B has ADRS (A lacks it)
  adam_in <- function(files) {
    d <- tempfile("adam-")
    dir.create(d)
    file.copy(file.path(ai_adam, files), d)
    d
  }
  dir_a <- adam_in(c("adsl.xpt", "adae.xpt", "adlb.xpt"))
  dir_b <- adam_in(c("adsl.xpt", "adae.xpt", "adrs.xpt"))
  sent_ds <- new.env()
  testthat::local_mocked_bindings(
    updateCheckboxGroupInput = function(session, inputId, label = NULL, choices = NULL,
                                        selected = NULL, inline = FALSE, choiceNames = NULL,
                                        choiceValues = NULL) {
      assign(inputId, list(selected = selected, values = choiceValues), envir = sent_ds)
    },
    .package = "shiny")
  shiny::testServer(server_for("XYZ-1"), {
    rv <- session$userData$rv
    ai <- session$userData$ai
    session$setInputs(`ai-study_mode` = "new", `ai-new_id` = "NEW-9", `ai-new_title` = "Nine",
                      `ai-new_series` = test_series, `ai-toc_path` = ai_toc, `ai-adam_dir` = dir_a,
                      `ai-language` = "English", `ai-max_levels` = 15)
    session$setInputs(`ai-read` = 1)
    expect_setequal(sent_ds$datasets$selected, c("ADSL", "ADAE", "ADLB"))
    # a subset ticked in A
    session$setInputs(`ai-datasets` = c("ADSL", "ADLB"))
    # ... the study changed to B, read from B's own ADaM folder
    rv$study <- open_study("NEW-AI")
    session$flushReact()
    session$setInputs(`ai-adam_dir` = dir_b)
    session$setInputs(`ai-read` = 2)
    expect_setequal(sent_ds$datasets$values, c("ADSL", "ADAE", "ADRS"))
    expect_setequal(sent_ds$datasets$selected, c("ADSL", "ADAE", "ADRS"))
  })
})

test_that("6-2-3-1-10-2: step 1 has the general sheet chosen at first; taken out, or kept empty with the study, it stays out", {
  skip_on_cran()
  local_home()
  withr::local_options(tflplanner.ai_drafts = TRUE)
  k <- .ai_sample_kit(withr::local_tempdir())
  more <- file.path(withr::local_tempdir(), "more.xlsx")
  p <- ai_study()
  sent <- ai_catch_updates()
  shiny::testServer(server_for("XYZ-1"), {
    session$setInputs(`ai-toc_path` = k$toc, `ai-shell_paths` = k$shells)
    expect_identical(sent$sheets$selected, "General conventions")
    # taken out by the person: the same workbooks with one more do not bring it back
    session$setInputs(`ai-sheets` = character())
    file.copy(ai_toc, more)
    session$setInputs(`ai-shell_paths` = paste(k$shells, more, sep = "\n"))
    expect_false("General conventions" %in% sent$sheets$selected)
  })
  # a study whose step 1 was kept with none: none
  .ai_step1_write(p, list(toc = k$toc, shells = k$shells, sheets = character()))
  Sys.setFileTime(.ai_step1_file(p), Sys.time() + 60)
  sent <- ai_catch_updates()
  shiny::testServer(server_for("XYZ-1"), {
    session$setInputs(`ai-toc_path` = k$toc, `ai-shell_paths` = k$shells)
    expect_length(sent$sheets$selected, 0L)
  })
})
