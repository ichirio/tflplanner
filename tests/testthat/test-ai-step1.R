# The AI tab's step 1 kept with the study (#512): ai/step1.yml, its helpers
# (R/ai_draft.R) and the tab filling step 1 from it

test_that("paths inside the study are stored relative to it, others absolute", {
  d <- normalizePath(withr_tempdir(), "/")
  study <- file.path(d, "S-1")
  dir.create(study)
  inside <- file.path(study, "docs", "TOC.xlsx")
  outside <- file.path(d, "elsewhere", "SAP.pdf")
  expect_identical(.ai_path_store(c(inside, outside), study), c("docs/TOC.xlsx", outside))
  # (back slashes, quotes and blanks; case of the drive and folders ignored)
  expect_identical(.ai_path_store(paste0('"', gsub("/", "\\\\", inside), '" '), study), "docs/TOC.xlsx")
  expect_identical(.ai_path_store(c("", NA), study), character())
  # read back: a relative path from the study folder, an absolute one as it is
  back <- .ai_path_resolve(c("docs/TOC.xlsx", outside), study)
  expect_identical(back, c(normalizePath(inside, "/", mustWork = FALSE), outside))
  # (a folder with the study's name as a prefix is not inside)
  expect_identical(.ai_path_store(paste0(study, "-2/x.xlsx"), study), paste0(study, "-2/x.xlsx"))
})

test_that("step1.yml: every field round trips, paths relative inside the study", {
  skip_if_not_installed("yaml")
  d <- normalizePath(withr_tempdir(), "/")
  study <- file.path(d, "S-1")
  dir.create(study)
  x <- list(toc = file.path(study, "docs", "TOC_SHELL.xlsx"), toc_sheet = "TOC",
            shells = c(file.path(study, "docs", "SHELLS.xlsx"), file.path(d, "out", "S2.xlsx")),
            adam = file.path(study, "data", "adam"), adam_spec = file.path(d, "define.xml"),
            docs = file.path(study, "ai", "docs", "SAP.pdf"), language = "Japanese",
            templates = FALSE, agent_reads = c("workbook", "adam"), agent_max_reads = 5L,
            sheets = c("Notes", "T-14-1"),
            sheet_roles = c(TOC = "toc", Safety = "other", `T-14-1` = "shell", yes = "other"))
  f <- .ai_step1_write(study, x)
  expect_identical(f, file.path(study, "ai", "step1.yml"))
  txt <- paste(readLines(f), collapse = "\n")
  expect_match(txt, "toc: docs/TOC_SHELL.xlsx", fixed = TRUE)
  expect_match(txt, "adam: data/adam", fixed = TRUE)
  expect_match(txt, "- docs/SHELLS.xlsx", fixed = TRUE)
  expect_false(grepl(study, txt, fixed = TRUE))
  y <- .ai_step1_read(study)
  abs <- function(p) normalizePath(p, "/", mustWork = FALSE)
  expect_identical(y$toc, abs(x$toc))
  expect_identical(y$shells, c(abs(x$shells[1L]), x$shells[2L]))
  expect_identical(y$adam, abs(x$adam))
  expect_identical(y$adam_spec, x$adam_spec)
  expect_identical(y$docs, abs(x$docs))
  expect_identical(y[c("toc_sheet", "language", "templates", "agent_reads", "agent_max_reads", "sheets")],
                   x[c("toc_sheet", "language", "templates", "agent_reads", "agent_max_reads", "sheets")])
  expect_identical(y$sheet_roles, x$sheet_roles)
  # the study copied elsewhere: the relative paths follow it
  copy <- file.path(d, "S-1-copy")
  dir.create(file.path(copy, "ai"), recursive = TRUE)
  file.copy(f, file.path(copy, "ai", "step1.yml"))
  expect_identical(.ai_step1_read(copy)$toc, abs(file.path(copy, "docs", "TOC_SHELL.xlsx")))
})

test_that("step1.yml: blanks, the chat's language and no roles; none kept reads as NULL", {
  skip_if_not_installed("yaml")
  d <- normalizePath(withr_tempdir(), "/")
  expect_null(.ai_step1_read(d))
  .ai_step1_write(d, list(toc = NULL, shells = character(), adam = "", language = "",
                          templates = TRUE, agent_reads = character(), sheets = character()))
  y <- .ai_step1_read(d)
  expect_null(y$toc)
  expect_identical(y$shells, character())
  expect_null(y$adam)
  expect_identical(y$language, "")
  expect_true(y$templates)
  expect_identical(y$agent_reads, character())
  expect_null(y$sheet_roles)
  # a file that does not read: none (said in the console)
  writeLines("toc: [unclosed", file.path(d, "ai", "step1.yml"))
  expect_null(suppressMessages(.ai_step1_read(d)))
})

test_that("sheet roles are kept by sheet name; those of sheets that are gone are listed", {
  saved <- c(TOC = "toc", Safety = "other", Old = "other", `T-14-1` = "shell")
  r <- .ai_step1_roles(saved, c("T-14-1", "TOC", "Safety", "New"))
  expect_identical(r$roles, c(TOC = "toc", Safety = "other", `T-14-1` = "shell"))
  expect_identical(r$gone, "Old")
  # (a workbook with none of them)
  r <- .ai_step1_roles(saved, "Other")
  expect_null(r$roles)
  expect_identical(r$gone, names(saved))
  expect_identical(.ai_step1_roles(NULL, "A")$gone, NULL)
})

test_that("where a workbook is kept: inside the study as it is, else docs/, an upload always docs/", {
  d <- normalizePath(withr_tempdir(), "/")
  study <- file.path(d, "S-1")
  dir.create(file.path(study, "docs"), recursive = TRUE)
  inside <- file.path(study, "docs", "in.xlsx")
  out <- file.path(d, "out.xlsx")
  writeLines("x", inside)
  writeLines("x", out)
  expect_identical(.ai_kept_path(inside, "in.xlsx", study), normalizePath(inside, "/"))
  # not copied yet: the path as typed
  expect_identical(.ai_kept_path(out, "out.xlsx", study), out)
  # copied: the copy
  file.copy(out, file.path(study, "docs", "out.xlsx"))
  expect_identical(.ai_kept_path(out, "out.xlsx", study), file.path(study, "docs", "out.xlsx"))
  # an upload: its temporary path is of no use; the copy it will be
  expect_identical(.ai_kept_path(tempfile(fileext = ".xlsx"), "up.xlsx", study, upload = TRUE),
                   file.path(study, "docs", "up.xlsx"))
})

# the updates the server sends to the fields (shiny's update*Input() mocked)
step1_catch <- function(env = parent.frame()) {
  sent <- new.env()
  keep <- function(id, ...) assign(id, list(...), envir = sent)
  testthat::local_mocked_bindings(
    updateTextInput = function(session, inputId, label = NULL, value = NULL, placeholder = NULL) {
      keep(inputId, value = value)
    },
    updateTextAreaInput = function(session, inputId, label = NULL, value = NULL, placeholder = NULL) {
      keep(inputId, value = value)
    },
    updateSelectInput = function(session, inputId, label = NULL, choices = NULL, selected = NULL) {
      keep(inputId, choices = choices, selected = selected)
    },
    updateSelectizeInput = function(session, inputId, label = NULL, choices = NULL, selected = NULL,
                                    options = list(), server = FALSE) {
      keep(inputId, choices = choices, selected = selected)
    },
    updateCheckboxInput = function(session, inputId, label = NULL, value = NULL) {
      keep(inputId, value = value)
    },
    updateCheckboxGroupInput = function(session, inputId, label = NULL, choices = NULL, selected = NULL,
                                        inline = FALSE, choiceNames = NULL, choiceValues = NULL) {
      keep(inputId, selected = selected)
    },
    updateNumericInput = function(session, inputId, label = NULL, value = NULL, min = NULL,
                                  max = NULL, step = NULL) {
      keep(inputId, value = value)
    },
    .package = "shiny", .env = env)
  sent
}

test_that("a study opened in the tab: step 1 filled from ai/step1.yml, a path gone still shown", {
  skip_if_not_installed("yaml")
  local_home()
  s <- new_study("KEP-1")
  .ai_step1_write(s$path, list(
    toc = file.path(s$path, "docs", "TOC.xlsx"), toc_sheet = "TOC",
    shells = file.path(s$path, "docs", "SHELLS.xlsx"), adam = file.path(s$path, "data", "adam"),
    adam_spec = file.path(s$path, "docs", "define.xml"), docs = file.path(s$path, "ai", "docs", "SAP.pdf"),
    language = "English", templates = FALSE, agent_reads = "adam", agent_max_reads = 7L,
    sheets = "Notes", sheet_roles = c(TOC = "toc", Safety = "other")))
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  sent <- step1_catch()
  shiny::testServer(server_for("KEP-1"), {
    session$flushReact()
    abs <- function(...) normalizePath(file.path(s$path, ...), "/", mustWork = FALSE)
    expect_identical(sent$toc_path$value, abs("docs", "TOC.xlsx"))
    expect_identical(sent$shell_paths$value, abs("docs", "SHELLS.xlsx"))
    expect_identical(sent$adam_dir$value, abs("data", "adam"))
    expect_identical(sent$adam_spec$value, abs("docs", "define.xml"))
    expect_identical(sent$language$selected, "English")
    # (6-3-3-4-1: the screen has no "templates" choice; a FALSE kept from before is not shown)
    expect_null(sent$templates)
    expect_identical(sent$agent_reads$selected, "adam")
    expect_identical(sent$agent_max_reads$value, 7L)
    expect_identical(sent$toc_sheet$selected, "TOC")
    expect_identical(sent$sheets$selected, "Notes")
    # (the docs list shows the file that is not there, flagged)
    html <- output[["ai-ref_list"]]$html
    expect_match(html, "SAP.pdf", fixed = TRUE)
    expect_match(html, "not found", fixed = TRUE)
    expect_match(output[["ai-step1_note"]]$html, "ai/step1.yml", fixed = TRUE)
  })
})

test_that("the dry run keeps step 1 in ai/step1.yml first; a study with no ai/ waits for the write", {
  skip_if_not_installed("yaml")
  skip_if_not_installed("haven")
  local_home()
  s <- new_study("KEP-2")
  adam <- file.path(s$path, "data", "adam")
  dir.create(adam, recursive = TRUE, showWarnings = FALSE)
  df <- utils::head(tflspec::adsl, 5L)
  for (v in names(df)) if (is.factor(df[[v]])) df[[v]] <- as.character(df[[v]])
  haven::write_xpt(df, file.path(adam, "adsl.xpt"))
  toc <- file.path(s$path, "docs", "toc.xlsx")
  dir.create(dirname(toc), recursive = TRUE, showWarnings = FALSE)
  file.copy(system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner"), toc)
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  shiny::testServer(server_for("KEP-2"), {
    adam <- normalizePath(adam, "/")
    session$setInputs(`ai-study_mode` = "open", `ai-toc_path` = toc, `ai-shell_paths` = "",
                      `ai-adam_dir` = adam, `ai-adam_spec` = "", `ai-toc_sheet` = "",
                      `ai-language` = "Japanese",
                      `ai-agent_reads` = "workbook", `ai-agent_max_reads` = 4L)
    # (no ai/ folder yet: the dry run writes nothing into the study)
    session$setInputs(`ai-read` = 1L)
    expect_false(file.exists(file.path(s$path, "ai", "step1.yml")))
    # with the folder there (a study asked before): kept at the dry run
    dir.create(file.path(s$path, "ai"))
    session$setInputs(`ai-read` = 2L)
    y <- .ai_step1_read(s$path)
    expect_identical(y$toc, normalizePath(toc, "/"))
    expect_identical(y$adam, adam)
    expect_identical(y$language, "Japanese")
    expect_true(y$templates)  # (6-3-3-4-1: a request from the screen always has templates = TRUE)
    expect_identical(y$agent_reads, "workbook")
    expect_identical(y$agent_max_reads, 4L)
    txt <- readLines(file.path(s$path, "ai", "step1.yml"))
    expect_true("toc: docs/toc.xlsx" %in% txt)
    expect_true("adam: data/adam" %in% txt)
  })
})

test_that("a new study: step 1 held until the requests are written, then kept in its ai/step1.yml", {
  skip_if_not_installed("yaml")
  skip_if_not_installed("haven")
  local_home()
  new_study("KEP-3")
  adam <- normalizePath(file.path(withr_tempdir(), "adam"), "/", mustWork = FALSE)
  dir.create(adam)
  df <- utils::head(tflspec::adsl, 5L)
  for (v in names(df)) if (is.factor(df[[v]])) df[[v]] <- as.character(df[[v]])
  haven::write_xpt(df, file.path(adam, "adsl.xpt"))
  toc <- system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner")
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  shiny::testServer(server_for("KEP-3"), {
    session$setInputs(`ai-study_mode` = "new", `ai-new_id` = "NEW-3", `ai-new_title` = "Three",
                      `ai-new_series` = test_series,
                      `ai-toc_path` = toc, `ai-shell_paths` = "", `ai-adam_dir` = adam,
                      `ai-adam_spec` = "", `ai-language` = "English",
                      `ai-agent_reads` = "adam", `ai-agent_max_reads` = 2L, `ai-max_levels` = 15)
    session$setInputs(`ai-read` = 1)
    dir <- file.path(studies_root(), "NEW-3")
    # (read only: the study's folder is not there)
    expect_false(dir.exists(dir))
    session$setInputs(`ai-write` = 1)
    expect_true(dir.exists(dir))
    y <- .ai_step1_read(dir)
    # the workbook as kept in the study (the copy), the ADaM folder where it is
    expect_identical(y$toc, normalizePath(file.path(dir, "docs", basename(toc)), "/"))
    expect_true(file.exists(y$toc))
    expect_identical(y$adam, adam)
    expect_identical(y$agent_reads, "adam")
    expect_identical(y$agent_max_reads, 2L)
    expect_true(any(readLines(file.path(dir, "ai", "step1.yml")) == paste0("toc: docs/", basename(toc))))
  })
})

# ---- step 1 filled from tflspec's ai/prepare.yml (#512, tflspec#708) ----------
# A study whose requests tflspec's own tfl_ai_prepare() wrote on the sample
prepared_study <- function(id, ..., env = parent.frame()) {
  adam <- normalizePath(file.path(withr_tempdir(env), "adam"), "/", mustWork = FALSE)
  dir.create(adam)
  df <- utils::head(tflspec::adsl, 5L)
  for (v in names(df)) if (is.factor(df[[v]])) df[[v]] <- as.character(df[[v]])
  haven::write_xpt(df, file.path(adam, "adsl.xpt"))
  s <- new_study(id)
  dir.create(file.path(s$path, "docs"), showWarnings = FALSE)
  toc <- file.path(s$path, "docs", "toc.xlsx")
  file.copy(system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner"), toc)
  suppressWarnings(tfl_ai_prepare(s$path, toc = toc, adam = adam, dry_run = FALSE,
                                           quiet = TRUE, ...))
  list(study = s, toc = toc, adam = adam)
}

skip_if_no_prepare_settings <- function() {
  skip_if_not_installed("yaml")
  skip_if_not_installed("haven")
  skip_if(!exists("tfl_ai_prepare_settings", envir = asNamespace("tflplanner"), inherits = FALSE),
          "this tflplanner has no tfl_ai_prepare_settings()")
}

test_that("a study opened in the tab: step 1 filled from the ai/prepare.yml tflspec wrote", {
  skip_if_no_prepare_settings()
  local_home()
  p <- prepared_study("KEP-4", language = "Japanese", agent_reads = c("workbook", "adam"),
                      agent_max_reads = 6L, templates = FALSE, docs = character(),
                      sheet_roles = c(Safety = "other"))
  expect_true(file.exists(file.path(p$study$path, "ai", "prepare.yml")))
  expect_false(file.exists(file.path(p$study$path, "ai", "step1.yml")))
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  sent <- step1_catch()
  shiny::testServer(server_for("KEP-4"), {
    session$flushReact()
    expect_identical(sent$toc_path$value, normalizePath(p$toc, "/"))
    expect_identical(sent$adam_dir$value, normalizePath(p$adam, "/"))
    expect_identical(sent$language$selected, "Japanese")
    expect_null(sent$templates)  # (6-3-3-4-1: a kept FALSE is not shown: no such choice on the screen)
    expect_identical(sent$agent_reads$selected, c("workbook", "adam"))
    expect_identical(sent$agent_max_reads$value, 6L)
    expect_match(output[["ai-step1_note"]]$html, "ai/prepare.yml", fixed = TRUE)
    expect_false(grepl("could not be read", output[["ai-step1_note"]]$html, fixed = TRUE))
  })
})

test_that("a study opened in the tab: max levels from its own ai/prepare.yml, not 15", {
  skip_if_no_prepare_settings()
  local_home()
  prepared_study("KEP-8", max_levels = 20L)
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  sent <- step1_catch()
  shiny::testServer(server_for("KEP-8"), {
    session$flushReact()
    expect_identical(sent$max_levels$value, 20L)
  })
})

test_that("a study with no ai/prepare.yml: the fields keep the screen's defaults", {
  skip_if_no_prepare_settings()
  local_home()
  new_study("KEP-5")
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  sent <- step1_catch()
  shiny::testServer(server_for("KEP-5"), {
    session$flushReact()
    expect_null(sent$toc_path)
    expect_null(sent$language)
    expect_null(sent$agent_reads)
    expect_false(grepl("filled from", output[["ai-step1_note"]]$html, fixed = TRUE))
  })
})

test_that("an ai/prepare.yml of a newer version, or unreadable: one line, the defaults, no crash", {
  skip_if_no_prepare_settings()
  local_home()
  s <- new_study("KEP-6")
  dir.create(file.path(s$path, "ai"))
  f <- file.path(s$path, "ai", "prepare.yml")
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  for (txt in list(c("version: 99", 'toc: "docs/toc.xlsx"'), "toc: [unclosed")) {
    writeLines(txt, f)
    sent <- step1_catch()
    shiny::testServer(server_for("KEP-6"), {
      session$flushReact()
      expect_null(sent$toc_path)
      html <- output[["ai-step1_note"]]$html
      expect_match(html, "The saved settings of step 1 could not be read: ", fixed = TRUE)
      expect_match(html, "prepare.yml", fixed = TRUE)
    })
  }
})

test_that("a rewrite of the requests starts from the filled fields (the file's values go to tflspec)", {
  skip_if_no_prepare_settings()
  local_home()
  p <- prepared_study("KEP-7", language = "Japanese", agent_max_reads = 6L)
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  shiny::testServer(server_for("KEP-7"), {
    session$flushReact()
    # (the fields as the updates leave them: the inputs the browser would hold)
    session$setInputs(`ai-study_mode` = "open", `ai-toc_path` = normalizePath(p$toc, "/"),
                      `ai-shell_paths` = "", `ai-adam_dir` = normalizePath(p$adam, "/"),
                      `ai-adam_spec` = "", `ai-toc_sheet` = "", `ai-language` = "English",
                      `ai-agent_reads` = "adam", `ai-agent_max_reads` = 9L)
    session$setInputs(`ai-read` = 1)
    session$setInputs(`ai-write` = 1)
    session$setInputs(`ai-write_ok` = 1)
    y <- tfl_ai_prepare_settings(p$study$path)
    # the new value is in the file, the file's other values stay
    expect_identical(y$language, "English")
    expect_identical(y$agent_max_reads, 9L)
    expect_identical(y$agent_reads, "adam")
  })
})

test_that("both files there: the newer one fills step 1, a tie goes to ai/prepare.yml", {
  skip_if_no_prepare_settings()
  local_home()
  p <- prepared_study("KEP-8", language = "Japanese")
  written <- as.POSIXct(tfl_ai_prepare_settings(p$study$path) |> attr("written"),
                        format = "%Y-%m-%d %H:%M:%S")
  f1 <- file.path(p$study$path, "ai", "step1.yml")
  # a dry run after the write changed the language
  .ai_step1_write(p$study$path, list(toc = p$toc, adam = p$adam, language = "English"))
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  for (case in c("dry run newer", "tie", "dry run older")) {
    Sys.setFileTime(f1, written + c(10, 0, -10)[match(case, c("dry run newer", "tie", "dry run older"))])
    want <- if (case == "dry run newer") "English" else "Japanese"
    sent <- step1_catch()
    shiny::testServer(server_for("KEP-8"), {
      session$flushReact()
      expect_identical(sent$language$selected, want, label = case)
      expect_match(output[["ai-step1_note"]]$html,
                   if (case == "dry run newer") "ai/step1.yml" else "ai/prepare.yml", fixed = TRUE)
    })
  }
})

# spec 6-2-3-4-3: the references' field
test_that("6-2-3-4-3: with the computer's dialog the references have a button and no path box; the line under the list says what is read and where it goes", {
  local_mocked_bindings(.ai_dialog_ok = function() TRUE)
  html <- as.character(ai_ui("ai", "en"))
  expect_true(grepl('id="ai-ref_browse"', html, fixed = TRUE))
  expect_false(grepl('id="ai-ref_path"', html, fixed = TRUE))
  expect_false(grepl("SAP.pdf", html, fixed = TRUE))
  # the other paths stay, and show the chosen path
  expect_true(grepl('id="ai-toc_path"', html, fixed = TRUE))
  expect_true(grepl("Can be read: Word, PowerPoint, PDF", html, fixed = TRUE))
  expect_true(grepl("Put in docs/, their text made in ai/docs/, when you press \"Write the requests\"", html, fixed = TRUE))
  expect_true(grepl("officer", html, fixed = TRUE))  # (in the tooltip)
  ja <- as.character(ai_ui("ai", "ja"))
  expect_true(grepl("「依頼を書く」を押すと、docs/ に置き、そのテキストを ai/docs/ に作ります", ja, fixed = TRUE))
  # no dialog (a server): the box stays, its placeholder names no single format
  local_mocked_bindings(.ai_dialog_ok = function() FALSE)
  html <- as.character(ai_ui("ai", "en"))
  expect_true(grepl('id="ai-ref_path"', html, fixed = TRUE))
  expect_false(grepl("SAP.pdf", html, fixed = TRUE))
  expect_true(grepl("Can be read: Word, PowerPoint, PDF", html, fixed = TRUE))
})

test_that("6-2-3-4-3: what the study already has in ai/docs/ is in the list at once, not the text made from it", {
  skip_if_not_installed("yaml")
  local_home()
  s <- new_study("KEP-5")
  d <- file.path(s$path, "ai", "docs")
  dir.create(d, recursive = TRUE)
  writeLines("word", file.path(d, "sap.docx"))
  writeLines("its text", file.path(d, "sap.md"))
  writeLines("my notes", file.path(d, "notes.md"))
  got <- basename(.ai_docs_in_study(s$path))
  expect_setequal(got, c("sap.docx", "notes.md"))
  expect_identical(.ai_docs_in_study(file.path(s$path, "no")), character())
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  shiny::testServer(server_for("KEP-5"), {
    session$flushReact()
    html <- output[["ai-ref_list"]]$html
    expect_match(html, "sap.docx", fixed = TRUE)
    expect_match(html, "notes.md", fixed = TRUE)
    expect_false(grepl("sap.md", html, fixed = TRUE))
    # the × takes it off the list; the file stays
    session$setInputs(`ai-ref_remove` = list(id = normalizePath(file.path(d, "sap.docx"), "/"), n = 1))
    expect_false(grepl("sap.docx", output[["ai-ref_list"]]$html, fixed = TRUE))
    expect_true(file.exists(file.path(d, "sap.docx")))
  })
})
