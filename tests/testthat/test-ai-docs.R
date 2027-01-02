# A document as Markdown for the agent: .docx, .pdf, a workbook; the
# documents tfl_ai_prepare(docs = ) places, as text, named in AGENTS.md

test_that("a workbook: each sheet a heading and a table of its cells", {
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("readxl")
  xl <- file.path(withr::local_tempdir(), "sap-tables.xlsx")
  openxlsx::write.xlsx(list(
    Sets = data.frame(Set = c("SAF", "FAS"), Definition = c("all treated", "a | b")),
    Empty = data.frame()), xl)
  txt <- tfl_ai_doc_text(xl)
  expect_match(txt, "## Sets\n\n| Set | Definition |\n| --- | --- |\n| SAF | all treated |\n| FAS | a \\| b |",
               fixed = TRUE)
  expect_match(txt, "## Empty\n\n(empty)", fixed = TRUE)
  f <- file.path(dirname(xl), "out.md")
  expect_invisible(tfl_ai_doc_text(xl, file = f))
  expect_identical(paste(readLines(f, encoding = "UTF-8"), collapse = "\n"), txt)
})

test_that("a Word file: headings, paragraphs, list items and tables", {
  skip_if_not_installed("officer")
  d <- officer::read_docx()
  d <- officer::body_add_par(d, "Statistical Analysis Plan", style = "heading 1")
  d <- officer::body_add_par(d, "Some text here.", style = "Normal")
  d <- officer::body_add_par(d, "Analysis sets", style = "heading 2")
  d <- officer::body_add_table(d, data.frame(Set = c("SAF", "FAS"),
                                             Definition = c("all treated", "all randomized")),
                               style = "table_template")
  d <- officer::body_add_par(d, "After the table.", style = "Normal")
  f <- file.path(withr::local_tempdir(), "sap.docx")
  print(d, target = f)
  txt <- tfl_ai_doc_text(f)
  expect_match(txt, "# Statistical Analysis Plan\n\nSome text here.\n\n## Analysis sets\n\n| Set | Definition |\n| --- | --- |\n| SAF | all treated |\n| FAS | all randomized |\n\nAfter the table.",
               fixed = TRUE)
})

test_that("a PDF: its text page by page, each page marked", {
  skip_if_not_installed("pdftools")
  f <- file.path(withr::local_tempdir(), "sap.pdf")
  grDevices::pdf(f)
  graphics::plot.new()
  graphics::text(0.5, 0.9, "Statistical Analysis Plan")
  graphics::plot.new()
  graphics::text(0.5, 0.5, "Page two")
  grDevices::dev.off()
  txt <- tfl_ai_doc_text(f)
  expect_match(txt, "<!-- page 1 -->", fixed = TRUE)
  expect_match(txt, "Statistical Analysis Plan", fixed = TRUE)
  expect_match(txt, "<!-- page 2 -->\n\n", fixed = TRUE)
  expect_match(txt, "Page two", fixed = TRUE)
})

test_that("what is not a document, or a package missing, is said", {
  f <- file.path(withr::local_tempdir(), "x.zzz")
  writeLines("x", f)
  expect_error(tfl_ai_doc_text(f), "not a document this reads")
  expect_error(tfl_ai_doc_text(file.path(dirname(f), "none.docx")), "no file")
  md <- file.path(dirname(f), "note.md")
  writeLines(c("# A note", "", "text"), md)
  expect_identical(tfl_ai_doc_text(md), "# A note\n\ntext")
})

test_that("6-2-3-4-1: a .csv / .tsv as a Markdown table", {
  d <- withr::local_tempdir()
  f <- file.path(d, "sets.csv")
  utils::write.csv(data.frame(Set = c("SAF", "FAS"), Definition = c("all treated", "a, b")), f,
                   row.names = FALSE)
  expect_identical(tfl_ai_doc_text(f),
                   "| Set | Definition |\n| --- | --- |\n| SAF | all treated |\n| FAS | a, b |")
  f <- file.path(d, "sets.tsv")
  writeLines(c("Set\tDefinition", "SAF\tall treated"), f)
  expect_identical(tfl_ai_doc_text(f), "| Set | Definition |\n| --- | --- |\n| SAF | all treated |")
})

test_that("6-2-3-4-1: a .pptx slide by slide, its text and tables", {
  skip_if_not_installed("officer")
  p <- officer::read_pptx()
  p <- officer::add_slide(p, layout = "Title and Content", master = "Office Theme")
  p <- officer::ph_with(p, "Study DMY-001", location = officer::ph_location_type("title"))
  p <- officer::ph_with(p, data.frame(Set = c("SAF", "FAS"), Definition = c("all treated", "all randomized")),
                        location = officer::ph_location_type("body"))
  f <- file.path(withr::local_tempdir(), "plan.pptx")
  print(p, target = f)
  expect_identical(tfl_ai_doc_text(f), paste0(
    "## Slide 1\n\nStudy DMY-001\n\n| Set | Definition |\n| --- | --- |\n",
    "| SAF | all treated |\n| FAS | all randomized |"))
})

test_that("6-2-3-4-1: an .rtf TLF: its titles and footnotes as text, its table as Markdown", {
  skip_if_not_installed("rtfreporter")
  df <- data.frame(Characteristic = c("Age", "Sex"), Placebo = c("50", "M"), Drug = c("51", "F"))
  doc <- rtfreporter::rtf_document() |>
    rtfreporter::rtf_tables(list(rtfreporter::rtftable(df)),
                            titles = c("Table 14.1.1", "Demographics (DMY-001)"),
                            footnotes = "Fictional data.")
  f <- file.path(withr::local_tempdir(), "t1.rtf")
  suppressMessages(rtfreporter::generate_rtfreport(doc, f, overwrite = TRUE))
  expect_identical(tfl_ai_doc_text(f), paste0(
    "Table 14.1.1\n\nDemographics (DMY-001)\n\n| Characteristic | Placebo | Drug |\n| --- | --- | --- |\n",
    "| Age | 50 | 51 |\n| Sex | M | F |\n\nFictional data."))
})

test_that("6-2-3-4-1: an .html page: headings, tables and text", {
  f <- file.path(withr::local_tempdir(), "sap.html")
  writeLines(c("<html><head><title>x</title><style>p {}</style></head><body>",
               "<h1>Study DMY-001</h1><p>Sets &amp; text</p><h2>Sets</h2>",
               "<table><tr><th>Set</th><th>Definition</th></tr><tr><td>SAF</td><td>all <b>treated</b></td></tr></table>",
               "</body></html>"), f)
  expect_identical(tfl_ai_doc_text(f), paste0(
    "# Study DMY-001\n\nSets & text\n\n## Sets\n\n| Set | Definition |\n| --- | --- |\n",
    "| SAF | all treated |"))
})

test_that("6-2-3-4-1: an .xml / .json / .yaml as its own text", {
  d <- withr::local_tempdir()
  for (x in c("xml", "json", "yaml", "yml")) {
    f <- file.path(d, paste0("study.", x))
    writeLines(c("study: DMY-001", "  sets: SAF"), f)
    expect_identical(tfl_ai_doc_text(f), "study: DMY-001\n  sets: SAF")
  }
})

test_that("6-2-3-4-2: an old .doc / .ppt: save it as .docx / .pptx; another format: the list", {
  d <- withr::local_tempdir()
  writeLines("x", f <- file.path(d, "sap.doc"))
  expect_error(tfl_ai_doc_text(f), "save it as .docx", fixed = TRUE)
  writeLines("x", f <- file.path(d, "plan.ppt"))
  expect_error(tfl_ai_doc_text(f), "save it as .pptx", fixed = TRUE)
  writeLines("x", f <- file.path(d, "x.zzz"))
  expect_error(tfl_ai_doc_text(f), "(.docx, .pptx, .pdf,", fixed = TRUE)
})

test_that("a document already in ai/docs/ and named from there is kept, not copied onto itself", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  dir.create(file.path(d, "ai", "docs"), recursive = TRUE)
  sap <- file.path(d, "ai", "docs", "sap.md")
  writeLines(c("# SAP", "", "the analysis sets"), sap)
  copy_series_templates(d, series = "tflspec_v1")
  r <- tfl_ai_prepare(unit = "toc", d, system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner"),
                      adam = "adam", quiet = TRUE, size = 3L, docs = sap)
  expect_identical(readLines(sap, encoding = "UTF-8"), c("# SAP", "", "the analysis sets"))
  expect_identical(r$agent_files, "ai/docs/sap.md")
  # a study's own docs/ too: it stays there (6-2-3-4-4), its text for the agent in
  # ai/docs/, the agent's folder (#528): a workbook as text, a .md as a copy
  dir.create(file.path(d, "docs"))
  own <- file.path(d, "docs", "notes.md")
  writeLines(c("# Notes", "", "a rule"), own)
  skip_if_not_installed("openxlsx")
  xl <- file.path(d, "docs", "guide.xlsx")
  openxlsx::write.xlsx(list(Rules = data.frame(Topic = "Baseline", Rule = "last before dose")), xl)
  copy_series_templates(d, series = "tflspec_v1")
  r2 <- tfl_ai_prepare(unit = "toc", d, system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner"),
                       adam = "adam", quiet = TRUE, size = 3L, docs = c(own, xl), overwrite = TRUE)
  expect_setequal(r2$agent_files, c("ai/docs/notes.md", "ai/docs/guide.md"))
  expect_true(file.exists(file.path(d, "ai", "docs", "notes.md")))
  expect_false(file.exists(file.path(d, "ai", "docs", "guide.xlsx")))
  expect_true(file.exists(xl))
  expect_match(paste(readLines(file.path(d, "ai", "docs", "guide.md"), encoding = "UTF-8"), collapse = "\n"),
               "| Baseline | last before dose |", fixed = TRUE)
  ag <- paste(readLines(file.path(d, "ai", "AGENTS.md"), encoding = "UTF-8"), collapse = "\n")
  # (AGENTS.md's paths from ai/)
  expect_match(ag, "`docs/notes.md` (the text of ../docs/notes.md), `docs/guide.md` (the text of ../docs/guide.xlsx).", fixed = TRUE)
  # the helper itself: the same file by another spelling, a folder target, a real copy
  f <- file.path(root, "a.txt"); writeLines("keep", f)
  expect_true(.file_copy_safe(f, file.path(root, ".", "a.txt")))
  expect_identical(readLines(f), "keep")
  expect_true(.file_copy_safe(f, root))
  expect_identical(readLines(f), "keep")
  g <- file.path(root, "b.txt")
  expect_true(.file_copy_safe(f, g))
  expect_identical(readLines(g), "keep")
})

test_that("tfl_ai_prepare(docs = ): a workbook document placed as text beside it, named in AGENTS.md", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("openxlsx")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  xl <- file.path(root, "data-guide.xlsx")
  openxlsx::write.xlsx(list(Notes = data.frame(Topic = "Baseline", Rule = "last before dose")), xl)
  note <- file.path(root, "sap.md")
  writeLines(c("# SAP", "", "text"), note)
  copy_series_templates(d, series = "tflspec_v1")
  r <- tfl_ai_prepare(unit = "toc", d, system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner"),
                      adam = "adam", quiet = TRUE, size = 3L, docs = c(xl, note))
  # (the original stands in the study's docs/; ai/docs/ has only its text)
  expect_true(file.exists(file.path(d, "docs", "data-guide.xlsx")))
  expect_false(file.exists(file.path(d, "ai", "docs", "data-guide.xlsx")))
  expect_true(file.exists(file.path(d, "ai", "docs", "data-guide.md")))
  expect_match(paste(readLines(file.path(d, "ai", "docs", "data-guide.md"), encoding = "UTF-8"), collapse = "\n"),
               "| Baseline | last before dose |", fixed = TRUE)
  expect_setequal(r$agent_files, c("ai/docs/data-guide.md", "ai/docs/sap.md"))
  ag <- paste(readLines(file.path(d, "ai", "AGENTS.md"), encoding = "UTF-8"), collapse = "\n")
  expect_match(ag, "`docs/data-guide.md` (the text of ../docs/data-guide.xlsx), `docs/sap.md` (the text of ../docs/sap.md).", fixed = TRUE)
})

test_that("the agent's folder is ai/ alone: its paths from there, the study's facts, a workspace (#528)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  # (the study's copy of the series as tfl_ai_study_init() made its defaults: its cells, P4)
  copy_init_series(d)
  r <- tfl_ai_prepare(unit = "toc", d, system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner"),
                      adam = "adam", quiet = TRUE, size = 3L)
  rd <- function(...) paste(readLines(file.path(d, "ai", ...), encoding = "UTF-8"), collapse = "\n")
  # the agent's files name no path from the study folder
  for (f in c("AGENTS.md", "agent_prompt.md", "instructions-table.md", "requests/index.md")) {
    expect_false(grepl("`ai/[a-z]", rd(f)), info = f)
    expect_false(grepl("spec/data.yml", rd(f), fixed = TRUE), info = f)
  }
  expect_match(rd("AGENTS.md"), "`study_facts.md`", fixed = TRUE)
  facts <- rd("study_facts.md")
  expect_match(facts, "| SAF | Safety Population | `SAFFL == \"Y\"` |", fixed = TRUE)
  expect_match(facts, "- ADSL", fixed = TRUE)
  # the study's cell and header, for the draft to compare the shell's with
  expect_match(facts, "- A count's cell: `{n} ({p:.1f%})`, printed `xx (xx.x)`.", fixed = TRUE)
  expect_match(facts, "- The column header: the arm's name, no N", fixed = TRUE)
  expect_true("ai/study_facts.md" %in% r$files)
  ws <- list.files(file.path(d, "ai"), "[.]code-workspace$")
  expect_identical(ws, "study.code-workspace")
  expect_match(rd(ws), "\"path\": \".\"", fixed = TRUE)
  expect_true(file.exists(file.path(d, "ai", ".github", "copilot-instructions.md")))
  # the person's own files keep their paths from the study folder
  expect_false(tflspec:::.ai_for_agent(file.path(d, "ai", "status.md")))
  # spec/ changed: the check writes the facts again
  Sys.setFileTime(file.path(d, "ai", "study_facts.md"), Sys.time() - 3600)
  dy <- file.path(d, "spec", "data.yml")
  writeLines(sub("Safety Population", "Safety Set", readLines(dy)), dy)
  .ai_study_facts_write(d, if_older = TRUE)
  expect_match(rd("study_facts.md"), "| SAF | Safety Set |", fixed = TRUE)
})

test_that("study_facts.md says the study's count cell as the shell writes it, and the header's N", {
  expect_identical(.ai_cell_shape("{n} ({p:.1f%})"), "xx (xx.x)")
  expect_identical(.ai_cell_shape("{n:.0f} ({p:.1f%}%)"), "xx (xx.x%)")
  expect_identical(.ai_cell_shape("{mean:.2f}"), "xx.xx")
  x <- .ai_facts_cells(list(
    tflspec::tfl_item("plan_cells", list(categorical = "{n} ({p:.1f%}%)")),
    tflspec::tfl_item("plan_col_header", list(header = list(
      list(line = "1", cols = ".values", span = "each", text = "{col}\n(N={n})"))))))
  expect_match(x[1L], "printed `xx (xx.x%)`", fixed = TRUE)
  expect_identical(x[2L], "- The column header: the arm's name with its N.")
  x <- .ai_facts_cells(NULL)
  expect_match(x[1L], "none set", fixed = TRUE)
  expect_match(x[2L], "no N", fixed = TRUE)
})

test_that("6-2-3-4-1, 6-2-3-4-2: the AI tab's docs help names every format tfl_ai_doc_text() reads", {
  for (lang in c("en", "ja")) {
    help <- .ai_docs_help(function(x) tr(x, lang))
    for (ext in names(.ai_doc_formats())) {
      expect_match(help, sprintf("\\.%s(?![a-z])", ext), perl = TRUE, info = paste(lang, ext))
    }
  }
})

# ---- 6-2-3-4-4: the documents stand in the study's docs/ -------------------------

# a study with ADaM, its series, and a prepare of the documents `docs`
docs_study <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(d, "adam", paste0(x, ".xpt")))
  }
  copy_series_templates(d, series = "tflspec_v1")
  d
}
docs_prepare <- function(d, docs, ...) {
  tfl_ai_prepare(unit = "toc", d, system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner"),
                 adam = "adam", quiet = TRUE, size = 3L, docs = docs, ...)
}
page <- function(path, text) writeLines(c("<html><body>", paste0("<h1>", text, "</h1>"), "</body></html>"), path)

test_that("6-2-3-4-4: a document from outside stands in docs/, ai/docs/ holds only its text; a .md by hand has a copy there", {
  d <- docs_study()
  out <- withr::local_tempdir()
  page(sap <- file.path(out, "sap.html"), "SAP v1")
  writeLines(c("# Notes", "", "a rule"), note <- file.path(out, "notes.md"))
  r <- docs_prepare(d, c(sap, note))
  expect_true(file.exists(file.path(d, "docs", "sap.html")))
  expect_true(file.exists(file.path(d, "docs", "notes.md")))
  expect_false(file.exists(file.path(d, "ai", "docs", "sap.html")))
  expect_match(paste(readLines(file.path(d, "ai", "docs", "sap.md"), encoding = "UTF-8"), collapse = "\n"), "# SAP v1", fixed = TRUE)
  expect_identical(readLines(file.path(d, "ai", "docs", "notes.md"), encoding = "UTF-8"), c("# Notes", "", "a rule"))
  expect_setequal(r$agent_files, c("ai/docs/sap.md", "ai/docs/notes.md"))
  # (the agent's file says which original a text stands for, and that it is outside ai/)
  ag <- paste(readLines(file.path(d, "ai", "AGENTS.md"), encoding = "UTF-8"), collapse = "\n")
  expect_match(ag, "(the text of ../docs/sap.html)", fixed = TRUE)
  # (a document already in the study's docs/ stays where it is)
  r2 <- docs_prepare(d, file.path(d, "docs", "sap.html"), overwrite = TRUE)
  expect_identical(r2$agent_files, "ai/docs/sap.md")
  expect_false(file.exists(file.path(d, "docs", "docs")))
})

test_that("6-2-3-4-4: a study made earlier goes on: a document in ai/docs/ stays there, nothing moved, its text beside it", {
  d <- docs_study()
  dir.create(file.path(d, "ai", "docs"), recursive = TRUE)
  page(old <- file.path(d, "ai", "docs", "sap.html"), "SAP earlier")
  before <- unname(tools::md5sum(old))
  expect_no_message(r <- docs_prepare(d, old))
  expect_identical(unname(tools::md5sum(old)), before)
  expect_false(file.exists(file.path(d, "docs", "sap.html")))
  expect_true(file.exists(file.path(d, "ai", "docs", "sap.md")))
  expect_identical(r$agent_files, "ai/docs/sap.md")
  ag <- paste(readLines(file.path(d, "ai", "AGENTS.md"), encoding = "UTF-8"), collapse = "\n")
  expect_match(ag, "(the text of docs/sap.html)", fixed = TRUE)
  # (step 1 lists it for such a study, and the send finds its text)
  expect_identical(basename(.ai_docs_in_study(d)), "sap.html")
  expect_match(paste(.ai_api_docs(d)$text, collapse = ""), "SAP earlier", fixed = TRUE)
})

test_that("6-2-3-4-4: a second document of the same name stops, saying how to replace it; the same file does not", {
  d <- docs_study()
  out <- withr::local_tempdir()
  page(sap <- file.path(out, "sap.html"), "SAP v1")
  docs_prepare(d, sap)
  # (the same file again)
  expect_no_error(docs_prepare(d, sap, overwrite = TRUE))
  # (another file of that name)
  other <- withr::local_tempdir()
  page(sap2 <- file.path(other, "sap.html"), "SAP v2")
  expect_error(docs_prepare(d, sap2, overwrite = TRUE), "To replace it, put the new file over docs/sap.html", fixed = TRUE)
  # (two documents that give one file in ai/docs/)
  writeLines("# same", md <- file.path(out, "sap.md"))
  expect_error(docs_prepare(d, c(sap, md), overwrite = TRUE), "Two documents give the same file sap.md", fixed = TRUE)
})

test_that("6-2-3-4-4: a new version put over docs/sap.html: its text is made anew (the older text is replaced)", {
  d <- docs_study()
  out <- withr::local_tempdir()
  page(sap <- file.path(out, "sap.html"), "SAP v1")
  docs_prepare(d, sap)
  txt <- file.path(d, "ai", "docs", "sap.md")
  orig <- file.path(d, "docs", "sap.html")
  # (the text made some time ago, the original older still)
  Sys.setFileTime(txt, Sys.time() - 600)
  Sys.setFileTime(orig, Sys.time() - 1200)
  expect_length(.ai_docs_refresh(d), 0L)
  # (put over: the new file is newer than the text)
  page(orig, "SAP v2")
  expect_message(got <- .ai_docs_refresh(d), "docs/sap.html is newer than its text: ai/docs/sap.md was made again.", fixed = TRUE)
  expect_identical(got, "ai/docs/sap.md")
  expect_match(paste(readLines(txt, encoding = "UTF-8"), collapse = "\n"), "# SAP v2", fixed = TRUE)
  expect_length(.ai_docs_refresh(d), 0L)
  # (the send reads the new text)
  Sys.setFileTime(txt, Sys.time() - 600)
  page(orig, "SAP v3")
  expect_message(x <- .ai_api_docs(d), "was made again", fixed = TRUE)
  expect_match(paste(x$text, collapse = ""), "SAP v3", fixed = TRUE)
})

test_that("6-2-3-4-4: step 1 lists a study's documents of docs/, not its workbooks or define.xml; those of an earlier ai/docs/ too", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "docs"))
  dir.create(file.path(d, "ai", "docs"), recursive = TRUE)
  for (f in c("toc.xlsx", "shells.xlsx", "adam_spec.xlsx", "define.xml", "sap.docx", "notes.md", "x.zzz")) {
    writeLines("x", file.path(d, "docs", f))
  }
  writeLines("x", file.path(d, "ai", "docs", "older.pdf"))
  writeLines("x", file.path(d, "ai", "docs", "sap.md"))      # the text made of a document
  writeLines("x", file.path(d, "ai", "docs", "notes.md"))    # the copy of one in docs/
  expect_setequal(sub(paste0(normalizePath(d, "/"), "/"), "", .ai_docs_in_study(d), fixed = TRUE),
                  c("docs/sap.docx", "docs/notes.md", "ai/docs/older.pdf"))
})
