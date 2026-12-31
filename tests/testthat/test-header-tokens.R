# Every report's header defined once: the study's words are tokens set in
# the study tab, a report's own (label, title, analysis set) its tokens,
# from a TOC; programs/study_setup.R's page section writes the header once.

hdr_toc_file <- function(rows) {
  f <- tempfile(fileext = ".csv")
  writeLines(c("No.,Kind,Label,Title,Population", rows), f)
  f
}
hdr_toc_map <- c(output_id = "No.", type = "Kind", label = "Label",
                 title = "Title", population = "Population")

test_that("a study token is one row of the tokens sheet, set and cleared", {
  # (a token is the study's object's: a planner with its spec, not the bare view)
  x <- .spec_of_fields(new_planner(), list(study_id = "ABC-1"))
  expect_identical(study_token(x, "COMPANY"), NA_character_)
  x <- set_study_token(x, "COMPANY", "Acme")
  x <- set_study_token(x, "STUDY_ID", "ABC-1")
  expect_identical(study_token(x, "COMPANY"), "Acme")
  x <- set_study_token(x, "COMPANY", "Acme Pharma")
  expect_identical(sum(x$sheets$tokens$name == "COMPANY"), 1L)
  expect_identical(study_token(x, "COMPANY"), "Acme Pharma")
  x <- set_study_token(x, "COMPANY", "")
  expect_identical(study_token(x, "COMPANY"), NA_character_)
  expect_identical(study_token(x, "STUDY_ID"), "ABC-1")
})

test_that("a new study's header is the package's, its words tokens", {
  x <- .standard_planner("ABC-1")
  # (the sheets hold reports only, tflspec#1078: the header's lines are the
  # study's copy of its series' standard page, no study rows)
  expect_identical(nrow(sheet_rows(x, "header", NA)), 0L)
  # ({STUDY_ID} is tflspec's, from study.yml: no row of the tokens sheet)
  expect_identical(study_token(x, "STUDY_ID"), NA_character_)
  expect_identical(study_token(x, "ANALYSIS_TYPE"), "Final Analysis")
  expect_true(.uses_page_setup(x))
  # a study with no tokens of its own: its header in each program, and
  # study_setup.R sourced all the same (the study setup, #268)
  y <- with_plan(add_output(new_planner(), "T-1", type = "table"), "T-1")
  expect_true(.uses_page_setup(y))
  expect_true(grepl("source(\"programs/study_setup.R\")",
                    paste(program_code(y, "T-1"), collapse = "\n"), fixed = TRUE))
})

test_that("a new study's setup holds its header and tokens once; a report's program sources it", {
  # (slow: it writes a study folder)
  skip_on_cran()
  # (the header is the study's copy of its series' standard page,
  # tflspec#1078: a study made, with its folder and its copy -- a planner
  # with no spec writes its programs from the sheets, which hold no look)
  local_home()
  # (the test series' header says {COMPANY} and {STATUS}, which the test
  # home's standards give no value: the sample's, as study tokens)
  p <- .standard_planner("ABC-1")
  tk <- yaml::read_yaml(sample_tokens_file())$tokens
  for (k in names(tk)) p <- set_study_token(p, k, tk[[k]])
  st <- new_study("ABC-1", planner = p)
  x <- with_plan(add_output(st$planner, "T-14-1-1", type = "table"), "T-14-1-1")
  expect_true(.uses_page_setup(x))
  set <- paste(setup_code_of(x), collapse = "\n")
  expect_match(set, "rtfreporter.tokens", fixed = TRUE)
  expect_match(set, "ANALYSIS_TYPE = \"Final Analysis\"", fixed = TRUE)
  expect_match(set, "header_page_standard <- rtf_header(", fixed = TRUE)
  prog <- paste(program_code(x, "T-14-1-1"), collapse = "\n")
  expect_match(prog, "source(\"programs/study_setup.R\")", fixed = TRUE)
  expect_match(prog, "header = header_page_standard", fixed = TRUE)
  expect_match(prog, "OUTPUT_LABEL = \"Table 14.1.1\"", fixed = TRUE)
  expect_false(grepl("ABC-1", sub("^.*report_id <-", "", prog), fixed = TRUE))
})

test_that("a TOC gives a report its own tokens, not the title lines the header has", {
  x <- .standard_planner("ABC-1")
  sp <- tflspec::tfl_read_toc(hdr_toc_file(c(
    "T-14-1-1,Table,Table 14.1.1,Demographics,Safety Analysis Set",
    "T-14-2-1,Table,,Vital signs,")), map = hdr_toc_map)
  sp <- .toc_titles_in_header(x, sp)
  expect_identical(nrow(sp$titles[sp$titles$output_id %in% "T-14-1-1", ]), 0L)
  expect_identical(.toc_titles_in_header(x, sp), sp)   # once
  y <- toc_apply(x, sp, toc_changes(x, sp))
  tk <- sheet_rows(y, "tokens", "T-14-1-1")
  expect_identical(tk$value[match(c("OUTPUT_LABEL", "OUTPUT_TITLE", "OUTPUT_POPULATION"),
                                  tk$name)],
                   c("Table 14.1.1", "Demographics", "Safety Analysis Set"))
  expect_identical(nrow(sheet_rows(y, "titles", "T-14-1-1")), 0L)
  t2 <- sheet_rows(y, "tokens", "T-14-2-1")
  expect_identical(t2$name, "OUTPUT_TITLE")
  # again, the TOC changed: a value not edited here follows it, an edited one stays
  last <- toc_snapshot(sp, 0L)
  y$sheets$tokens$value[y$sheets$tokens$output_id %in% "T-14-2-1"] <- "Vital signs (edited)"
  sp2 <- .toc_titles_in_header(y, tflspec::tfl_read_toc(hdr_toc_file(c(
    "T-14-1-1,Table,Table 14.1.1,Demographics and baseline,Safety Analysis Set",
    "T-14-2-1,Table,,Vital signs by visit,")), map = hdr_toc_map))
  ch2 <- toc_changes(y, sp2, last)
  expect_identical(ch2$reports$status[ch2$reports$output_id == "T-14-1-1"], "changed")
  z <- toc_apply(y, sp2, ch2, last = last)
  v <- function(id, k) {
    d <- sheet_rows(z, "tokens", id)
    d$value[d$name == k]
  }
  expect_identical(v("T-14-1-1", "OUTPUT_TITLE"), "Demographics and baseline")
  expect_identical(v("T-14-2-1", "OUTPUT_TITLE"), "Vital signs (edited)")
  # the edited one is offered (edited here, and changed in the TOC); chosen,
  # the TOC's text
  ch <- toc_changes(y, sp2, last)
  expect_identical(ch$info$action[ch$info$output_id == "T-14-2-1" & ch$info$name == "OUTPUT_TITLE"],
                   "ask")
  z2 <- toc_apply(y, sp2, ch, last = last, use_toc = "T-14-2-1|info|OUTPUT_TITLE")
  d <- sheet_rows(z2, "tokens", "T-14-2-1")
  expect_identical(d$value[d$name == "OUTPUT_TITLE"], "Vital signs by visit")
})

test_that("2-1-1: a script's TOC import gives a report nothing its header or footer prints already, as the tab", {
  skip_on_cran()
  home <- local_home()
  x <- suppressMessages(sample_study_copy(home))$planner
  # (the sample's T-14-1-1: its title in the header, "SD = Standard Deviation." in its footer)
  f <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("No.,Kind,Title,Population,Footnotes",
               "T-14-1-1,Table,Demographic Characteristics,Safety Analysis Set,SD = Standard Deviation. | Source: ADSL"), f)
  sp <- tflspec::tfl_read_toc(f, map = c(output_id = "No.", type = "Kind", title = "Title",
                                         population = "Population", footnote = "Footnotes"))
  ch <- toc_changes(x, sp)
  expect_identical(ch$lines[c("sheet", "toc")], data.frame(sheet = "footnotes", toc = "Source: ADSL"))
  y <- toc_apply(x, sp, ch)
  expect_identical(nrow(sheet_rows(y, "titles", "T-14-1-1")), 0L)
  expect_identical(sheet_rows(y, "footnotes", "T-14-1-1")$left, "Source: ADSL")
  # the same TOC again: no change
  expect_identical(toc_changes(y, sp)$reports$status, "same")
})

test_that("a study whose header says no report tokens gets none from a TOC", {
  # (a study's header is its copy of its series' standard page, tflspec#1078
  # -- the test series' says {OUTPUT_TITLE}: a study whose copy says none)
  local_home()
  st <- new_study("HDR-0", planner = new_planner())
  pg <- .style_page_get(st$path, test_series, "page_standard")
  pg$header$first <- list(list(left = "{COMPANY}"), list(left = "Protocol: {STUDY_ID}"))
  .style_page_set(st$path, test_series, "page_standard", pg)
  x <- open_study("HDR-0")$planner
  sp <- tflspec::tfl_read_toc(hdr_toc_file(
    "T-1,Table,Table 1,Demographics,Safety Analysis Set"), map = hdr_toc_map)
  # its titles stay title lines, and no tokens rows are written
  expect_identical(.toc_titles_in_header(x, sp)$titles, sp$titles)
  y <- toc_apply(x, sp, toc_changes(x, sp))
  expect_identical(nrow(sheet_rows(y, "tokens", "T-1")), 0L)
  expect_identical(sheet_rows(y, "titles", "T-1")$center,
                   c("Demographics", "Safety Analysis Set"))
})

test_that("a TOC's label the report prints all the same (no value of its own) is no change", {
  x <- add_output(.standard_planner("ABC-1"), "T-14-1-1")
  # no label of its own: it prints the one made from its id
  printed <- .toc_printed(x)("T-14-1-1")[["OUTPUT_LABEL"]]
  expect_identical(printed, "Table 14.1.1")
  same <- .toc_titles_in_header(x, tflspec::tfl_read_toc(hdr_toc_file(
    "T-14-1-1,Table,Table 14.1.1,,"), map = hdr_toc_map))
  ch <- toc_changes(x, same)
  expect_false(any(ch$info$name == "OUTPUT_LABEL"))
  expect_identical(ch$reports$status, "same")
  # another label: added
  other <- .toc_titles_in_header(x, tflspec::tfl_read_toc(hdr_toc_file(
    "T-14-1-1,Table,Table 14.1.1a,,"), map = hdr_toc_map))
  ch2 <- toc_changes(x, other)
  expect_identical(ch2$info$action[ch2$info$name == "OUTPUT_LABEL"], "add")
  expect_identical(ch2$reports$status, "changed")
})
