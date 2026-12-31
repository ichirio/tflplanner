# The review of a study (#288 phase 1): tflspec's rules on the study's
# definition, the report list's and the study folder's own, the facts of
# the data kept in the store, the messages in the app's language.

skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

.rv_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy())
}

.has <- function(r, rule, output_id = NULL, sheet = NULL, row = NULL, field = NULL) {
  k <- r$rule == rule
  if (!is.null(output_id)) k <- k & (if (is.na(output_id)) is.na(r$output_id) else
    r$output_id %in% output_id)
  if (!is.null(sheet)) k <- k & r$sheet == sheet
  if (!is.null(row)) k <- k & r$row == row
  if (!is.null(field)) k <- k & r$field == field
  any(k)
}

test_that("the sample study has no error and nothing to set by hand", {
  skip_on_cran()
  s <- .rv_sample()
  r <- study_review(s, data = "read", lang = "en")
  expect_s3_class(r, "tfl_review")
  expect_false(any(r$level %in% c("error", "hand")),
               info = paste(r$rule, r$output_id, r$message, collapse = "\n"))
  # its checks, seen: the code list values no record has (T-14-1-5/6
  # count too since they read the enrolled set itself, not a data made by
  # code; their ETHNIC's UNKNOWN as T-14-1-1's).  No figure design is
  # reviewed (no F02 advice, no F05-F08 ARD pieces), and the figures with
  # analyses (F-14-2-3/4) are no tables (no T09)
  expect_identical(as.integer(table(r$rule)["C02"]), 14L)
  # (its figures of their own code follow the rules: no U row)
  expect_identical(sort(unique(r$rule)), "C02")
  # without the data: no data rule, and no row it would not have with them
  r0 <- study_review(s, data = "none", lang = "en")
  expect_identical(nrow(r0), 0L)
})

test_that("the AI review of a study gives the Check screen's rows, false ones left out of both (#1404)", {
  skip_on_cran()
  s <- .rv_sample()
  rules <- tflspec::tfl_review_rules()
  # (the U rules are the app's own look at a step's code)
  rules <- rules$rule[!rules$area %in% "program"]
  said <- function(r) sort(paste(r$rule, r$output_id, r$message)[r$rule %in% rules])
  both <- function() {
    list(check = said(study_review(open_study(s$path), data = "none", lang = "en")),
         ai = said(tfl_ai_review(s$path, write = FALSE)))
  }
  # nothing on the sample: no T09 / T10 of its figures and of the tables
  # whose cells are the series' style, no S01 of the app's own study keys
  expect_identical(both(), list(check = character(), ai = character()))
  # ... nor of the figures in the study's workbook reviewed alone
  book <- function() {
    f <- tempfile(fileext = ".xlsx")
    on.exit(unlink(f))
    b <- suppressMessages(tflspec::tfl_sheets_from_yaml(s$path, templates = "expand"))
    .ai_write_sheets(.ai_folder_sheets(b), f)
    r <- tfl_ai_review(f, write = FALSE)
    sort(paste(r$rule, r$output_id)[grepl("^F-", r$output_id) & r$rule %in% rules])
  }
  expect_identical(book(), character())
  # real faults, said by both: a label left over, a table without columns,
  # and a figure's own (a column named as the ARD's)
  edit <- function(id, from, to) {
    f <- file.path(tflspec::.outputs_dir(s$path), paste0(id, ".yml"))
    x <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
    expect_true(grepl(from, x, fixed = TRUE))
    writeLines(sub(from, to, x, fixed = TRUE), f, useBytes = TRUE)
  }
  edit("T-14-1-2", "        EOSSTT: Status", "        DCSREAS: Reason\n        EOSSTT: Status")
  edit("T-14-3-1", "      cols: TRT01A\n", "")
  edit("F-14-2-3", "\ntokens:\n", "\ndata:\n  - id: more\n    from: ADSL\n    derive: !r group1 = ARM\ntokens:\n")
  r <- both()
  expect_identical(r$ai, r$check)
  expect_identical(sub("^(\\S+ \\S+) .*$", "\\1", r$check), c("A15 F-14-2-3", "T02 T-14-1-2", "T09 T-14-3-1"))
  expect_identical(book(), "A15 F-14-2-3")
  # a table whose content is its own code has its columns there: no T09
  f <- file.path(tflspec::.outputs_dir(s$path), "T-14-3-1.yml")
  x <- readLines(f, encoding = "UTF-8")
  at <- c(which(x == "content:"), which(x == "tokens:"))
  code <- c("content: !r |-", "  content <- table_plan(normalize_ard(bign_drop(ard)), cols = \"TRT01A\")")
  writeLines(c(x[seq_len(at[1L] - 1L)], code, x[at[2L]:length(x)]), f, useBytes = TRUE)
  r <- both()
  expect_identical(r$ai, r$check)
  expect_identical(sub("^(\\S+ \\S+) .*$", "\\1", r$check), c("A15 F-14-2-3", "T02 T-14-1-2"))
  # the series' style without its cells: T10, of the tables alone
  f <- Sys.glob(file.path(s$path, "spec", "series", "*", "templates", "style_table.yml"))
  x <- readLines(f, encoding = "UTF-8")
  at <- grep("- id: cells", x, fixed = TRUE)
  expect_match(x[at + 1L], "plan_cells")
  writeLines(x[-c(at, at + 1L)], f, useBytes = TRUE)
  r <- both()
  expect_identical(r$ai, r$check)
  expect_true(any(grepl("^T10 T-14-1-2 ", r$check)))
  expect_false(any(grepl("^T[0-9]+ F-", r$check)))
})

test_that("P01, the deep check: each saved report read back as the programs read it", {
  s <- .rv_sample()
  expect_false(any(study_review(s, data = "none", ard = FALSE, deep = TRUE, lang = "en")$rule == "P01"))
  f <- file.path(tflspec::.outputs_dir(s$path), "T-14-1-1.yml")
  write(c("content:", "  - [unclosed"), f, append = TRUE)
  r <- study_review(s, data = "none", ard = FALSE, deep = TRUE, lang = "en")
  expect_true(.has(r, "P01", "T-14-1-1"))
  expect_false(any(r$rule == "P01" & r$output_id %in% setdiff(output_ids(s$planner), "T-14-1-1")))
})

test_that("P01 resolves each report against the study, reads the folders too and says an id given twice", {
  s <- .rv_sample()
  out <- tflspec::.outputs_dir(s$path)
  # a report in a folder of its own, under another file name: the same id twice
  dir.create(file.path(out, "more"))
  file.copy(file.path(out, "T-14-1-1.yml"), file.path(out, "more", "copy.yml"))
  r <- .rule_p01(s$path)
  expect_identical(r$output_id, "T-14-1-1")
  expect_match(r$message, "more than one file")
  unlink(file.path(out, "more"), recursive = TRUE)
  # what the resolution refuses is a row a report, with what it said
  local_mocked_bindings(tfl_resolve_output = function(output, study, ...) stop("resolve says no"),
                        .package = "tflspec")
  r <- .rule_p01(s$path)
  expect_setequal(r$output_id, output_ids(s$planner))
  expect_true(all(grepl("resolve says no", r$message, fixed = TRUE)))
})

test_that("the report list's rules (R01-R08) and the analyses' (A11-A13)", {
  local_home()
  p <- add_output(new_planner(), "T1", type = "table", description = "one")
  p <- add_output(p, "T2", type = "table")
  p <- add_output(p, "L1", type = "listing", description = "a listing")
  p <- add_output(p, "F1", type = "figure", description = "a figure")
  p <- set_ard_rows(p, "datasets", "", data.frame(dataset = "ADSL", path = "data/adam/adsl.rds"))
  p <- set_ard_rows(p, "populations", "", data.frame(
    population_id = c("SAF", "ENR"), dataset = "ADSL",
    where = c("SAFFL == \"Y\"", "ENRLFL == \"Y\"")))
  p <- set_ard_rows(p, "analyses", "", data.frame(
    output_id = "T1", analysis_id = c("AGE", "SEX"), method = "continuous", dataset = "ADSL",
    population_id = c("SAF", "ENR"), by = "TRT01A", variables = "AGE"))
  # a row of a report the list does not have: no writer makes one (an older
  # study's rows), so it is put into the rows as such a study holds it
  old <- p$ard$analyses[1L, ]
  old$output_id <- "T9"
  old$analysis_id <- "X"
  p$ard$analyses <- rbind(p$ard$analyses, old)
  p <- .set_toc_key(p, "datasets", list(T1 = "ADSL | ADXX"))
  p <- .pgs_set_token(p, "T1", "OUTPUT_TITLE", "Age")
  p <- .set_toc_key(p, "population", list(T1 = "SAF", T2 = "FAS"))
  r <- review_problems(p, lang = "en")
  # T2: no title, no analyses, its analysis set unknown
  expect_true(.has(r, "R01", "T2", "titles"))
  expect_false(.has(r, "R01", "T1"))
  expect_true(.has(r, "R05", "T2", "_tflplanner", "T2", "population"))
  expect_true(.has(r, "R06", "T2", "analyses"))
  # a listing with no columns, a figure with no design
  expect_true(.has(r, "R06", "L1", "listing_cols"))
  expect_true(.has(r, "R06", "F1", "design"))
  # a dataset the list names that the catalog does not have
  expect_true(.has(r, "R08", "T1", "_tflplanner", "T1", "datasets"))
  expect_match(r$message[r$rule == "R08"], "ADXX", fixed = TRUE)
  # analyses of a report the list does not have; another analysis set
  expect_true(.has(r, "A11", "T9", "analyses", "X"))
  expect_true(.has(r, "A12", "T1", "analyses", "SEX", "population_id"))
  # R04: a table with no analysis set and analyses that name none
  p2 <- p
  p2 <- .set_toc_key(p2, "population", list(T1 = NULL))
  a <- ard_rows(p2, "analyses", "T1")
  a$population_id <- NA
  p2 <- set_ard_rows(p2, "analyses", "T1", a)
  expect_true(.has(review_problems(p2, lang = "en"), "R04", "T1"))
  # ... unless its analyses are its own code (it reads what it needs)
  a <- ard_rows(p2, "analyses", "T1")
  a$method <- "custom"
  a$code <- "x"
  p2 <- set_ard_rows(p2, "analyses", "T1", a)
  expect_false(.has(review_problems(p2, lang = "en"), "R04", "T1"))
  # R02 / R07: an id twice; two reports writing one file
  p3 <- p
  p3$outputs <- rbind(p3$outputs, p3$outputs[p3$outputs$output_id == "T1", ])
  expect_true(.has(review_problems(p3, lang = "en"), "R02", "T1"))
  p4 <- .set_toc_key(p, "file", list(T2 = "T1.rtf"))
  expect_true(.has(review_problems(p4, lang = "en"), "R07", "T2", "report", "T2", "file"))
  # output_id narrows
  expect_true(all(review_problems(p, output_id = "T2", lang = "en")$output_id == "T2"))
})

test_that("a dataset with no file: once for the study and under each report reading it", {
  skip_on_cran()
  s <- .rv_sample()
  file.remove(file.path(s$path, "data", "adam", "adae.rds"))
  r <- study_review(s, data = "none", lang = "en")
  expect_true(.has(r, "D01", NA, "datasets", "ADAE", "path"))
  expect_true(.has(r, "D01", "T-14-3-1", "datasets", "ADAE"))
  expect_true(.has(r, "D01", "L-16-2-7", "datasets", "ADAE"))
  expect_false(.has(r, "D01", "T-14-1-1"))
  expect_identical(unique(r$level[r$rule == "D01"]), "error")
})

test_that("a dataset whose file is there with another extension: no D01 (1-10-4)", {
  skip_on_cran()
  s <- .rv_sample()
  ad <- file.path(s$path, "data", "adam")
  file.rename(file.path(ad, "adae.rds"), file.path(ad, "adae.xpt"))
  d <- s$planner$ard$datasets
  d$path[d$dataset == "ADAE"] <- "data/adam/adae.sas7bdat"
  s$planner <- set_ard_rows(s$planner, "datasets", "", d)
  r <- study_review(s, data = "none", lang = "en")
  expect_false(any(r$rule == "D01"))
})

test_that("the data rules on the sample: a misspelt column, a value the code list lacks", {
  skip_on_cran()
  s <- .rv_sample()
  a <- s$planner$ard$analyses
  a$by[a$output_id == "T-14-1-1" & a$analysis_id == "CONT"] <- "TRT01X"
  s$planner <- set_ard_rows(s$planner, "analyses", "", a)
  cl <- sheet_rows(s$planner, "codelists", "T-14-1-1")
  s$planner <- .spec_put_codelists(s$planner, "T-14-1-1",
                            cl[!(cl$variable %in% "SEX" & cl$value %in% "M"), , drop = FALSE])
  r <- study_review(s, data = "read", lang = "en")
  expect_true(.has(r, "A01", "T-14-1-1", "analyses", "CONT", "by"))
  expect_true(.has(r, "C03", "T-14-1-1", "codelists", "SEX", "value"))
  expect_identical(r$level[r$rule == "C03"][1L], "error")
  expect_match(r$hint[r$rule == "C03"][1L], "program will stop", fixed = TRUE)
})

test_that("the facts are kept: read once, a changed file or condition read again alone", {
  skip_on_cran()
  s <- .rv_sample()
  # cached, nothing kept yet: no file read, each dataset not reviewed yet
  local({
    local_mocked_bindings(read_data_head = function(...) stop("read"))
    r <- study_review(s, data = "cached", lang = "en")
    expect_setequal(r$row[r$rule == "D02"], c("ADSL", "ADAE", "ADVS", "ADTTE"))
    expect_false(.has(r, "F03"))
    expect_identical(nrow(study_review(s, data = "none", lang = "en")[0, ]), 0L)
  })
  f1 <- review_facts(s)
  expect_s3_class(f1, "tfl_data_facts")
  expect_setequal(names(f1$datasets), c("ADSL", "ADAE", "ADVS", "ADTTE"))
  expect_identical(attr(f1, "not_read"), character())
  # the second time: no file read
  read <- character()
  real <- read_data_head
  local_mocked_bindings(read_data_head = function(path, ...) {
    read <<- c(read, basename(path))
    real(path, ...)
  })
  f2 <- review_facts(s)
  expect_identical(read, character())
  expect_identical(f2$datasets, f1$datasets)
  # a file changed: that dataset again (and the analysis set's, for its
  # subjects), the others not
  advs <- file.path(s$path, "data", "adam", "advs.rds")
  d <- readRDS(advs)
  saveRDS(d[-1L, ], advs)
  review_facts(s)
  expect_true("advs.rds" %in% read)
  expect_false(any(c("adae.rds", "adtte.rds") %in% read))
  # a new condition on ADAE: ADAE again, not ADVS
  read <- character()
  ad <- s$planner$ard$analysis_data
  ad$where[ad$output_id %in% "T-14-3-1" & ad$data_id %in% "adae_saf"] <- "TRTEMFL == \"Y\" & AESER == \"Y\""
  s$planner <- set_ard_rows(s$planner, "analysis_data", "", ad)
  review_facts(s)
  expect_true("adae.rds" %in% read)
  expect_false(any(c("advs.rds", "adtte.rds") %in% read))
  # refresh: everything again
  read <- character()
  review_facts(s, refresh = TRUE)
  expect_true(all(c("adsl.rds", "adae.rds", "advs.rds", "adtte.rds") %in% read))
})

test_that("each rule has its words in Japanese, with as many values", {
  skip_on_cran()
  cat <- .review_catalog()
  d <- .strings()
  n_args <- function(x) lengths(regmatches(x, gregexpr("%([0-9]+[$])?s", x)))
  for (k in c(cat$message, cat$hint[nzchar(cat$hint)])) {
    i <- match(k, d$en)
    expect_false(is.na(i), info = k)
    if (!is.na(i)) expect_identical(n_args(d$ja[i]), n_args(k), info = k)
  }
  # a message in Japanese, its English kept
  p <- add_output(new_planner(), "T2", type = "table")
  r <- review_problems(p, lang = "ja")
  i <- which(r$rule == "R01")
  expect_match(r$message[i], "T2 にタイトルがありません", fixed = TRUE)
  expect_identical(r$message_en[i], "T2 has no title.")
  expect_match(r$hint[i], "タイトル", fixed = TRUE)
})

test_that("a study of 200 reports is reviewed without its data in a few seconds", {
  skip_on_cran()
  home <- withr_tempdir()
  old <- options(tflplanner.home = home)
  on.exit(options(old), add = TRUE)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "ws")))
  s <- .make_big_study(200L, root = file.path(home, "ws"), home = home)
  t0 <- Sys.time()
  r <- study_review(s, data = "none", ard = FALSE, lang = "en")
  dt <- as.numeric(Sys.time() - t0, units = "secs")
  expect_s3_class(r, "tfl_review")
  # (not timed on CI's macOS runners: slower and they vary, 9.9 s seen on 2026-11-16)
  if (!(identical(Sys.info()[["sysname"]], "Darwin") && nzchar(Sys.getenv("CI")))) {
    # CI's ubuntu runners vary: 8.02, 8.53 and 8.77 s seen on 2026-11-24 (the
    # old bound was 8 s); 20 s still catches a real slowdown.
    expect_lt(dt, if (nzchar(Sys.getenv("CI"))) 20 else 8)
  }
})

test_that("the review takes rows with a column more or less than its own", {
  a <- .rv_row("R01", "T1", args = "T1")
  b <- .rv_row("R02", "T2", args = "T2")
  b$extra <- "more"
  r <- .review_bind(list(a, b))
  expect_identical(nrow(r), 2L)
  expect_true("extra" %in% names(r))
  expect_true(is.na(r$extra[r$rule == "R01"]))
  expect_identical(r$extra[r$rule == "R02"], "more")
})

test_that("every sentence a review row can carry beyond its rule's has its Japanese", {
  skip_if_not("tfl_review_templates" %in% getNamespaceExports("tflspec"))
  tp <- tflspec::tfl_review_templates()
  ja <- vapply(tp$template, tr, "", lang = "ja")
  expect_identical(tp$template[ja == tp$template], character(0))
  # each one's values go in: as many as the English takes
  for (i in seq_len(nrow(tp))) {
    n <- lengths(regmatches(tp$template[i], gregexpr("%s", tp$template[i], fixed = TRUE)))
    a <- paste0("v", seq_len(n))
    m <- do.call(sprintf, c(list(ja[[i]]), as.list(a)))
    expect_true(all(vapply(a, grepl, NA, x = m, fixed = TRUE)), info = tp$template[i])
  }
  # and the app's own (the figure's ARD source, F04)
  own <- c("%s is not a table of the study",
           "%s is not a table of the study (deleted, or renamed by hand)")
  expect_false(any(vapply(own, tr, "", lang = "ja") == own))
})

test_that("a row's own sentence is translated and filled with its values", {
  r <- .rv_row("F04", "F-1", "report", "", "ard_source", args = "T-1",
               template = "%s is not a table of the study (deleted, or renamed by hand)")
  expect_identical(r$message, "T-1 is not a table of the study (deleted, or renamed by hand)")
  j <- .review_language(.review_bind(list(r)), "ja")
  expect_match(j$message, "^T-1 \u306f\u8a66\u9a13\u306e Table")
  expect_identical(j$message_en, r$message)
  # a row without the column (tflspec before 0.0.24.9078): the rule's
  r$template <- NULL
  expect_identical(.review_language(.review_bind(list(r)), "ja")$message, r$message)
})

test_that("P02: a program calling a function tflspec no longer has", {
  skip_if_not("P02" %in% .review_catalog()$rule)
  root <- withr_tempdir()
  dir.create(file.path(root, "programs", "ard"), recursive = TRUE)
  dir.create(file.path(root, "programs", ".edited"))
  put <- function(f, ...) writeLines(c(...), file.path(root, "programs", f))
  put("study_helpers.R", "set_levels <- function(x, ...) x")
  put("study_setup.R", "library(dplyr)", "source(\"programs/study_helpers.R\")")
  # generated now: the setup sources the helpers -- nothing to say
  put("ard/T-1.R", "source(\"programs/study_setup.R\")", "library(tflspec)", "d <- set_levels(d)")
  # tflspec:: stops whatever is sourced
  put("ard/T-2.R", "source(\"programs/study_setup.R\")", "tflspec::save_ard(ard, \"T-2\")")
  # an old program: tflspec attached, no helpers
  put("old.R", "library(tflspec)", "d <- set_levels(d)", "fmt_ard(a)")
  # attached, no helpers, but sourced by another: to check
  put("part.R", "library(\"tflspec\")", "keep_stats(a)")
  put("run.R", "source(\"programs/part.R\")")
  # its own function, and copies in .edited: not looked at
  put("own.R", "library(tflspec)", "tag_ard <- function(x) x", "tag_ard(1)")
  put(".edited/T-1.R", "library(tflspec)", "set_levels(d)")
  p <- new_planner()
  p <- add_output(p, "T-2", type = "table")
  r <- .rule_p02(list(path = root, planner = p))
  expect_setequal(r$row, c("programs/ard/T-2.R", "programs/old.R", "programs/part.R"))
  expect_identical(r$output_id[r$row == "programs/ard/T-2.R"], "T-2")
  expect_true(is.na(r$output_id[r$row == "programs/old.R"]))
  expect_identical(r$level[match(c("programs/ard/T-2.R", "programs/old.R", "programs/part.R"), r$row)],
                   c("error", "error", "check"))
  expect_identical(r$message[r$row == "programs/old.R"],
                   "programs/old.R calls set_levels(), fmt_ard(), which tflspec no longer has.")
  expect_identical(r$area, rep("program", 3L))
  j <- .review_language(r, "ja")
  expect_false(any(j$message == j$message_en))
  # a file that does not parse is passed over
  put("broken.R", "library(tflspec)", "set_levels(")
  expect_false("programs/broken.R" %in% .rule_p02(list(path = root, planner = p))$row)
})

test_that("R01: a study header that prints the report's title ({OUTPUT_TITLE}) gives it one (#1186)", {
  local_home()
  p <- add_output(new_planner(), "T1", type = "table", description = "one")
  p <- add_output(p, "T2", type = "table", description = "two")
  p <- .pgs_set_line(p, NA, "header", "1", center = "{OUTPUT_TITLE}")
  p <- .pgs_set_token(p, "T1", "OUTPUT_TITLE", "Age")
  testthat::local_mocked_bindings(tfl_report_tokens = function(spec, output_id, ...) {
    c(OUTPUT_LABEL = paste("Table", output_id), OUTPUT_TITLE = if (output_id == "T1") "Age" else "")
  }, .package = "tflspec")
  r <- review_problems(p, lang = "en")
  # T1 has a title the header prints; T2's is empty: still none
  expect_false(.has(r, "R01", "T1"))
  expect_true(.has(r, "R01", "T2", "titles"))
  rd <- .title_token_reader(p)
  expect_true(rd("T1"))
  expect_false(rd("T2"))
  # (a study header without {OUTPUT_TITLE}: no report's tokens read at all)
  p2 <- .pgs_set_line(p, NA, "header", "1", center = "{STUDY_ID}")
  testthat::local_mocked_bindings(tfl_report_tokens = function(...) stop("read"), .package = "tflspec")
  expect_false(.title_token_reader(p2)("T1"))
})

test_that("R01: a report whose page prints its title has one; without a label it has none", {
  local_home()
  # the sample study: every report is its template's, the page the series'
  p <- suppressMessages(sample_study_copy())$planner
  expect_false("R01" %in% review_problems(p, lang = "en")$rule)
  # one that loses its label (and no title token) prints its template's: no title
  id <- names(p$spec$outputs)[1L]
  p$spec$outputs[[id]]$label <- NULL
  tok <- p$sheets$tokens
  p$sheets$tokens <- tok[!(tok$output_id %in% id & tok$name == "OUTPUT_TITLE"), ]
  p$spec$outputs[[id]]$tokens$OUTPUT_TITLE <- NULL
  p$outputs$description[p$outputs$output_id == id] <- NA
  r <- review_problems(p, lang = "en")
  expect_identical(r$output_id[r$rule == "R01"], id)
  # reports with no template, one with no label
  p <- add_output(new_planner(), "T1", type = "table", description = "one")
  p <- add_output(p, "T2", type = "table")
  suppressMessages(new_study("RT", planner = p))
  r <- review_problems(open_study("RT")$planner, lang = "en")
  expect_identical(r$output_id[r$rule == "R01"], "T2")
})
