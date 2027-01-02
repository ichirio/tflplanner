# The study's setup (#268, #910): three files -- programs/company_setup.R
# (the company's, copied), programs/study_setup.R (generated on every save;
# it runs the other two, the company's first and the user's last, once per
# program) and programs/study_user.R (the user's) -- and study_setup.R
# sourced by every ARD and report program and by fig_setup.R (tflspec#1038:
# its sections common, ARD and page).  A study made
# before has one study_setup.R of three marked parts: its first save splits
# it.

# (slow: its tests write study folders or start the app -- run on CI
# and locally with NOT_CRAN=true, not in CRAN's check)
skip_on_cran()

setup_planner <- function() {
  p <- add_output(new_planner(), "DM")
  p <- set_ard_rows(p, "datasets", "", data.frame(dataset = "ADSL", path = "data/adam/adsl.rds"))
  p <- set_ard_rows(p, "populations", "", data.frame(population_id = "SAF", dataset = "ADSL",
                                  where = "SAFFL == \"Y\""))
  p <- set_ard_rows(p, "analyses", "", data.frame(
    output_id = c("DM", "DM"), analysis_id = c("BIGN", "AGE"),
    method = c("categorical", "continuous"), population_id = "SAF",
    by = c(NA, "TRT01A"), variables = c("TRT01A", "AGE")))
  p
}

setup_file <- function(s) file.path(s$path, "programs", "study_setup.R")
company_file <- function(s) file.path(s$path, "programs", "company_setup.R")
user_file <- function(s) file.path(s$path, "programs", "study_user.R")
bytes <- function(f) readBin(f, "raw", file.size(f))
setup_bytes <- function(s) {
  f <- setup_file(s)
  readBin(f, "raw", file.size(f))
}
# the text of one part (1 standard, 2 study, 3 user), its marker included
setup_part <- function(s, k) {
  p <- .split_study_setup(.read_bytes(setup_file(s)))
  p[[k]]
}
# The study's data, where the setup reads it (with tflspec#794 its part 2
# loads the catalog's datasets as it runs): a small file for each
# readRDS(file.path(path_<folder>, "<name>.rds")) line, in its folder
give_data <- function(s) {
  txt <- readLines(setup_file(s), warn = FALSE)
  m <- regmatches(txt, regexec("readRDS[(]file.path[(]path_([a-z_]+), \"([^\"]+)\"[)][)]",
                               txt))
  for (x in Filter(length, m)) {
    d <- file.path(s$path, study_layout()[[x[2L]]])
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    saveRDS(data.frame(USUBJID = "01", TRT01A = "A"), file.path(d, x[3L]))
  }
  invisible(s)
}
add_to_part3 <- function(s, lines) {
  cat(paste0(lines, "\n", collapse = ""), file = user_file(s), append = TRUE)
}
# A study_setup.R in the form before #910, its three parts as given: part 2
# a tflplanner part with its checksum (of `code`), `edit` a line put in
# after the checksum was taken
old_setup <- function(s, part1, code, part3, edit = NULL, extra = NULL) {
  p2 <- c(.setup_marker_study, paste("#  Checksum   :", .body_hash(code)), code, edit)
  txt <- paste0(paste(c(.setup_marker_standard(as.Date("2026-10-08")), part1, p2,
                        .setup_marker_user, part3, extra), collapse = "\n"), "\n")
  unlink(c(company_file(s), user_file(s)))
  writeBin(charToRaw(enc2utf8(txt)), setup_file(s))
  txt
}

# The setup program `f` run in `env` from the study's folder, as a program runs it; the
# options it sets are put back as the test (`frame`) ends
source_setup <- function(s, env, f, frame = parent.frame()) {
  opts <- options()
  withr::defer(.restore_options(opts), envir = frame)
  withr::with_dir(s$path, sys.source(f, envir = env, toplevel.env = env))
}

test_that("a new study gets its three setup files; study_setup.R is generated", {
  local_home()
  s <- new_study("ABC-101", title = "A phase 2 study", phase = "2")
  f <- setup_file(s)
  expect_true(all(file.exists(c(company_file(s), f, user_file(s)))))
  # the company's: the standard's library() lines, under a line saying when
  co <- readLines(company_file(s))
  expect_match(co[1L], "^# The company's code [(]programs/company_setup.R[)]")
  expect_match(co[2L], paste0("series tflspec_v1[)] on ", format(Sys.Date())))
  expect_true(all(c("library(cards)", "library(dplyr)", "library(rtfreporter)") %in% co))
  # the user's: comments only
  expect_true(all(grepl("^#|^$", readLines(user_file(s)))))
  # the generated one: a banner, its checksum, the layout and the study
  txt <- readLines(f)
  # (no part markers of before; its sections' heads are tflspec#1038's)
  expect_false(any(grepl("^# ==== (tflplanner|your study)", txt)))
  expect_true(any(grepl("^#  Generated  : tflplanner ", txt)))
  expect_true(any(grepl("^#  Checksum   : [0-9a-f]{32}$", txt)))
  expect_false("library(tflspec)" %in% c(co, txt))
  lay <- study_layout()
  for (k in names(lay)) {
    # the data folders are read through the data root, the others stay relative
    want <- if (k %in% c("adam", "sdtm", "other"))
      sprintf("^path_%s +<- file[.]path[(][.]tfl_data_root, \"%s\"[)]$", k, lay[[k]]) else
      sprintf("^path_%s +<- \"%s\"$", k, lay[[k]])
    expect_true(any(grepl(want, txt)), label = k)
  }
  expect_true(any(grepl("^[.]tfl_data_root <- if [(]file.exists[(]\"run_paths.R\"[)][)]", txt)))
  expect_true(any(grepl("^study_id +<- \"ABC-101\"$", txt)))
  expect_true(any(grepl("^study_title +<- \"A phase 2 study\"$", txt)))
  expect_true(any(grepl("^study_phase +<- \"2\"$", txt)))
  expect_true(any(grepl("^study_compound +<- NA_character_$", txt)))
  # the company's runs before the study's lines, the user's after them
  co_at <- grep("source(.tfl_free[[\"company\"]]", txt, fixed = TRUE)
  us_at <- grep("source(.tfl_free[[\"user\"]]", txt, fixed = TRUE)
  id_at <- grep("^study_id ", txt)
  expect_true(co_at < id_at && id_at < us_at)
  # it runs, and defines them
  give_data(s)
  e <- new.env()
  source_setup(s, e, f)
  expect_identical(e$path_adam, file.path(".", "data/adam"))
  expect_identical(e$study_id, "ABC-101")
  expect_identical(e$study_title, "A phase 2 study")
  expect_true(is.na(e$study_compound))
  # saved again unchanged: not written; the free files never are
  s2 <- save_study(s)
  expect_identical(s2$files$status[s2$files$file == f], "unchanged")
  expect_false(any(s2$files$file %in% c(company_file(s), user_file(s))))
})

test_that("the company's code and the user's run once per program run", {
  local_home()
  s <- new_study("ABC-110")
  f <- setup_file(s)
  count <- function(v) sprintf("%s <- if (exists(\"%s\", inherits = FALSE)) %s + 1 else 1", v, v, v)
  # the company's sees nothing of the study yet, and its path_adam is
  # overwritten; the user's study_title wins
  writeLines(c(count("n_company"), "saw_id <- exists(\"study_id\", inherits = FALSE)",
               "path_adam <- \"mine\""), company_file(s))
  writeLines(c(count("n_user"), "study_title <- \"mine\""), user_file(s))
  give_data(s)
  e <- new.env()
  frame <- environment()
  src <- function() source_setup(s, e, f, frame)
  # a program's run starts as a program starts (the lines after its
  # study.yml check) and ends as it ends (a report program's)
  prog <- .program_code(add_output(new_planner(), "T-1"), "T-1")
  run_start <- prog[startsWith(prog, "options(tflplanner.run = basename(")]
  run_end <- prog[prog == "options(tflplanner.run = NULL)"]
  expect_length(run_start, 1L)
  expect_length(run_end, 1L)
  withr::defer(options(tflplanner.run = NULL))
  run <- function() eval(parse(text = run_start), e)
  run()
  src()
  expect_identical(c(e$n_company, e$n_user), c(1, 1))
  expect_false(e$saw_id)
  expect_identical(e$path_adam, file.path(".", "data/adam"))
  expect_identical(e$study_title, "mine")
  # sourced again in the same run (a figure report): not again, and what
  # the user's set stays
  src()
  expect_identical(c(e$n_company, e$n_user), c(1, 1))
  expect_identical(e$study_title, "mine")
  # the same program run again in the same R: again, once
  run()
  src()
  src()
  expect_identical(c(e$n_company, e$n_user), c(2, 2))
  # by hand
  rm(".tfl_free_ran", envir = e)
  src()
  expect_identical(c(e$n_company, e$n_user), c(3, 3))
  # sourced without a program's run (it ended): each time
  eval(parse(text = run_end), e)
  expect_null(getOption("tflplanner.run"))
  e2 <- new.env()
  source_setup(s, e2, f)
  source_setup(s, e2, f)
  expect_identical(c(e2$n_company, e2$n_user), c(2, 2))
})

test_that("saving writes study_setup.R again and never the company's or the user's file", {
  local_home()
  s <- new_study("ABC-102", title = "First")
  f <- setup_file(s)
  # the user's own lines, with odd spacing, a non-ASCII character and a CRLF line
  own <- paste0("options(digits = 4)\n  # indented  \nmy_label <- \"caf\u00e9\"\n",
                "my_fun <- function(x) {\r\n  x + 1\n}\n\n  \n")
  writeBin(charToRaw(enc2utf8(paste0("library(cards)\n", own))), company_file(s))
  writeBin(charToRaw(enc2utf8(own)), user_file(s))
  co <- bytes(company_file(s))
  us <- bytes(user_file(s))
  s$meta$title <- "Second"
  s$meta$compound <- "XY-1"
  s <- save_study(s)
  expect_identical(s$files$status[s$files$file == f], "written")
  expect_identical(bytes(company_file(s)), co)
  expect_identical(bytes(user_file(s)), us)
  txt <- readLines(f)
  expect_true("study_title       <- \"Second\"" %in% txt)
  expect_true("study_compound    <- \"XY-1\"" %in% txt)
  expect_false(dir.exists(file.path(s$path, "programs", ".edited")))
  give_data(s)
  e <- new.env()
  source_setup(s, e, f)
  expect_identical(e$my_fun(1), 2)
  expect_identical(e$study_title, "Second")
})

test_that("a hand edit of study_setup.R is backed up to programs/.edited/ and undone", {
  local_home()
  s <- new_study("ABC-103")
  f <- setup_file(s)
  txt <- readLines(f)
  txt <- sub("^path_adam( +)<- .*$", "path_adam\\1<- \"elsewhere\"", txt)
  writeLines(txt, f)
  edited <- readLines(f)
  s <- save_study(s)
  expect_identical(s$files$status[s$files$file == f], "rewritten")
  bak <- list.files(file.path(s$path, "programs", ".edited"),
                    "^study_setup_.*[.]R$", full.names = TRUE)
  expect_length(bak, 1L)
  expect_identical(readLines(bak), edited)
  expect_true(any(grepl("^path_adam +<- file[.]path[(][.]tfl_data_root, \"data/adam\"[)]$",
                        readLines(f))))
})

test_that("an old study_setup.R is split byte for byte, once", {
  local_home()
  s <- new_study("ABC-111")
  f <- setup_file(s)
  part1 <- c("library(cards)", "options(digits = 4)\r", "# caf\u00e9")
  part3 <- c("my_fun <- function(x) x + 1", "", "  ")
  txt <- old_setup(s, part1, c("# the study, then", "x_old <- 1"), part3)
  lines <- strsplit(txt, "(?<=\n)", perl = TRUE)[[1L]]
  m2 <- grep(.setup_marker[["study"]], lines)
  m3 <- grep(.setup_marker[["user"]], lines)
  want1 <- paste(lines[seq_len(m2 - 1L)], collapse = "")
  want3 <- paste(lines[seq(m3, length(lines))], collapse = "")
  s <- save_study(s)
  expect_identical(s$files$status[match(c(company_file(s), user_file(s), f), s$files$file)],
                   rep("split", 3L))
  expect_null(s$setup_note)
  expect_identical(bytes(company_file(s)), charToRaw(enc2utf8(want1)))
  expect_identical(bytes(user_file(s)), charToRaw(enc2utf8(want3)))
  now <- readLines(f)
  expect_false(any(grepl("^# ==== (tflplanner|your study)", now)))
  expect_true(any(grepl("^#  Generated  :", now)))
  # the old one kept
  expect_length(list.files(file.path(s$path, "programs", ".edited"), "^study_setup_"), 1L)
  # it runs: the user's function there
  give_data(s)
  e <- new.env()
  source_setup(s, e, f)
  expect_identical(e$my_fun(1), 2)
  # saved again: nothing split, nothing written
  s <- save_study(s)
  expect_false(any(s$files$status == "split"))
  expect_identical(s$files$status[s$files$file == f], "unchanged")
})

test_that("an old study_setup.R that cannot be split is kept as it was, and says why", {
  local_home()
  s <- new_study("ABC-112")
  f <- setup_file(s)
  code <- c("# the study", "x_old <- 1")
  kept <- function(txt, why) {
    s2 <- save_study(s)
    expect_identical(s2$files$status[s2$files$file == f], "kept")
    expect_identical(s2$setup_note, why)
    expect_identical(bytes(f), charToRaw(enc2utf8(txt)))
    s2
  }
  # its tflplanner part edited by hand
  txt <- old_setup(s, "library(cards)", code, "mine <- 1", edit = "x_old <- 2")
  kept(txt, "its tflplanner part was edited by hand")
  expect_false(any(file.exists(c(company_file(s), user_file(s)))))
  expect_true(length(list.files(file.path(s$path, "programs", ".edited"), "^study_setup_")) >= 1L)
  # saved again: no second copy of the same file
  n_bak <- length(list.files(file.path(s$path, "programs", ".edited"), "^study_setup_"))
  kept(txt, "its tflplanner part was edited by hand")
  expect_length(list.files(file.path(s$path, "programs", ".edited"), "^study_setup_"), n_bak)
  # a marker line repeated
  txt <- old_setup(s, "library(cards)", code, "mine <- 1", extra = .setup_marker_user)
  kept(txt, "its marker lines are missing, repeated or out of order")
  # its tflplanner part's marker gone: kept, not written over
  txt <- old_setup(s, "library(cards)", code, "mine <- 1")
  txt <- sub(paste0(.setup_marker_study, "\n"), "", txt, fixed = TRUE)
  writeBin(charToRaw(enc2utf8(txt)), f)
  kept(txt, "its marker lines are missing, repeated or out of order")
  expect_false(any(file.exists(c(company_file(s), user_file(s)))))
  # study_user.R there already, with other content
  txt <- old_setup(s, "library(cards)", code, "mine <- 1")
  writeLines("theirs <- 1", user_file(s))
  kept(txt, "company_setup.R or study_user.R is there already, with other content")
  expect_identical(readLines(user_file(s)), "theirs <- 1")
  # the old file is still read as the study's setup, and it alone
  expect_true("cards" %in% .study_setup_packages(s$path))
  expect_identical(unname(.study_setup_run(s$path)), f)
  # the fingerprint is every file that is there, as a program records it
  expect_identical(unname(.study_setup_present(s$path)), c(f, user_file(s)))
  # (record_report()'s line that works it out, as study_setup.R has it)
  code <- setup_code_of(s$planner)
  # (after the folders' names it reads, as study_setup.R sets them)
  paths <- new.env()
  eval(parse(text = grep('^path_[a-z_]+ *<- "[^"]*"$', code, value = TRUE)), envir = paths)
  rec <- withr::with_dir(s$path, eval(parse(text = sub("^  setup <- ", "",
    grep("^  setup <- ", code, value = TRUE))), envir = paths))
  # (the line written now also counts the series' R files after the setup
  # files; the old file kept sources none, so its own count is the files')
  n <- length(.study_setup_present(s$path))
  parts <- strsplit(sub("[|]$", "", rec), "+", fixed = TRUE)[[1L]]
  expect_identical(paste0(paste(parts[seq_len(n)], collapse = "+"), "|"),
                   .report_setup_hash(s$path))
})

test_that("every program and fig_setup.R source study_setup.R; programs no library()", {
  local_home()
  s <- new_study("ABC-104", planner = setup_planner())
  src <- "source(\"programs/study_setup.R\")"
  first_code <- function(f) {
    x <- readLines(f)
    x[!grepl("^\\s*(#|$)", x)][1L]
  }
  expect_identical(first_code(file.path(s$path, "programs/tfl/fig_setup.R")), src)
  # (no ARD or report setup of their own: study_setup.R's sections, tflspec#1038)
  expect_false(any(file.exists(file.path(s$path, c("programs/ard/ard_setup.R",
                                                   "programs/tfl/report_setup.R")))))
  # a report program: no library() of its own, the study.yml check, then
  # study_setup.R
  prog <- readLines(file.path(s$path, "programs", "tfl", "DM.R"))
  expect_false(any(grepl("^library\\(", prog)))
  chk <- grep("file.exists(\"study.yml\")", prog, fixed = TRUE)
  rs <- grep(src, prog, fixed = TRUE)
  expect_length(chk, 1L)
  expect_length(rs, 1L)
  expect_true(chk < rs)
  # the run's token set before the setup and cleared last, in a report and
  # an ARD program
  tok <- grep("^options[(]tflplanner.run = basename", prog)
  expect_length(tok, 1L)
  expect_true(tok < rs)
  expect_identical(utils::tail(prog, 1L), "options(tflplanner.run = NULL)")
  ard <- readLines(file.path(s$path, "programs", "ard", "DM.R"))
  expect_true(grep("^options[(]tflplanner.run = basename", ard) <
                grep(src, ard, fixed = TRUE)[1L])
  expect_false(any(grepl("ard_setup.R", ard, fixed = TRUE)))
  expect_identical(utils::tail(ard, 1L), "options(tflplanner.run = NULL)")
  # a study with no tokens or font of its own sources it too
  y <- add_output(new_planner(), "T-1", type = "table")
  expect_match(paste(program_code(y, "T-1"), collapse = "\n"), src, fixed = TRUE)
  # the official run keeps the setup with its code
  expect_match(paste(batch_code(s$planner), collapse = "\n"),
               "\"programs/study_setup.R\"", fixed = TRUE)
})

test_that("setup_code: read as written, indentation kept, checked", {
  b <- .builtin_standards()
  expect_true("setup_code" %in% .standards_readme()$sheet)
  f <- tempfile(fileext = ".xlsx")
  standards_template(f)
  expect_true("setup_code" %in% readxl::excel_sheets(f))
  expect_identical(read_standards(f)$setup_code, b$setup_code)

  write_std <- function(code, note = NULL) {
    s <- b
    s$setup_code <- data.frame(code = code, note = note %||% NA_character_,
                               stringsAsFactors = FALSE)
    g <- tempfile(fileext = ".xlsx")
    writexl::write_xlsx(s, g)
    g
  }
  code <- c("library(cards)", "fmt2 <- function(x) {",
            "    formatC(x, digits = 2, format = \"f\")", "}", NA,
            "study_label <- \"{STUDY_ID}\"  ")
  r <- read_standards(write_std(code))$setup_code
  expect_identical(r$code, c(code[1:4], "", code[6]))
  # a workbook without the sheet keeps the built-in one
  s <- b
  s$setup_code <- NULL
  g <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(s, g)
  expect_identical(read_standards(g)$setup_code, b$setup_code)

  # not R: refused when the standards are set up
  local_home()
  expect_error(setup_tflplanner(standards = write_std(c("x <- function(", "y"))),
               "setup_code` is not R code")
  q <- "library(\u201cdplyr\u201d)"
  expect_error(setup_tflplanner(standards = write_std(c("library(cards)", q))),
               "curly quotes.*line\\(s\\) 2 \\(Excel row\\(s\\) 3\\)")
  expect_error(.check_setup_code("x <- \u2018a\u2019"), "straight quotes")
  # installed, a new study does not use them (its series' are its code:
  # test-series-setup.R)
  suppressMessages(setup_tflplanner(standards = write_std(code)))
  st <- suppressMessages(new_study("ABC-105"))
  expect_false(any(grepl("study_label|formatC", readLines(company_file(st)))))
})

test_that("an existing study gets its setup files on its first save", {
  local_home()
  s <- new_study("ABC-106", planner = setup_planner())
  f <- setup_file(s)
  # as an earlier tflplanner left it: no setup files, report programs
  # with their own library() lines, ARD status without the setup
  unlink(c(company_file(s), f, user_file(s)))
  dm <- file.path(s$path, "programs", "tfl", "DM.R")
  old <- readLines(dm)
  writeLines(c(old[1:2], "library(rtfreporter)", "library(tflspec)", old[-(1:2)]),
             dm)
  st <- data.frame(output_id = "DM", definition = tflspec::tfl_ard_spec_hash(
    structure(s$planner$ard, class = "tfl_ard_spec"), "DM", dir = s$path,
    codelists = .study_codelists(s$planner)),
    built = "2026-10-01 10:00:00", rows = "10", error = "",
    stringsAsFactors = FALSE)
  .write_ard_record(s, st)
  expect_equal(ard_status(s)$state, "built")
  s <- save_study(s)
  expect_identical(s$files$status[match(c(company_file(s), f, user_file(s)), s$files$file)],
                   rep("written", 3L))
  expect_true("library(rtfreporter)" %in% readLines(company_file(s)))
  # an output built before the setup was recorded is not outdated by it
  expect_equal(ard_status(s)$state, "built")
  # the program edited by hand was backed up and written again
  expect_false(any(grepl("^library\\(", readLines(dm))))
})

test_that("a change to study_setup.R marks the ARD and the reports outdated", {
  local_home()
  s <- new_study("ABC-107", planner = setup_planner())
  # as the programs record a build: the setup's fingerprint
  h <- .study_setup_hash(s$path)
  expect_match(h, "^([0-9a-f]{32}[+]){2}[0-9a-f]{32}$")
  def <- tflspec::tfl_ard_spec_hash(structure(s$planner$ard, class = "tfl_ard_spec"),
                                    "DM", dir = s$path,
                                    codelists = .study_codelists(s$planner))
  .write_ard_record(s, data.frame(output_id = "DM", definition = def,
                                  built = "2026-10-08 10:00:00", rows = 10L,
                                  error = "", setup = h,
                                  stringsAsFactors = FALSE))
  # the report: the record its program leaves, and an official run that
  # made it (its batch folder holds that record: the screens read the run)
  rec <- record_report_code(readLines(setup_file(s)))
  withr::with_dir(s$path, {
    eval(parse(text = rec))
    record_report("DM")
  })
  fake_run(s$path, "run1", "tfl", "DM", report_status = utils::read.csv(
    file.path(s$path, study_layout()[["tfl"]], .report_status_name),
    colClasses = "character"))
  # (a report records the setup's files whole, and nothing after "|")
  expect_identical(.report_setup_recorded(s$path, "DM"), .report_setup_hash(s$path))
  # (the three setup files, then the series' R files study_setup.R sources)
  expect_match(.report_setup_hash(s$path), "^([0-9a-f]{32}[+]){2}[0-9a-f]{32}([+][0-9a-f]{32})*[|]$")
  expect_equal(ard_status(s)$state, "built")
  expect_equal(study_status(s)$status, "ok")
  expect_equal(.report_run_light(s)$status, "ok")
  # study_user.R changed by the user: both outdated
  add_to_part3(s, "options(digits = 3)")
  expect_equal(ard_status(s)$state, "outdated")
  expect_equal(.report_run_light(s)$status, "outdated")
  expect_equal(study_status(s)$status, "outdated")
})

test_that("a sample built by its programs records the setup, and goes stale with it", {
  skip_on_cran()
  local_home()
  s <- new_study("ABC-108", planner = setup_planner())
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  u <- update_study_ard(s, "DM")
  expect_true(u$ok)
  st <- .read_ard_status(s)
  # (the ARD program records the three files: company, setup, user)
  expect_identical(.ard_recorded_setup(st), .study_setup_hash(s$path))
  expect_equal(ard_status(s)$state, "built")
  # (a comment is no change of its code, a line of code is)
  add_to_part3(s, "# a comment of mine")
  expect_equal(ard_status(s)$state, "built")
  add_to_part3(s, "mine <- 1")
  expect_equal(ard_status(s)$state, "outdated")
  u <- update_study_ard(s, "DM")
  expect_equal(ard_status(s)$state, "built")
})

test_that("the parts are found with lines before part 1 or a marker repeated", {
  m <- c(.setup_marker_standard(as.Date("2026-10-08")), .setup_marker_study,
         .setup_marker_user)
  txt <- paste0(paste(c("# my preamble", m[1], "library(cards)", m[2], "x <- 1",
                        m[3], "y <- 2", m[2]), collapse = "\n"), "\n")
  p <- .split_study_setup(txt)
  expect_identical(p$standard, paste0("# my preamble\n", m[1], "\nlibrary(cards)\n"))
  expect_identical(p$study, paste0(m[2], "\nx <- 1\n"))
  expect_identical(p$user, paste0(m[3], "\ny <- 2\n", m[2], "\n"))
  expect_identical(paste0(p$standard, p$study, p$user), txt)
  expect_null(.split_study_setup(paste0(m[1], "\n", m[3], "\n")))
  expect_null(.split_study_setup(""))
})

test_that("a study gets programs/study_helpers.R, which its setup sources", {
  local_home()
  s <- new_study("ABC-107", planner = setup_planner())
  f <- file.path(s$path, "programs", "study_helpers.R")
  expect_true(file.exists(f))
  txt <- readLines(f)
  # tflspec's functions, after the banner
  expect_true(all(tflspec::tfl_helpers_code() %in% txt))
  expect_match(txt[2L], "programs/study_helpers.R", fixed = TRUE)
  expect_true("source(\"programs/study_helpers.R\", local = environment())" %in%
                readLines(setup_file(s)))
  # the setup defines them, from the study folder, where it runs (a
  # program: the global environment; here its own)
  fns <- c("set_levels", "tag_ard", "fmt_ard", "fmt_pvalue", "keep_stats",
           "save_ard")
  withr::defer(suppressWarnings(rm(list = fns, envir = globalenv())))
  give_data(s)
  e <- new.env()
  source_setup(s, e, setup_file(s))
  for (fn in fns) {
    expect_true(is.function(get0(fn, e, inherits = FALSE)), label = fn)
    expect_null(get0(fn, globalenv(), inherits = FALSE), label = fn)
  }
  # saved again: unchanged
  s2 <- save_study(s)
  expect_identical(s2$files$status[s2$files$file == f], "unchanged")
})

test_that("a change to study_setup.R's page section marks the reports outdated, not the ARD (tflspec#1038)", {
  local_home()
  s <- new_study("ABC-109", planner = setup_planner())
  def <- tflspec::tfl_ard_spec_hash(structure(s$planner$ard, class = "tfl_ard_spec"),
                                    "DM", dir = s$path,
                                    codelists = .study_codelists(s$planner))
  .write_ard_record(s, data.frame(output_id = "DM", definition = def,
                                  built = "2026-10-08 10:00:00", rows = 10L,
                                  error = "", setup = .study_setup_hash(s$path),
                                  stringsAsFactors = FALSE))
  # the run that made the report (study_setup.R keeps its time below: the
  # run's record, not a file time, says what it was made with)
  sp <- setup_file(s)
  then <- Sys.time() - 3600
  Sys.setFileTime(sp, then)
  rec <- record_report_code(readLines(sp))
  withr::with_dir(s$path, {
    eval(parse(text = rec))
    record_report("DM")
  })
  fake_run(s$path, "run1", "tfl", "DM", report_status = utils::read.csv(
    file.path(s$path, study_layout()[["tfl"]], .report_status_name),
    colClasses = "character"))
  expect_identical(.report_setup_recorded(s$path, "DM"), .report_setup_hash(s$path))
  expect_equal(study_status(s)$status, "ok")
  expect_equal(ard_status(s)$state, "built")
  ard_fp <- .study_setup_hash(s$path)
  # the page section changed (a header, a footer, a font): the reports
  # outdated, the ARD not -- its fingerprint is the common and ARD sections'
  insert_after_line(sp, "# ==== page:", "options(rtfreporter.font = list(size = 9))")
  Sys.setFileTime(sp, then)
  expect_identical(.study_setup_hash(s$path), ard_fp)
  expect_equal(study_status(s)$status, "outdated")
  expect_match(study_status(s)$why, "setup", fixed = TRUE)
  expect_equal(.report_run_light(s)$status, "outdated")
  expect_equal(ard_status(s)$state, "built")
  # the ARD section changed: the ARD outdated too
  insert_after_line(sp, "# ==== ARD:", "options(digits = 5)")
  expect_false(identical(.study_setup_hash(s$path), ard_fp))
  expect_equal(ard_status(s)$state, "outdated")
  # (one made with the file edited by hand is not: a run keeps that file
  # while the SPEC is the same)
  edited <- .read_ard_status(s)
  edited$setup <- .study_setup_hash(s$path)
  .write_ard_record(s, edited[c("output_id", "definition", "built", "rows", "error", "setup")])
  expect_equal(ard_status(s)$state, "built")
  # a record of study_setup.R alone (made before): held to it alone
  old <- paste(unname(tools::md5sum(.study_setup_present(s$path))), collapse = "+")
  expect_false(.report_setup_changed(old, s$path))
  expect_true(.report_setup_changed(paste0(old, "|x"), s$path))
})

test_that("the ARD fingerprint is tflspec's setup_md5(), byte for byte (tflspec#1038)", {
  # (.setup_md5() and the helpers' setup_md5(), which save_ard() records)
  e <- new.env()
  eval(parse(text = tflspec::tfl_helpers_code()), envir = e)
  f <- tempfile(fileext = ".R")
  on.exit(unlink(f), add = TRUE)
  # a file with the sections, one without, none
  writeBin(charToRaw(paste0("# banner\n# ==== common: a\nx <- 1\n# ==== ARD: b\n",
                            "y <- 2\n# ==== page: c\nz <- 3\n")), f)
  expect_identical(.setup_md5(f), e$setup_md5(f))
  h <- .setup_md5(f)
  writeBin(charToRaw(paste0("# banner 2\n# ==== common: a\nx <- 1\n# ==== ARD: b\n",
                            "y <- 2\n# ==== page: c\nz <- 4\n")), f)
  expect_identical(.setup_md5(f), h)
  expect_identical(.setup_md5(f), e$setup_md5(f))
  writeBin(charToRaw("x <- 1\n"), f)
  expect_identical(.setup_md5(f), unname(tools::md5sum(f)))
  expect_identical(.setup_md5(f), e$setup_md5(f))
  expect_identical(.setup_md5(tempfile()), "")
  expect_identical(e$setup_md5(tempfile()), "")
})

test_that("the study's rounding is set once, in study_setup.R (tflspec#791)", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  s$planner <- .spec_set_rounding(s$planner, "sas")
  s <- suppressMessages(save_study(s))
  part2 <- readLines(file.path(s$path, .study_setup_path()), encoding = "UTF-8")
  rnd <- "options(rtfreporter.rounding = \"sas\", cards.round_type = \"round-half-up\")"
  expect_true(rnd %in% trimws(part2))
  # the input data (tflspec#794), where tflspec writes it: after the rounding,
  # through the folder variables study_setup.R defines, not the catalog's paths
  if (any(grepl("readRDS", tflspec::tfl_study_setup_code(s$planner$spec$study)))) {
    # (an object of its own, or study$adam_org's, read when first used: tflspec#814)
    expect_true(any(grepl("readRDS(file.path(path_adam, \"adsl.rds\"))", part2, fixed = TRUE)))
    expect_gt(grep("readRDS", part2)[1L], match(rnd, trimws(part2)))
    expect_false(any(grepl("readRDS(\"data/", part2, fixed = TRUE)))
    # and it runs from the study folder, the sample's data there
    # (in the global environment, as a program sources it: the helpers'
    # adam_codes() reads `study` there; what it made is removed again)
    before <- ls(globalenv(), all.names = TRUE)
    withr::defer(rm(list = setdiff(ls(globalenv(), all.names = TRUE), before), envir = globalenv()))
    source_setup(s, globalenv(), file.path(s$path, .study_setup_path()))
    withr::with_dir(s$path, {
      expect_true(is.data.frame(get0("adsl", globalenv())) || is.data.frame(study$adam$adsl))
    })
  }
  # set there once (its common section), and in no ARD or report program
  # (they source it: tflspec#1038)
  expect_identical(sum(trimws(part2) == rnd), 1L)
  progs <- unlist(lapply(study_layout()[c("programs_ard", "programs_tfl")], function(d)
    list.files(file.path(s$path, d), "[.]R$", full.names = TRUE)))
  expect_gt(length(progs), 2L)
  for (f in progs) {
    expect_false(any(grepl("cards.round_type|rtfreporter.rounding",
                           readLines(f, warn = FALSE, encoding = "UTF-8"))), label = f)
  }
  # the program as study_setup_code() gives it: with the study's spec, or none
  expect_true(rnd %in% trimws(study_setup_code(s$meta, study = s$planner$spec$study)))
  expect_false(any(grepl("rounding", study_setup_code(s$meta), fixed = TRUE)))
  # the study's rounding changed: study_setup.R says the new one, once
  s$planner <- .spec_set_rounding(s$planner, "r")
  s <- suppressMessages(save_study(s))
  setup <- readLines(file.path(s$path, .study_setup_path()), encoding = "UTF-8")
  expect_identical(sum(grepl("rtfreporter.rounding = \"r\"", setup, fixed = TRUE)), 1L)
  expect_false(any(grepl("rtfreporter.rounding = \"sas\"", setup, fixed = TRUE)))
})

test_that("the setup reads the datasets a report uses, not every dataset of the catalog", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  p <- s$planner
  # a dataset of the catalog no report uses (its file is not on disk)
  p$spec$study$data$datasets <- c(p$spec$study$data$datasets,
                                  list(list(dataset = "ADZZ", path = "data/adam/adzz.rds")))
  # the datasets read: `adsl <- readRDS(...)`, or (tflspec#814)
  # `delayedAssign("adsl", readRDS(...), assign.env = study$adam_org)`,
  # over one line or several: the parsed code
  read <- function(x) {
    reads <- function(e) any(grepl("readRDS(", deparse(e), fixed = TRUE))
    unlist(lapply(as.list(parse(text = x)), function(e) {
      if (!is.call(e)) return(NULL)
      f <- as.character(e[[1L]])
      if (identical(f, "<-") && reads(e[[3L]])) return(as.character(e[[2L]]))
      if (identical(f, "delayedAssign") && reads(e[[3L]])) return(as.character(e[[2L]]))
      NULL
    }))
  }
  all <- read(tflspec::tfl_study_setup_code(p$spec$study))
  now <- read(tflspec::tfl_study_setup_code(.setup_catalog_used(p$spec$study, p)))
  expect_true("adzz" %in% all)
  expect_false("adzz" %in% now)
  # the others as the catalog has them, ADSL first
  used <- tolower(.reports_datasets(p))
  expect_identical(now, all[all %in% used])
  expect_identical(now[1L], "adsl")
})

test_that("the preview's report_content() is the one the study's setups have (tflspec writes it)", {
  # (the app runs a report's own code with them, R/user_report.R: the same
  # functions as the study's programs/study_setup.R has -- report_content(),
  # report_data() -- and programs/tfl/fig_setup.R -- fig_sized())
  ss <- study_setup_code(list(study_id = "X"))
  fig <- .fig_setup_code(NULL)
  blocks <- split(.report_content_fun, cumsum(.report_content_fun == ""))
  blocks <- lapply(blocks, function(b) b[b != ""])
  has <- function(x, b) {
    any(vapply(which(x == b[1L]), function(k)
      identical(x[k - 1L + seq_along(b)], b), TRUE))
  }
  expect_length(blocks, 3L)
  for (b in blocks) expect_true(has(ss, b) || has(fig, b), label = b[4L])
  expect_true(any(grepl("^report_content <- function", ss)))
  expect_true(any(grepl("^report_data <- function", ss)))
  expect_true(any(grepl("^fig_sized <- function", fig)))
})

test_that("a preview runs the study's setup first, as a program does (tflspec#1038)", {
  local_home()
  s <- new_study("ABC-110", planner = setup_planner())
  give_data(s)
  # (the app's own options as they were afterwards)
  old <- options(tflspec.ard_sources = NULL, rtfreporter.tokens = NULL)
  withr::defer(options(old))
  e <- new.env()
  opts <- options()
  withr::with_dir(s$path, .source_study_setup(e))
  # its helpers and checks where it ran, the run's options set
  for (fn in c("save_ard", "report_content", "report_data", "record_report")) {
    expect_true(is.function(get0(fn, e, inherits = FALSE)), label = fn)
    expect_null(get0(fn, globalenv(), inherits = FALSE), label = fn)
  }
  expect_false(is.null(getOption("tflspec.ard_sources")))
  .restore_options(opts)
  expect_null(getOption("tflspec.ard_sources"))
  # a preview in a fresh R starts with the same
  expect_identical(.source_study_setup_line(".e"), paste0(
    "if (file.exists(\"programs/study_setup.R\")) ",
    "source(\"programs/study_setup.R\", local = .e, encoding = \"UTF-8\")"))
  # a study with none yet: nothing run
  e2 <- new.env()
  withr::with_dir(tempdir(), .source_study_setup(e2))
  expect_length(ls(e2, all.names = TRUE), 0L)
})

test_that("a listing's preview whose study setup stops half way leaves the app's options as they were", {
  local_home()
  s <- sample_study_copy()
  p <- file.path(s$path, .study_setup_path())
  writeLines(c("options(tflspec.ard_sources = c(setup = 'x'), cards.round_type = 'zz')", "stop('half way')"), p)
  before <- options("tflspec.ard_sources", "cards.round_type")
  withr::defer(options(before))
  expect_error(preview_listing(s, "16.2.7"), "half way")
  expect_identical(options("tflspec.ard_sources", "cards.round_type"), before)
})
