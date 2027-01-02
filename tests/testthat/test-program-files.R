# 1-9-1 to 1-9-4 (#787): the study's program files -- listed, read, written,
# added, deleted -- and the marks of the reports that run them.  Fictional data.

skip_on_cran()

pf_study <- function(id = "PF-1") suppressMessages(new_study(id, title = "Program files"))
pf_user <- function(s) .program_file_read(s$path, .study_user_path(), "user")
pf_why <- function(expr) tryCatch({
  expr
  "done"
}, program_file_refused = function(e) e$why)

test_that("the files are listed by what they are, a report's own programs are not", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  s <- suppressMessages(save_study(s))
  f <- .program_files(s$path)
  expect_identical(f$path[1L], "programs/study_user.R")
  expect_identical(f$group[f$path == "programs/company_setup.R"], "company")
  expect_identical(f$path[f$group == "functions"], "programs/ard/functions/ard_cv_geomean.R")
  expect_true(all(c("programs/study_setup.R", "programs/study_helpers.R", "programs/batch.R") %in% f$path[f$group == "made"]))
  expect_false(any(basename(f$path) %in% c(s$planner$outputs$program, vapply(output_ids(s$planner), .ard_prog_name, ""))))
  # an ard_setup.R of before is read only
  writeLines("x <- 1", file.path(s$path, "programs/ard/ard_setup.R"))
  f <- .program_files(s$path)
  expect_identical(f$group[f$path == "programs/ard/ard_setup.R"], "made")
  expect_false(.program_file_read(s$path, "programs/ard/ard_setup.R", "made")$edit)
  # a folder without programs
  expect_identical(nrow(.program_files(withr::local_tempdir())), 0L)
})

test_that("a file is written as typed, with the line ends it had; one R cannot read, or changed outside, is not", {
  local_home()
  s <- pf_study()
  f <- file.path(s$path, .study_user_path())
  was <- pf_user(s)
  now <- .program_file_write(s$path, was, "x <- \"\u3042\"  # a\n\ny <- 2")
  expect_identical(now$text, "x <- \"\u3042\"  # a\n\ny <- 2\n")
  expect_identical(pf_user(s), now)
  .write_bytes("x <- 1\r\ny <- 2\r\n", f)
  was <- pf_user(s)
  expect_identical(was$text, "x <- 1\ny <- 2\n")
  .program_file_write(s$path, was, "x <- 3\n")
  expect_identical(.read_bytes(f), "x <- 3\r\n")
  was <- pf_user(s)
  expect_identical(pf_why(.program_file_write(s$path, was, "x <- (\n")), "parse")
  for (bad in c("x <- 1\ny <- (\n", "x <- 1\ny <- 'a\nz\n", "x <- 1\ny <-")) {
    e <- expect_error(.program_file_write(s$path, was, bad), class = "program_file_refused")
    expect_null(e$line)
  }
  for (bad in c("x <- 1\ny <- )\nz <- 2\n", "x <- 1\ny <- '\\q'\nz <- 2\n")) {
    e <- expect_error(.program_file_write(s$path, was, bad), class = "program_file_refused")
    expect_identical(e$line, 2L)
    expect_no_match(conditionMessage(e), "[0-9]:[0-9]")
  }
  expect_identical(.read_bytes(f), "x <- 3\r\n")
  writeLines("x <- 4", f)
  expect_identical(pf_why(.program_file_write(s$path, was, "x <- 5\n")), "changed")
  expect_identical(readLines(f), "x <- 4")
  # all of it taken out
  expect_identical(.program_file_write(s$path, pf_user(s), "")$text, "")
})

test_that("a study_user.R that is not UTF-8 is never written: nothing is added or deleted", {
  local_home()
  s <- pf_study()
  f <- file.path(s$path, .study_user_path())
  path <- .program_file_add(s$path, "a.R")
  writeBin(c(readBin(f, "raw", 1e5), as.raw(c(0x23, 0x83, 0x65, 0x0a))), f)
  was <- tools::md5sum(f)
  expect_false(pf_user(s)$edit)
  expect_identical(pf_why(.program_file_add(s$path, "b.R")), "encoding")
  expect_identical(pf_why(.program_file_delete(s$path, path)), "encoding")
  expect_identical(tools::md5sum(f), was)
  expect_identical(.user_files(s$path), path)
})

test_that("a file is known however its source() line spells it", {
  local_home()
  s <- pf_study()
  before <- pf_user(s)$text
  path <- .program_file_add(s$path, "a.R")
  .program_file_write(s$path, pf_user(s), paste0(before, "if (TRUE) source(\"./programs/user/a.R\")\n"))
  expect_identical(pf_why(.program_file_delete(s$path, path)), "read")
  .program_file_write(s$path, pf_user(s), paste0(before, "source(\"./programs/user/a.R\")\n"))
  .program_file_delete(s$path, path)
  expect_identical(pf_user(s)$text, before)
})

test_that("a file added is run by study_user.R, where that runs; deleted, its line goes and a copy stays", {
  local_home()
  s <- pf_study()
  before <- pf_user(s)$text
  bad <- function(n) .program_file_name_problem(s$path, .program_file_name(n))
  expect_match(bad(""), "letters, digits")
  expect_match(bad("../x"), "letters, digits")
  expect_match(bad("a b.R"), "letters, digits")
  expect_null(bad("derive_ady"))
  path <- .program_file_add(s$path, .program_file_name(" derive_ady "))
  expect_identical(path, "programs/user/derive_ady.R")
  expect_match(bad("Derive_ADY.R"), "already")
  .program_file_write(s$path, .program_file_read(s$path, path, "user"), "ady_from <- 1\n")
  env <- new.env()
  withr::with_dir(s$path, source(.study_user_path(), local = env))
  expect_identical(env$ady_from, 1)
  expect_identical(.setup_sourced(s$path), path)
  # one the code reads in another way too stays, and so does study_user.R
  text <- pf_user(s)$text
  other <- paste0(text, "for (i in 1) {\n  source(\"", path, "\"); z <- 1\n}\n")
  .program_file_write(s$path, pf_user(s), other)
  expect_identical(pf_why(.program_file_delete(s$path, path)), "read")
  expect_identical(pf_user(s)$text, other)
  expect_true(file.exists(file.path(s$path, path)))
  .program_file_write(s$path, pf_user(s), text)
  .program_file_delete(s$path, path)
  expect_false(file.exists(file.path(s$path, path)))
  expect_identical(pf_user(s)$text, before)
  kept <- list.files(file.path(s$path, .edited_dir), "^user_derive_ady_", full.names = TRUE)
  expect_identical(readLines(kept[1L]), "ady_from <- 1")
})

test_that("a changed file that study_user.R sources: run again, for the official run, its ARD, the trial and the preview", {
  local_home()
  s <- suppressMessages(create_sample_study())
  path <- .program_file_add(s$path, "more.R")
  s <- suppressMessages(open_study(s$path))
  ids <- output_ids(s$planner)
  id <- intersect(.ard_report_ids(s$planner), ids)[1L]
  # as if the finished sample's run had been made with the file
  run <- list.dirs(file.path(s$path, "runs"), recursive = FALSE)
  run <- utils::tail(run[file.exists(file.path(run, "batch.txt"))], 1L)
  expect_length(run, 1L)
  root <- file.path(run, "programs")
  dir.create(file.path(root, "user"), recursive = TRUE, showWarnings = FALSE)
  copied <- c(.study_user_path(), path)
  file.copy(file.path(s$path, copied), file.path(run, copied), overwrite = TRUE)
  utils::write.csv(data.frame(path = copied, size = 1, md5 = unname(tools::md5sum(file.path(s$path, copied)))),
                   file.path(run, "snapshot.csv"), row.names = FALSE)
  same <- function() .files_changed_since(.setup_sourced(s$path), s$path, run, Sys.time())
  told <- function(at) .ard_made_now(s, id)$setup(at)$sourced
  expect_false(same())
  # (that study_user.R itself is another one than the sample's run had is not asked)
  local_mocked_bindings(.report_setup_changed = function(...) FALSE)
  was <- .report_run_state(s, ids)
  expect_true(any(was$state == "ok"))
  expect_identical(told(run), told(NULL))
  trial <- .trial_files_print(s)
  seen <- .setup_own_print(s$path)
  made <- .ard_made_now(s, id)$setup_code(id)
  .program_file_write(s$path, .program_file_read(s$path, path, "user"), "changed <- 1\n")
  expect_true(same())
  # gone: another one too
  file.rename(file.path(s$path, path), file.path(s$path, "kept.R"))
  expect_true(same())
  file.rename(file.path(s$path, "kept.R"), file.path(s$path, path))
  now <- .report_run_state(s, ids)
  expect_identical(unique(now$state[was$state == "ok"]), "outdated")
  expect_true(all(grepl("setup", now$why[was$state == "ok"], fixed = TRUE)))
  expect_false(identical(told(run), told(NULL)))
  expect_false(identical(.trial_files_print(s), trial))
  expect_false(identical(.setup_own_print(s$path), seen))
  expect_false(identical(.ard_made_now(s, id)$setup_code(id), made))
  # a file of programs/user/ that nothing sources is no part of it
  writeLines("y <- 1", file.path(s$path, .user_dir(), "alone.R"))
  expect_identical(.setup_sourced(s$path), path)
  # a source() that names no file as text: all of them are
  .program_file_write(s$path, pf_user(s), "for (f in list.files(\"programs/user\")) source(f)\n")
  expect_setequal(.setup_sourced(s$path), c(path, file.path(.user_dir(), "alone.R")))
})

test_that("the dialog: a changed text is asked for before it is left, and the answer is for the text seen", {
  home <- local_home()
  s <- pf_study("PF-2")
  shiny::testServer(server_for("PF-2"), {
    root <- session$userData$rv$study$path
    user <- .study_user_path()
    n <- 0
    html <- function(x) output[[x]]$html
    # (the field as the page has it)
    shown_file <- function() sub(".*<textarea[^>]* data-file=\"([^\"]*)\".*", "\\1", as.character(html("pf_edit")))
    press <- function(do, shown = user, text = on_disk(shown), file = NULL, name = "") {
      n <<- n + 1
      session$setInputs(pf_do = list(do = do, file = file, shown = shown, name = name, text = text, n = n))
    }
    on_disk <- function(p = user) .program_file_read(root, p, "user")$text
    session$setInputs(pf_open = 1)
    expect_match(html("pf_list"), "study_setup.R", fixed = TRUE)
    expect_match(html("pf_edit"), user, fixed = TRUE)
    # added, and shown
    press("add_form")
    press("add", name = "1x")
    expect_match(html("pf_list"), "starts with a letter", fixed = TRUE)
    press("add", name = "fmt")
    fmt <- "programs/user/fmt.R"
    expect_identical(shown_file(), fmt)
    expect_match(on_disk(), fmt, fixed = TRUE)
    # a changed text left: asked; cancelled, saved, discarded
    press("open", fmt, "a <- 1", file = user)
    expect_match(html("pf_ask"), "not saved", fixed = TRUE)
    expect_identical(shown_file(), fmt)
    press("stay", fmt, "a <- 1")
    expect_null(html("pf_ask"))
    press("leave_save", fmt, "a <- 1")
    expect_identical(on_disk(fmt), "")
    press("open", fmt, "a <- 1", file = user)
    # (typed on while asked: what is seen is saved)
    press("leave_save", fmt, "a <- 2")
    expect_identical(on_disk(fmt), "a <- 2\n")
    expect_identical(shown_file(), user)
    press("open", file = fmt)
    press("close", fmt, "a <- 3")
    press("leave_drop", fmt, "a <- 3")
    expect_identical(on_disk(fmt), "a <- 2\n")
    # not R: not saved, the line said
    session$setInputs(pf_open = 2)
    press("save", text = "x <- 1\ny <- )\n")
    expect_match(html("pf_ask"), "line 2", fixed = TRUE)
    # changed outside: not written over
    writeLines("outside <- 1", file.path(root, user))
    press("save", text = "mine <- 1\n")
    expect_match(html("pf_ask"), "another program", fixed = TRUE)
    expect_identical(on_disk(), "outside <- 1\n")
    press("reread", text = "mine <- 1\n")
    expect_match(html("pf_edit"), "outside", fixed = TRUE)
    press("save", text = "mine <- 1\n")
    expect_identical(on_disk(), "mine <- 1\n")
    # a press for a file no longer shown does nothing
    press("save", fmt, "lost <- 1\n")
    expect_identical(on_disk(), "mine <- 1\n")
    # deleted after the question
    press("open", file = fmt)
    press("delete", fmt)
    expect_true(file.exists(file.path(root, fmt)))
    press("delete_ok", fmt)
    expect_false(file.exists(file.path(root, fmt)))
    expect_identical(shown_file(), user)
    # a file that does not read: the dialog can be closed all the same
    writeBin(as.raw(c(0xff, 0xfe, 0x23, 0x00)), file.path(root, user))
    suppressWarnings(session$setInputs(pf_open = 3))
    press("close", shown = "", text = "")
    writeLines("x <- 1", file.path(root, user))
    session$setInputs(pf_open = 4)
    # a file tflplanner makes: shown, never written
    made <- .study_setup_path()
    press("open", file = made)
    expect_no_match(html("pf_edit"), "data-pf=\"save\"", fixed = TRUE)
  })
})

test_that("a study.yml that still has `setup:` says where the code goes", {
  skip_if("setup" %in% .study_yml_keys(), "tflspec reads study.yml's setup: still")
  local_home()
  s <- pf_study("PF-3")
  cat("setup: !r |-\n  library(dplyr)\n", file = file.path(s$path, "study.yml"), append = TRUE)
  expect_error(suppressMessages(tflspec::tfl_read_study_spec(s$path)), "programs/study_user.R", fixed = TRUE)
})
