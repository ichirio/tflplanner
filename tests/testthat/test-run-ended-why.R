# An official run that ends before its run folder exists says why (5-2-9, 5-6-1-2):
# each reason in the app's words, the line the output names, what to do

why <- function(lines, lang = "en") .run_ended_why(lines, function(x) tr(x, lang))

test_that("each refusal of the runner gets its own words, in English and Japanese", {
  paths <- c("Batch folder: x", "The run was not started: it would read or write outside its batch folder.",
             "  Study source file 'C:/Users/me/study_user.R' is an absolute path: it must lie inside programs/, spec/ or input/ (they are copied into the batch folder).")
  w <- why(paths)
  expect_identical(w$kind, "paths")
  expect_match(w$title, "outside the study folder", fixed = TRUE)
  expect_match(w$detail, "study_user.R", fixed = TRUE)
  expect_match(w$hint, "then start again", fixed = TRUE)
  wj <- why(paths, "ja")
  expect_false(identical(wj$title, w$title))
  expect_match(wj$title, "\u8a66\u9a13\u30d5\u30a9\u30eb\u30c0\u306e\u5916", fixed = TRUE)
  ard <- c("The run was not started: a selected report reads the ARD of a report the run does not select, or what it reads cannot be worked out.",
           "  T-14-1-1 reads the ARD of T-14-1-2", "Select the reports it reads too (or leave this report out), fix the others, then start again.")
  expect_identical(why(ard)$kind, "ard_reads")
  expect_identical(why(ard)$detail, "T-14-1-1 reads the ARD of T-14-1-2")
  ch <- why("The copy does not match the study (something was saved while it was made): programs/a.R, programs/b.R")
  expect_identical(ch$kind, "changed")
  expect_match(ch$detail, "programs/a.R", fixed = TRUE)
  expect_identical(why("The batch folder could not be made: cannot open file")$kind, "folder")
  expect_identical(why("Cannot make a batch folder in runs.")$kind, "folder")
  expect_identical(why("Nothing to run.")$kind, "nothing")
  # every title and hint has a Japanese text of its own
  for (l in list(paths, ard, "Nothing to run.", "The copy does not match the study (x): y",
                 "The batch folder could not be made: z", "Error in x : y", "something else")) {
    a <- why(l); b <- why(l, "ja")
    expect_false(identical(a$title, b$title), info = a$kind)
    expect_false(identical(a$hint, b$hint), info = a$kind)
  }
})

test_that("an error of R's own: the message, the file and line where it names them", {
  w <- why(c("Error in source(file) : programs/study_user.R:12:3: unexpected symbol", "Execution halted"))
  expect_identical(w$kind, "error")
  expect_match(w$detail[[1L]], "unexpected symbol", fixed = TRUE)
  expect_match(w$detail[[2L]], "programs/study_user.R:12", fixed = TRUE)
  # (a long call puts the message on the next line)
  w <- why(c("Error in f(x) :", "  the message", "Execution halted"))
  expect_match(w$detail[[1L]], "the message", fixed = TRUE)
})

test_that("anything else: it ended before it began, with the last lines", {
  lines <- paste("line", 1:20)
  w <- why(lines)
  expect_identical(w$kind, "unknown")
  expect_identical(w$title, "The run was not started: it stopped before its run folder was made.")
  expect_false(grepl("ended", w$title))
  expect_identical(w$detail, paste("line", 13:20))
})

test_that("the guard's sentence, status 97, is the reason it gives", {
  lines <- c("<<tflplanner-guard>> An R running in the background loads other packages than the app.",
             "<<tflplanner-guard>> tflplanner: app 0.0.1 (aaaaaaaa), background R 0.0.2.", "<<tflplanner-guard>> The run was stopped before it wrote anything.",
             "<<tflplanner-guard>> note: tflspec not found here; not compared")
  w <- why(lines)
  expect_identical(w$kind, "guard")
  expect_match(w$title, "loads other packages", fixed = TRUE)
  expect_match(w$hint, "stopped before it wrote anything", fixed = TRUE)
})

test_that("the box is dismissable and holds the detail lines", {
  html <- as.character(.run_ended_why_ui(why(c("Nothing to run.")), "x_close"))
  expect_match(html, "alert-dismissible", fixed = TRUE)
  expect_match(html, "Shiny.setInputValue(&#39;x_close&#39;", fixed = TRUE)
  expect_null(.run_ended_why_ui(NULL, "x"))
})

test_that("a run that ends before its folder: its output is in the home, the record says where, run_batch() gives it back", {
  skip_on_cran()
  skip_if_not_installed("rtfreporter")
  local_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
  # (the child stops at its start: the session said to have another tflplanner)
  testthat::local_mocked_bindings(.session_pkgs = function(...) "tflplanner|0.0.1|aaaaaaaa11111111||/somewhere")
  px <- suppressMessages(run_batch(s, "ard", only = "T-14-1-2", wait = FALSE))
  rec <- .live_run(s$meta$study_id)
  out <- .run_out_file(s$meta$study_id)
  px$wait()
  expect_identical(px$get_exit_status(), .guard_status)
  expect_true(file.exists(out))
  w <- .run_ended_why(readLines(out, warn = FALSE))
  expect_identical(w$kind, "guard")
  if (!is.null(rec)) expect_identical(normalizePath(rec$out, "/"), normalizePath(out, "/"))
  r <- suppressMessages(run_batch(s, "ard", only = "T-14-1-2"))
  expect_false(r$ok)
  expect_identical(r$output, readLines(out, warn = FALSE))
  expect_false(dir.exists(file.path(s$path, "runs")) && length(list.files(file.path(s$path, "runs"))) > 0L)
})

test_that("study_user.R with an absolute path: the real run is refused, no run folder, the box names the file and line", {
  skip_on_cran()
  skip_if_not_installed("rtfreporter")
  local_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
  for (line in c('x <- readRDS("/data/adsl.rds")', 'x <- readRDS("C:/data/adsl.rds")', 'x <- readRDS("//server/share/adsl.rds")')) {
    f <- file.path(s$path, .study_user_path())
    writeLines(line, f)
    r <- suppressMessages(run_batch(s, "ard", only = "T-14-1-2"))
    expect_false(r$ok, info = line)
    expect_false(dir.exists(file.path(s$path, "runs")) && length(list.files(file.path(s$path, "runs"))) > 0L, info = line)
    w <- .run_ended_why(r$output)
    expect_identical(w$kind, "paths", info = line)
    expect_match(w$detail[[1L]], "programs/study_user.R:1:", fixed = TRUE)
    expect_match(w$detail[[1L]], "is an absolute path", fixed = TRUE)
  }
})

test_that("the reason's box stands in the Runs page's card of the official run, under the start button, and scrolls into view", {
  ui <- as.character(app_ui())
  i_btn <- regexpr('id="batch_run"', ui, fixed = TRUE)[[1L]]
  i_job <- regexpr('id="job"', ui, fixed = TRUE)[[1L]]
  i_size <- regexpr('id="batch_data_size"', ui, fixed = TRUE)[[1L]]
  i_rep <- regexpr('id="status_q', ui, fixed = TRUE)[[1L]]
  expect_true(i_btn > 0 && i_job > i_btn && i_job < i_size)
  expect_true(i_job > i_rep)   # (not in the Reports card above, out of the user's sight)
  html <- as.character(.run_ended_why_ui(.run_ended_why("Nothing to run."), "x_close"))
  expect_match(html, "scrollIntoView", fixed = TRUE)
})

test_that("data paths outside the study folder: each file once, with the reports that read it; the hint names the way (copy under data/adam)", {
  one <- c("The run was not started: it would read or write outside its batch folder.",
           "  Data path 'D:/share/adrs.xpt' (programs/ard/T-1.R) is an absolute path, outside the study folder: copy the file under data/ (ADaM: data/adam/) and give its path from there (data/adam/<file name>).",
           "  Data path 'D:/share/adsl.xpt' (programs/ard/T-1.R) is an absolute path, outside the study folder: copy the file under data/ (ADaM: data/adam/) and give its path from there (data/adam/<file name>).",
           "  Data path 'D:/share/adsl.xpt' (programs/tfl/F-2.R) is an absolute path, outside the study folder: copy the file under data/ (ADaM: data/adam/) and give its path from there (data/adam/<file name>).",
           "  Study source file '../x.R' has a .. segment: it must lie inside programs/, spec/ or input/ (they are copied into the batch folder).")
  # (the output holds the block twice: the runner prints it and messages it)
  w <- why(c("Batch folder: x", one, one))
  expect_identical(w$kind, "paths")
  expect_identical(w$detail[1:2], c("D:/share/adrs.xpt lies outside the study folder (full path). Read by: T-1",
                                    "D:/share/adsl.xpt lies outside the study folder (full path). Read by: T-1, F-2"))
  expect_length(w$detail, 3L)
  expect_match(w$detail[[3L]], "Study source file '../x.R'", fixed = TRUE)
  expect_match(w$hint, "data/adam/<file name>", fixed = TRUE)
  expect_false(grepl("data root", w$hint))
  wj <- why(c(one, one), "ja")
  expect_match(wj$hint, "data/adam/<", fixed = TRUE)
  expect_identical(wj$detail[1:2], c("D:/share/adrs.xpt \u306f\u8a66\u9a13\u30d5\u30a9\u30eb\u30c0\u306e\u5916\u306b\u3042\u308a\u307e\u3059\uff08\u30d5\u30eb\u30d1\u30b9\uff09\u3002\u8aad\u3080\u5e33\u7968: T-1",
                                     "D:/share/adsl.xpt \u306f\u8a66\u9a13\u30d5\u30a9\u30eb\u30c0\u306e\u5916\u306b\u3042\u308a\u307e\u3059\uff08\u30d5\u30eb\u30d1\u30b9\uff09\u3002\u8aad\u3080\u5e33\u7968: T-1, F-2"))
  # each reason has its own sentence: .., an empty path, a path no data folder holds
  more <- c("The run was not started: it would read or write outside its batch folder.",
            "  Data path '../a.xpt' (programs/ard/T-3.R) has a .. segment, outside the study folder: copy ...",
            "  Data path '' (programs/ard/T-3.R) is empty, outside the study folder: copy ...",
            "  Data path 'data/x/b.xpt' (programs/tfl/T-3.R) is not mapped to a data-folder variable: add its folder ...")
  m <- why(more)$detail
  expect_match(m[[1L]], "../a.xpt lies outside the study folder (a path with .. in it). Read by: T-3", fixed = TRUE)
  expect_identical(m[[2L]], "A data path is empty (). Read by: T-3")
  expect_match(m[[3L]], "data/x/b.xpt is not in a data folder of the study (data/adam, data/sdtm, data/other). Read by: T-3", fixed = TRUE)
  expect_false(identical(why(more, "ja")$detail[[3L]], m[[3L]]))
  expect_false(any(grepl("give it through the data root", readLines(system.file("batch", "runner.R", package = "tflplanner")), fixed = TRUE)))
})

test_that("the Datasets screen says that a full path is read by the preview only", {
  ui <- as.character(app_ui())
  expect_match(ui, "A full path is read by the preview; the official run needs the file under data/", fixed = TRUE)
  expect_true(any(grepl("A full path is read by the preview", readLines(
    file.path(system.file("i18n", "strings", package = "tflplanner"), "app_ui.csv"), warn = FALSE), fixed = TRUE)))
})
