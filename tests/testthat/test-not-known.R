# A status that cannot be read is "not known", never "ok", and a failed read
# is not kept as the answer (R/report_picker.R, R/latest_run.R, R/ai_draft.R)

nk_study <- function(id) {
  p <- add_output(new_planner(), "DM", process_code = "x <- 1")
  new_study(id, planner = add_output(p, "VS", process_code = "x <- 1"))
}
nk_state <- function(s, run = .report_run_light(s)) {
  .report_rows(s$planner, .ard_status(s, "run"), run)$state
}

test_that("a report whose state cannot be read is not known in the list, not made", {
  local_home()
  s <- nk_study("NK0")
  fake_run(s$path, "20260101_100000_all", "tfl", c("DM", "VS"))
  expect_identical(nk_state(s), c("ok", "ok"))
  # (what the list's readers give when they stop: NULL)
  expect_identical(nk_state(s, run = NULL), c("not known", "not known"))
  expect_identical(.report_rows(s$planner, NULL, .report_run_light(s))$state,
                   c("not known", "not known"))
  # said in the list: a mark of its own, in both languages
  m <- .report_mark_msg(c(DM = "not known"))
  expect_match(m$DM$cls, "text-muted", fixed = TRUE)
  expect_false(m$DM$mark %in% .report_state_marks[c("ok", "outdated", "not built", "error")])
  expect_false(identical(tr(m$DM$title, "ja"), m$DM$title))
})

test_that("a run whose run.csv does not read: its reports are not known, till a later run or the file reads", {
  local_home()
  s <- nk_study("NK1")
  t0 <- Sys.time() + 600
  fake_run(s$path, "20260101_100000_all", "tfl", c("DM", "VS"), finished = t0 - 300)
  d <- fake_run(s$path, "20260102_100000_all", "tfl", c("DM", "VS"), status = "ERROR", finished = t0 - 200)
  f <- file.path(d, "run.csv")
  csv <- readBin(f, "raw", file.size(f))
  writeLines(character(), f)
  expect_identical(.report_run_state(s)$state, c("not known", "not known"))
  expect_identical(study_status(s)$status, c("not known", "not known"))
  expect_identical(nk_state(s), c("not known", "not known"))
  expect_identical(unname(.report_marks(s$planner, s)), c("not known", "not known"))
  # the file reads again (the runs' stamp the same): its answer, not the one before
  writeBin(csv, f)
  expect_identical(.report_run_state(s)$state, c("error", "error"))
  # a later run whose file reads answers for the report it made
  writeLines(character(), f)
  fake_run(s$path, "20260103_100000_tfl", "tfl", "DM", finished = t0 - 100)
  expect_identical(.report_run_state(s)$state, c("ok", "not known"))
})

test_that("the runs that cannot be read at all: no report is said to be not run", {
  local_home()
  s <- nk_study("NK2")
  fake_run(s$path, "20260101_100000_all", "tfl", c("DM", "VS"))
  real <- tfl_run_index
  local_mocked_bindings(tfl_run_index = function(...) stop("the disk went away"))
  expect_identical(.report_run_state(s)$state, c("not known", "not known"))
  local_mocked_bindings(tfl_run_index = real)
  expect_identical(.report_run_state(s)$state, c("ok", "ok"))
})

test_that("a draft whose check stopped is not known, not OK, and that check is not kept", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- outs_study(withr_tempdir())
  suppressMessages(tfl_ai_collect_answers(d))
  good <- suppressWarnings(suppressMessages(.ai_collect(d)))
  ok <- good$reports$output_id[good$reports$state == "ok"]
  expect_gt(length(ok), 0L)
  expect_true(.ai_check_keep(d, good))
  local_mocked_bindings(tfl_check_spec = function(path, output_id = NULL, build = FALSE, ...) stop("made-up stop"),
                        .package = "tflspec")
  co <- suppressWarnings(suppressMessages(.ai_collect(d)))
  r <- co$reports
  expect_false(any(r$state == "ok"))
  expect_identical(unique(r$state[r$output_id %in% ok]), "not known")
  expect_false(anyNA(r$first[r$output_id %in% ok]))
  # step 4's list and the request's status say it too
  l <- .ai_list_levels(data.frame(output_id = ok, status = "ok", problem = NA_character_), r)
  expect_identical(unique(l$status), "not known")
  expect_identical(.ai_check_level("not known"), "not known")
  n <- .ai_counts(data.frame(outputs = paste(ok, collapse = ","), drafted = paste(ok, collapse = ",")), co)
  expect_identical(n$status[["ok"]], 0L)
  # (nor is the one before it, with its OK, when the app is opened again)
  expect_false(isTRUE(.ai_check_keep(d, co)))
  expect_null(.ai_check_kept(d))
  # (a build that stops, the check before it well: not known either)
  local_mocked_bindings(tfl_check_spec = function(path, output_id = NULL, build = FALSE, ...) {
    if (build) stop("made-up stop")
    structure(data.frame(output_id = character(), level = character(), part = character(),
                         item = character(), message = character()), ids = ok)
  }, .package = "tflspec")
  co <- suppressWarnings(suppressMessages(.ai_collect(d, build = TRUE)))
  expect_false(any(co$reports$state == "ok"))
})

test_that("a draft refused and another that cannot be built: a clean draft that was checked is OK", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- outs_study(withr_tempdir())
  suppressMessages(tfl_ai_collect_answers(d))
  good <- suppressWarnings(suppressMessages(.ai_collect(d)))
  ok <- good$reports$output_id[good$reports$state == "ok"]
  expect_gt(length(ok), 0L)
  ids <- c(ok, "T-REFUSED", "T-STOPS")
  row <- function(id, part, message) data.frame(
    output_id = id, part = part, item = "x", level = "error", message = message)
  local_mocked_bindings(.ai_r_allow_rows = function(...) row("T-REFUSED", "R", "a call that is not allowed"))
  stops <- FALSE
  # (only the drafts that are not refused are checked and built)
  local_mocked_bindings(
    tfl_read_outputs = function(...) stats::setNames(vector("list", length(ids)), ids),
    tfl_check_spec = function(path, output_id = NULL, build = FALSE, ...) {
      if (stops) stop("made-up stop")
      expect_setequal(output_id, c(ok, "T-STOPS"))
      structure(row("T-STOPS", "build", "it cannot be built"), ids = output_id,
                kinds = stats::setNames(rep("table", length(ids)), ids))
    }, .package = "tflspec")
  check <- function() suppressMessages(.ai_check_drafts(d, build = TRUE))
  state <- function(ck) {
    r <- .ai_add_state(d, good$reports, ck)
    unique(r$state[match(ok, r$output_id)])
  }
  ck <- check()
  expect_identical(state(ck), "ok")
  level <- stats::setNames(ck$reports$level, ck$reports$output_id)
  expect_identical(level[c("T-REFUSED", "T-STOPS")], c(`T-REFUSED` = "ERROR", `T-STOPS` = "ERROR"))
  # the build stopped: those it was to build are not known
  stops <- TRUE
  expect_identical(state(check()), "not known")
})

test_that("the ARD's states not asked for: the run's state; not read: not known", {
  local_home()
  s <- nk_study("NK3")
  fake_run(s$path, "20260101_100000_all", "tfl", "DM")
  expect_identical(.report_marks_next(s, ard = FALSE)$d$state, c("ok", "not built"))
  local_mocked_bindings(.ard_status = function(...) stop("no such record"))
  expect_identical(suppressMessages(.report_marks_next(s, ard = FALSE))$d$state, c("ok", "not built"))
  expect_message(m <- .report_marks_next(s), "no such record")
  expect_identical(m$d$state, c("not known", "not built"))
})

test_that("a run.csv that never reads is not read again at each edit, and is once it changed or opens", {
  local_home()
  s <- nk_study("NK4")
  d <- fake_run(s$path, "20260101_100000_all", "tfl", c("DM", "VS"))
  f <- file.path(d, "run.csv")
  csv <- readBin(f, "raw", file.size(f))
  writeLines(character(), f)
  made <- list()
  reads <- 0L
  rows <- .report_marks_rows
  index <- tfl_run_index
  local_mocked_bindings(
    .report_marks_rows = function(study, ids, ard) {
      made <<- c(made, list(ids))
      rows(study, ids, ard)
    },
    tfl_run_index = function(...) {
      reads <<- reads + 1L
      index(...)
    })
  m <- .report_marks_next(s)
  expect_identical(m$d$state, c("not known", "not known"))
  m <- .report_marks_next(s, was = m)
  made <- list()
  reads <- 0L
  m <- .report_marks_next(s, was = m)
  s$planner <- .set_report_label(s$planner, "DM", "Another title")
  m <- .report_marks_next(s, was = m)
  expect_identical(made, list("DM"))
  .run_index(s)
  expect_identical(reads, 0L)
  expect_identical(m$d$state, c("not known", "not known"))
  writeBin(csv, f)
  m <- .report_marks_next(s, was = m)
  expect_identical(m$d$state, c("ok", "ok"))
  # held by another program: its size and time are the same when it is let go
  skip_on_os("windows")
  at <- file.mtime(f)
  writeLines(character(), file.path(d, "other.txt"))
  Sys.chmod(f, "000")
  on.exit(Sys.chmod(f, "644"), add = TRUE)
  skip_if(file.access(f, 4L) == 0L, "this user reads every file")
  rm(list = s$path, envir = .run_index_memo)
  m <- suppressWarnings(.report_marks_next(s))
  for (i in 1:2) m <- suppressWarnings(.report_marks_next(s, was = m))
  expect_identical(m$d$state, c("not known", "not known"))
  Sys.chmod(f, "644")
  Sys.setFileTime(f, at)
  expect_identical(.report_marks_next(s, was = m)$d$state, c("ok", "ok"))
})

test_that("marks made ahead, one report at a time, come to their end when a run does not read", {
  local_home()
  s <- nk_study("NK6")
  t0 <- Sys.time() + 600
  d <- fake_run(s$path, "20260101_100000_all", "tfl", c("DM", "VS"), finished = t0 - 300)
  writeLines(character(), file.path(d, "run.csv"))
  fake_run(s$path, "20260102_100000_tfl", "tfl", "DM", finished = t0 - 200)
  m <- NULL
  for (i in 1:6) m <- .report_marks_next(s, was = m, secs = 0)
  expect_identical(m$todo, character())
  expect_identical(m$d$state, c("ok", "not known"))
})

test_that("what stops the reading of the runs is in the log", {
  local_home()
  s <- nk_study("NK5")
  local_mocked_bindings(tfl_run_index = function(...) stop("the disk went away"))
  expect_message(.run_index(s), "tflplanner: the disk went away", fixed = TRUE)
  expect_message(m <- .report_marks_next(s, ard = FALSE), "the disk went away", fixed = TRUE)
  expect_null(m$files)
  local_mocked_bindings(.ard_status = function(...) stop("no such record"))
  expect_message(a <- .run_ard_states(s, "DM"), "tflplanner: no such record", fixed = TRUE)
  expect_identical(a, c(DM = "not known"))
})

test_that("one draft checked again: the others stay as they were known, or are not checked yet, and it is kept", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- outs_study(withr_tempdir())
  suppressMessages(tfl_ai_collect_answers(d))
  good <- suppressWarnings(suppressMessages(.ai_collect(d)))
  ok <- good$reports$output_id[good$reports$state == "ok"]
  expect_gt(length(ok), 1L)
  asked <- character()
  local_mocked_bindings(tfl_check_spec = function(path, output_id = NULL, build = FALSE, ...) {
    asked <<- c(asked, output_id)
    structure(data.frame(output_id = character(), level = character(), part = character(),
                         item = character(), message = character()),
              ids = output_id, kinds = stats::setNames(rep("table", length(output_id)), output_id))
  }, .package = "tflspec")
  again <- function(id) suppressWarnings(suppressMessages(.ai_check_again(d, id)))$state
  said <- function() {
    r <- .ai_check_kept(d)$reports
    r[match(ok[1:2], r$output_id), c("state", "first")]
  }
  expect_identical(again(ok[1L]), "ok")
  expect_identical(said()$state, c("ok", "not known"))
  expect_identical(said()$first[2L], "Not checked yet.")
  expect_false(identical(.ai_reason_words("Not checked yet.", function(x) tr(x, "ja")), "Not checked yet."))
  # (to mend one not checked yet: it is checked, not said to have nothing)
  expect_false(ok[2L] %in% asked)
  expect_error(suppressMessages(.ai_api_fix_findings(d, ok[2L], "r")), "finds nothing")
  expect_true(ok[2L] %in% asked)
  # the next one: the first is as it was
  expect_identical(again(ok[2L]), "ok")
  expect_identical(said()$state, c("ok", "ok"))
})

test_that("a run's ARD record that does not read: what was made with it is not known, the others are; said once", {
  local_home()
  p <- add_output(new_planner(), "DM", process_code = "x <- 1")
  s <- new_study("NK7", planner = add_output(p, "VS", process_code = "x <- 1"))
  d <- fake_run(s$path, "20260101_100000_all", "tfl", "DM")
  fake_run(s$path, "20260102_100000_all", "tfl", "VS")
  f <- file.path(d, "output", "ard", "ard_status.csv")
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  writeLines(character(), f)
  local_mocked_bindings(.fig_ard_reads = function(p, output_id, ...) "A")
  expect_message(m <- .report_marks_next(s), "tflplanner: ", fixed = TRUE)
  expect_identical(m$d$state, c("not known", "ok"))
  expect_false(is.null(m$files))
  expect_no_message(expect_identical(.report_marks_next(s, was = m)$d$state, c("not known", "ok")))
})
