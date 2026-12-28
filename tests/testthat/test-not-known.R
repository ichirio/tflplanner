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
  expect_false(isTRUE(.ai_check_keep(d, co)))
  # (a build that stops, the check before it well: not known either)
  local_mocked_bindings(tfl_check_spec = function(path, output_id = NULL, build = FALSE, ...) {
    if (build) stop("made-up stop")
    structure(data.frame(output_id = character(), level = character(), part = character(),
                         item = character(), message = character()), ids = ok)
  }, .package = "tflspec")
  co <- suppressWarnings(suppressMessages(.ai_collect(d, build = TRUE)))
  expect_false(any(co$reports$state == "ok"))
})
