# A send that goes on by itself (spec 6-6-1-16 to 6-6-1-18): its job.json,
# the job list, stop and the rest.  No request leaves the PC: the replies
# come from the mock transport (helper-ai-api.R), and the job's process is
# not started -- its main runs here.

# a process standing in for the job's: an Rscript that waits (as in
# test-live-runs.R)
job_sleeper <- function() {
  tmp <- file.path(tempdir(), "sleepers")
  dir.create(tmp, showWarnings = FALSE)
  f <- tempfile("sleep", tmpdir = tmp, fileext = ".R")
  writeLines("Sys.sleep(60)", f)
  processx::process$new(file.path(R.home("bin"), "Rscript"), f, stdout = NULL, stderr = NULL, cleanup = TRUE,
                        env = c("current", TMPDIR = tmp, TMP = tmp, TEMP = tmp))
}

local_no_spawn <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    .ai_api_job_spawn = function(log, study_dir) list(get_pid = function() NA_integer_),
    .record_run = function(...) NULL, .env = env)
}

test_that("6-6-1-16, 6-6-1-17, 6-6-1-18, 6-6-5-1: a job's state, the job list, then the rest as a new job", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  local_no_spawn()
  local_api_mock(list(
    `demographics-1` = list(api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]],
                                                  "\nQ1 [demographics-1] T-14-1-1: TRT01A? -- default taken: TRT01A\n"))),
    `ae-1` = list(api_reply("", stop_reason = "refusal", stop_details = list(category = "bio")))))
  msgs <- capture_messages(j <- tfl_ai_api_start(d, requests = c("demographics-1", "ae-1"), connection = "claude"))
  # before sending: the tokens, no cost; the PC's sleep stops it
  est <- msgs[grepl("Input to send", msgs, fixed = TRUE)]
  expect_length(est, 1L)
  expect_no_match(est, "$", fixed = TRUE)
  expect_true(any(grepl("letting it sleep stops it", msgs, fixed = TRUE)))
  st <- jsonlite::read_json(file.path(j$log_dir, "job.json"))
  expect_identical(st$state, "running")
  expect_identical(st$N, 2L)
  suppressMessages(.ai_api_job_main(j$log_dir))
  st <- jsonlite::read_json(file.path(j$log_dir, "job.json"))
  expect_identical(st$state, "done")
  expect_identical(st$status, list(`demographics-1` = "ok", `ae-1` = "stopped"))
  expect_false(is.null(st$ended))
  jobs <- tfl_ai_api_jobs(d)
  expect_identical(jobs$job, j$job)
  expect_identical(jobs[, c("state", "n", "N", "ok", "warning", "could_not_fix", "stopped", "questions")],
                   data.frame(state = "done", n = 2L, N = 2L, ok = 1L, warning = 0L, could_not_fix = 0L,
                              stopped = 1L, questions = 1L))
  expect_gt(jobs$cost_usd, 0)
  # the key is nowhere in the job's files
  for (f in list.files(j$log_dir, full.names = TRUE)) {
    expect_false(any(grepl(fake_key, readLines(f, warn = FALSE), fixed = TRUE)), info = f)
  }
  # the rest: the stopped request only, a new job that follows this one
  j2 <- suppressMessages(tfl_ai_api_start(d, connection = "claude", rest = TRUE))
  expect_identical(j2$requests, "ae-1")
  expect_identical(tfl_ai_api_jobs(d)$after[1L], j$job)
})

test_that("6-6-1-16-2, 6-6-1-16-3, 6-6-1-17: stop ends the process at once; a dead process is stopped, not running", {
  skip_on_cran()
  local_home()
  d <- withr::local_tempdir()
  writeLines("study_id: DMY-001", file.path(d, "study.yml"))
  log <- file.path(d, "ai", "api", "logs", "20261218-100000")
  dir.create(log, recursive = TRUE)
  px <- job_sleeper()
  on.exit(px$kill(), add = TRUE)
  st <- .ai_api_job_fill(list(job = basename(log), state = "running", N = 3L,
                              requests = c("r-1", "r-2", "r-3"), pid = px$get_pid(),
                              created = format(.proc_created(px$get_pid()), digits = 15)),
                         c("ok", NA, NA), current = "r-2")
  .ai_api_job_write(log, st)
  .record_run(px, list(meta = list(study_id = "DMY-001"), path = d), basename(log), kind = "ai_api")
  expect_identical(tfl_ai_api_jobs(d)$state, "running")
  expect_identical(tfl_ai_api_jobs(d)$current, "r-2")
  expect_identical(.live_runs()$kind, "ai_api")
  # one send at a time in a study
  expect_error(tfl_ai_api_start(d), "An AI send of DMY-001 is going on", fixed = TRUE)
  expect_true(suppressMessages(tfl_ai_api_stop(d)))
  px$wait(5000)
  expect_false(px$is_alive())
  jobs <- tfl_ai_api_jobs(d)
  expect_identical(jobs$state, "cancelled")
  expect_identical(c(jobs$n, jobs$ok, jobs$stopped), c(2L, 1L, 1L))
  expect_identical(.ai_api_rest(log), c("r-2", "r-3"))
  expect_null(.live_run("DMY-001", kind = "ai_api"))
  # a process gone without its end written: stopped
  st$state <- "running"
  .ai_api_job_write(log, st)
  expect_identical(tfl_ai_api_jobs(d)$state, "stopped")
})

test_that("6-2-7-4: the start makes instruction files of another version again, before the job; once", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  local_no_spawn()
  local_api_mock(list())
  f <- file.path(d, "ai", "agent_inputs.yml")
  y <- yaml::read_yaml(f)
  y$tflplanner <- "0.0.1"
  yaml::write_yaml(y, f)
  agents <- file.path(d, "ai", "AGENTS.md")
  writeLines("edited by hand", agents)
  msgs <- capture_messages(tfl_ai_api_start(d, requests = "ae-1", connection = "claude"))
  line <- grep("AI instruction files remade for tflplanner", msgs, value = TRUE, fixed = TRUE)
  expect_length(line, 1L)
  expect_match(line, "the old ones are in ai/.backup/", fixed = TRUE)
  # remade, the old one in the backup, the installed version recorded
  expect_false(identical(readLines(agents), "edited by hand"))
  bk <- list.dirs(file.path(d, "ai", ".backup"), recursive = FALSE)
  expect_length(bk, 1L)
  expect_identical(readLines(file.path(bk, "ai", "AGENTS.md")), "edited by hand")
  expect_identical(yaml::read_yaml(f)$tflplanner, as.character(packageVersion("tflplanner")))
  # no version change: nothing made, nothing said
  msgs <- capture_messages(tfl_ai_api_start(d, requests = "ae-1", connection = "claude"))
  expect_false(any(grepl("AI instruction files", msgs, fixed = TRUE)))
  expect_length(list.dirs(file.path(d, "ai", ".backup"), recursive = FALSE), 1L)
})
