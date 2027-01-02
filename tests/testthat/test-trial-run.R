# The trial run (4-1-7 to 4-1-7-7): R/trial_run.R, what is behind the
# screen's button.  A trial is a small copy of the study in trial/; the
# study's own files are never written.

tr_id <- "T-14-1-3"
# (a home and a copy of the sample study of its own for each test: what
# another test file leaves in its worker is not in the way)
tr_study <- function(env = parent.frame()) {
  home <- local_home(env)
  suppressMessages(sample_study_copy(home))
}
tr_wait <- function(s, id = tr_id, secs = 240) {
  t0 <- Sys.time()
  repeat {
    x <- .trial_state(s, id)
    if (!x$state %in% c("waiting", "running")) return(x)
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > secs) stop("the trial did not end")
    Sys.sleep(0.3)
  }
}
# every file of the study outside trial/, with its md5
tr_md5 <- function(s) {
  f <- list.files(s$path, recursive = TRUE, all.files = TRUE, full.names = TRUE)
  f <- f[!grepl("/trial/", f, fixed = TRUE)]
  tools::md5sum(f)
}

test_that("a trial makes the RTF, and writes nothing into the study outside trial/", {
  skip_on_cran()
  withr::defer(.trial_end())
  s <- tr_study()
  before <- tr_md5(s)
  expect_identical(.trial_state(s, tr_id)$state, "none")
  r <- .trial_start(s, tr_id, NULL)
  expect_true(r$state %in% c("waiting", "running"))
  x <- tr_wait(s)
  expect_identical(x$state, "done")
  expect_true(file.exists(x$rtf))
  expect_match(x$rtf, "/trial/T-14-1-3/[0-9]+/")
  expect_true(file.exists(x$log))
  expect_identical(x$message, "")
  # the study's files, every one, are as they were
  expect_identical(tr_md5(s), before)
  # the files for a download: the RTF alone, or with the program, ARD, log
  expect_identical(.trial_files(s, tr_id, "rtf"), x$rtf)
  all <- .trial_files(s, tr_id, "all")
  expect_true(all(c("T-14-1-3.rtf", "T-14-1-3.R", "T-14-1-3.rds", "T-14-1-3.log") %in% basename(all)))
  # git leaves trial/ alone without the study's own .gitignore
  expect_true(file.exists(file.path(s$path, "trial", ".gitignore")))
  expect_false(file.exists(file.path(s$path, ".gitignore")))
  # what the RTF was made from: the same now, not after an edit
  expect_false(.trial_changed(s, tr_id))
  s2 <- s
  s2$planner <- set_study_setup_text(s2$planner, "# an edit of the study's setup, not saved")
  expect_true(.trial_changed(s2, tr_id))
})

test_that("a figure's trial has the figures' setup made from the screen, not the one on file", {
  skip_on_cran()
  skip_if_not_installed("ggsurvfit")
  withr::defer(.trial_end())
  s <- tr_study()
  km <- "F-14-2-3"
  # the file as saved before the study had a figure with survfit2()
  f <- file.path(s$path, .fig_setup_path())
  saved <- readBin(f, "raw", file.size(f))
  withr::defer(writeBin(saved, f))
  .write_program(.fig_setup_code(s$planner, character()), f)
  expect_false("library(ggsurvfit)" %in% readLines(f))
  before <- tr_md5(s)
  .trial_start(s, km, NULL)
  x <- tr_wait(s, km)
  expect_identical(c(x$state, x$message), c("done", ""))
  run <- file.path(dirname(x$rtf), "..", "..")
  expect_true("library(ggsurvfit)" %in% readLines(file.path(run, .fig_setup_path())))
  expect_identical(tr_md5(s), before)
  # the company's figure colours as they are now
  std <- company_standards()
  std$figure_colours$colour[1L] <- "#123456"
  local_mocked_bindings(company_standards = function(...) std)
  made <- .trial_made(s, km, FALSE, km)$fig_setup
  expect_named(made, .fig_setup_path())
  expect_true(any(grepl("#123456", made[[1L]], fixed = TRUE)))
  # a table's program sources none: none is made, and none is copied
  expect_null(.trial_made(s, tr_id, FALSE, tr_id)$fig_setup)
  expect_false(.fig_setup_path() %in% .trial_copies(s$path))
})

test_that("a new start works beside the last folder; a failed run leaves the last good RTF", {
  skip_on_cran()
  withr::defer(.trial_end())
  s <- tr_study()
  rd <- file.path(s$path, "trial", tr_id)
  .trial_start(s, tr_id, NULL)
  x1 <- tr_wait(s)
  expect_identical(x1$state, "done")
  ard <- readRDS(file.path(dirname(x1$rtf), "..", "ard", "report", paste0(tr_id, ".rds")))
  # (the preview's ARD has neither of these columns)
  expect_identical(names(ard)[c(1L, 3L)], c("output_id", "population_id"))
  ard$output_id <- NULL
  ard$population_id <- NULL
  # a start with an ARD given: it is taken, the ARD program does not run
  .trial_start(s, tr_id, ard)
  x2 <- tr_wait(s)
  expect_identical(x2$state, "done")
  expect_false(identical(x1$rtf, x2$rtf))
  n2 <- basename(dirname(dirname(dirname(x2$rtf))))
  expect_false(file.exists(file.path(rd, n2, "programs", "ard", paste0(tr_id, ".R"))))
  # the older folder goes when it can; the latest is said in one file
  expect_identical(readLines(file.path(rd, "latest")), n2)
  expect_identical(.trial_numbers(rd), as.integer(n2))
  # a program that stops: the error says so, the last RTF stays as it is
  .trial_start(s, tr_id, data.frame(x = 1))
  x3 <- tr_wait(s)
  expect_identical(x3$state, "error")
  expect_true(nzchar(x3$message))
  expect_identical(x3$rtf, x2$rtf)
  expect_true(file.exists(x2$rtf))
  expect_identical(.trial_files(s, tr_id, "rtf"), x2$rtf)
})

test_that("a new start of a report ends its older run; the limit makes it wait", {
  skip_on_cran()
  withr::defer(.trial_end())
  s <- tr_study()
  .trial_start(s, tr_id, NULL)
  px <- .trial_runs()[[1L]]$px
  expect_true(px$is_alive())
  .trial_start(s, tr_id, NULL)
  expect_false(px$is_alive())
  .trial_end()
  # no place free: waiting, and started when one is
  withr::local_options(tflplanner.trial_max = 0L)
  expect_identical(.trial_start(s, tr_id, NULL)$state, "waiting")
  expect_identical(.trial_state(s, tr_id)$state, "waiting")
  options(tflplanner.trial_max = 2L)
  expect_identical(.trial_state(s, tr_id)$state, "running")
})

test_that("another session's run on the same study is left alone: each writes its own folder", {
  skip_on_cran()
  other <- list(token = "other", onSessionEnded = function(f) invisible())
  in_other <- function(x) shiny::withReactiveDomain(other, x)
  withr::defer({
    .trial_end()
    .trial_end("other")
  })
  s <- tr_study()
  rd <- file.path(s$path, "trial", tr_id)
  .trial_start(s, tr_id, NULL)
  a <- .trial_runs()[[1L]]
  # the other session presses the same report: the first run goes on, its
  # folder stays, the new one is its own
  in_other(.trial_start(s, tr_id, NULL))
  b <- .trial_runs("other")[[1L]]
  expect_true(a$px$is_alive())
  expect_true(dir.exists(a$dir))
  expect_false(identical(a$dir, b$dir))
  # and a press of the first again ends its own run alone
  .trial_start(s, tr_id, NULL)
  expect_false(a$px$is_alive())
  expect_true(b$px$is_alive())
  expect_true(dir.exists(b$dir))
  expect_identical(tr_wait(s)$state, "done")
  expect_identical(in_other(tr_wait(s))$state, "done")
  # one that waits is not said to have failed, nor taken away
  .trial_end()
  .trial_end("other")
  unlink(rd, recursive = TRUE, force = TRUE)
  withr::local_options(tflplanner.trial_max = 0L)
  in_other(.trial_start(s, tr_id, NULL))
  w <- .trial_runs("other")[[1L]]
  expect_identical(.trial_state(s, tr_id)$state, "waiting")
  .trial_start(s, tr_id, NULL)
  expect_true(dir.exists(w$dir))
})

test_that("while another R counts the places, a run waits; a lock left behind is taken over", {
  home <- withr::local_tempdir()
  free <- .trial_slot_lock(home)
  expect_false(is.null(free))
  expect_null(.trial_slot_lock(home))
  free()
  again <- .trial_slot_lock(home)
  expect_false(is.null(again))
  Sys.sleep(1.1)
  expect_false(is.null(.trial_slot_lock(home, old = 1)))
})

test_that("a process that ended without a word holds no place", {
  home <- withr::local_tempdir()
  px <- processx::process$new(file.path(R.home("bin"), "Rscript"), c("-e", "Sys.sleep(60)"))
  withr::defer(px$kill())
  Sys.sleep(0.5)
  .trial_slot_put(px$get_pid(), .proc_created(px$get_pid()), home)
  expect_identical(.trial_slots(home), 1L)
  # (killed, not collected: it is a zombie until its parent looks)
  px$kill()
  # (Windows takes a moment to end it on a busy machine)
  t0 <- Sys.time()
  while (.trial_slots(home) > 0L && as.numeric(difftime(Sys.time(), t0, units = "secs")) < 10) Sys.sleep(0.1)
  expect_identical(.trial_slots(home), 0L)
  expect_length(list.files(.trial_slot_dir(home)), 0L)
})

test_that("a path too long for Windows is refused with a sentence, nothing made", {
  skip_on_cran()
  s <- tr_study()
  withr::local_options(tflplanner.trial_path_max = 40L)
  x <- .trial_start(s, tr_id, NULL)
  expect_identical(x$state, "error")
  expect_match(x$message, "shorter path")
  expect_length(.trial_numbers(file.path(s$path, "trial", tr_id)), 0L)
})

test_that("on a server a trial's folder is the user's", {
  skip_on_cran()
  withr::defer(.trial_end())
  s <- tr_study()
  withr::local_options(tflplanner.trial_user = "ab c")
  .trial_start(s, tr_id, NULL)
  x <- tr_wait(s)
  expect_identical(x$state, "done")
  expect_match(x$rtf, "/trial/ab_c/T-14-1-3/[0-9]+/")
})

test_that("the ARD given is the run's own file: output_id and population_id added", {
  ard <- data.frame(analysis_id = "a", variable = "v")
  ard$stat <- list(1)
  y <- .trial_ard_file(ard, "T-1", c(a = "SAF"))
  expect_identical(names(y), c("output_id", "analysis_id", "population_id", "variable", "stat"))
  expect_identical(y$output_id, "T-1")
  expect_identical(y$population_id, "SAF")
})

test_that("the population of each analysis is read from the ARD program's tag_ard() calls", {
  code <- c("report_id <- 'T-1'",
            "a <- x |> tag_ard(report_id, \"BIGN\", population = \"SAF\")",
            "b <- x |> tag_ard(report_id, \"CAT\")",
            "c <- x |> tag_ard(report_id, \"S\", population = \"FAS\", analyses = list(S1 = c(\"v\"), S2 = c(\"w\")))")
  expect_identical(.trial_populations(code),
                   c(BIGN = "SAF", CAT = NA, S = "FAS", S1 = "FAS", S2 = "FAS"))
  expect_identical(.trial_populations(NULL), character())
})

test_that("the study's ZIP leaves trial/ out", {
  d <- withr::local_tempdir()
  root <- file.path(d, "ST-1")
  dir.create(file.path(root, "trial", "T-1", "1"), recursive = TRUE)
  dir.create(file.path(root, "spec"))
  writeLines("a", file.path(root, "study.yml"))
  writeLines("b", file.path(root, "spec", "x.yml"))
  writeLines("c", file.path(root, "trial", "T-1", "1", "T-1.rtf"))
  z <- file.path(d, "st.zip")
  .study_zip(root, z)
  nm <- zip::zip_list(z)$filename
  expect_true(any(grepl("study.yml", nm, fixed = TRUE)))
  expect_false(any(grepl("trial", nm, fixed = TRUE)))
  z2 <- file.path(d, "st2.zip")
  .study_zip(root, z2, data = TRUE)
  expect_false(any(grepl("trial", zip::zip_list(z2)$filename, fixed = TRUE)))
})
