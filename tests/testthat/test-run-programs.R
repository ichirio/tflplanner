# A run never runs a program of an earlier SPEC (5-2-11), and one edited by
# hand runs as it is while the SPEC is the same (5-2-11-1).

rp_id <- "T-14-1-1"
rp_file <- function(s, part) file.path(s$path, "programs", part, paste0(rp_id, ".R"))
rp_study <- function() {
  s <- suppressMessages(sample_study_copy())
  suppressMessages(save_study(suppressMessages(open_study(s$meta$study_id))))
}
# the denominators of women only: a change of the file, outside the app
rp_women <- function(s) {
  f <- file.path(s$path, "spec/outputs", paste0(rp_id, ".yml"))
  y <- sub("^    population: SAF$", "    population: SAF\n    where: !r SEX == \"F\"", readLines(f))
  writeLines(y, f)
}
rp_n <- function(path) {
  d <- readRDS(file.path(path, "output/ard/report", paste0(rp_id, ".rds")))
  unname(unlist(d$stat[d$analysis_id == "BIGN" & d$stat_name == "n"]))
}
rp_edit <- function(f, line = "# my own line") writeLines(c(readLines(f), line), f)
rp_md5 <- function(s, dir) {
  f <- list.files(file.path(s$path, dir), recursive = TRUE, all.files = TRUE, full.names = TRUE)
  tools::md5sum(c(f, file.path(s$path, "study.yml")))
}
rp_said <- function(expr) {
  said <- character()
  v <- withCallingHandlers(expr, tflplanner_programs = function(m) {
    said <<- conditionMessage(m)
    invokeRestart("muffleMessage")
  })
  list(value = v, said = said)
}

test_that("a SPEC changed outside the app: a run writes its programs first, and only them (5-2-11)", {
  skip_on_cran()
  local_home()
  s <- rp_study()
  suppressMessages(run_study(s, rp_id))
  expect_identical(rp_n(s$path), c(80L, 78L))
  rp_women(s)
  s <- suppressMessages(open_study("SAMPLE-01"))
  spec <- rp_md5(s, "spec")
  state <- tools::md5sum(.state_file("SAMPLE-01", tflplanner_home()))
  x <- rp_said(run_study(s, rp_id))
  expect_match(x$said, "Written again from the SPEC before the run: .*programs/ard/T-14-1-1[.]R")
  expect_identical(rp_n(s$path), c(41L, 30L))
  expect_identical(rp_md5(s, "spec"), spec)
  expect_identical(tools::md5sum(.state_file("SAMPLE-01", tflplanner_home())), state)
  expect_null(.save_unfinished(s$path))
  # nothing changed since: nothing written, nothing said
  progs <- rp_md5(s, "programs")
  b <- rp_said(run_batch(s, only = rp_id))
  expect_length(b$said, 0L)
  expect_identical(rp_md5(s, "programs"), progs)
  expect_identical(rp_n(b$value$batch), c(41L, 30L))
  st <- study_status(s)
  expect_identical(st$status[st$output_id == rp_id], "ok")
})

test_that("an official run writes the old programs first, and its batch.txt says so (5-2-11)", {
  skip_on_cran()
  local_home()
  s <- rp_study()
  rp_women(s)
  s <- suppressMessages(open_study("SAMPLE-01"))
  b <- rp_said(run_batch(s, only = rp_id))
  expect_identical(rp_n(b$value$batch), c(41L, 30L))
  expect_match(b$said, "programs/ard/T-14-1-1.R", fixed = TRUE)
  expect_match(b$value$output, "Written again from the SPEC", all = FALSE)
  expect_match(readLines(file.path(b$value$batch, "batch.txt")),
               "^Programs : Written again from the SPEC before the run: .*T-14-1-1[.]R", all = FALSE)
  # the run's own files only, after an update of tflplanner: no word of old
  # programs
  f <- file.path(s$path, "programs", .batch_file)
  y <- c(readLines(f), "# as an earlier version wrote it")
  writeLines(sub("^(#  Checksum   : ).*", paste0("\\1", .body_hash(y)), y), f)
  own <- rp_said(run_batch(s, only = rp_id))$said
  expect_identical(own, "The run's own files were written anew by this version of tflplanner.\n")
  # changed again after it was opened: no run
  rp_women(s)
  f <- file.path(s$path, "spec/outputs", paste0(rp_id, ".yml"))
  writeLines(c(readLines(f), "# once more"), f)
  expect_error(run_batch(s, only = rp_id), class = "tflplanner_spec_changed")
})

test_that("a program edited by hand: run as it is, or written again when the SPEC changed (5-2-11-1)", {
  skip_on_cran()
  local_home()
  s <- rp_study()
  f <- rp_file(s, "ard")
  g <- rp_file(s, "tfl")
  rp_edit(f)
  rp_edit(g)
  x <- rp_said(run_study(s, rp_id))
  expect_match(x$said, "Edited by hand, run as it is: .*T-14-1-1[.]R")
  expect_identical(utils::tail(readLines(f), 1L), "# my own line")
  expect_identical(utils::tail(readLines(g), 1L), "# my own line")
  # written by another version (its checksum another), the definition the same
  old <- function(p) {
    y <- c(readLines(p), "# as an earlier version wrote it")
    writeLines(sub("^(#  Checksum   : ).*", paste0("\\1", .body_hash(y)), y), p)
    chk <- .program_checksum(readLines(p))
    writeLines(c(readLines(p), "# my own line"), p)
    chk
  }
  chk <- c(old(f), old(g))
  d <- file.path(dirname(g), .def_file_name)
  r <- utils::read.csv(d, colClasses = "character")
  r$checksum[r$program == basename(g)] <- chk[2L]
  utils::write.csv(r, d, row.names = FALSE)
  x <- rp_said(run_study(s, rp_id))
  expect_match(x$said, "Edited by hand, run as it is: .*T-14-1-1[.]R")
  expect_no_match(x$said, "Written again")
  # (recorded with the rows and the study's folder in the key, as an earlier version did)
  o <- .study_on_file(s)
  r$definition[r$program == basename(g)] <- .with_study_context(s$path, .program_def_md5_old(o$planner, rp_id)[[2L]])
  utils::write.csv(r, d, row.names = FALSE)
  b <- .with_study_context(s$path, .programs_behind(o, rp_id))
  expect_identical(unique(vapply(b, `[[`, "", "state")), "kept")
  rp_women(s)
  s <- suppressMessages(open_study("SAMPLE-01"))
  x <- rp_said(run_study(s, rp_id))
  expect_match(x$said, "the SPEC changed since: .*programs/ard/T-14-1-1[.]R")
  expect_identical(rp_n(s$path), c(41L, 30L))
  kept <- list.files(file.path(s$path, .edited_dir), "^ard_T-14-1-1_", full.names = TRUE)
  expect_length(kept, 1L)
  expect_identical(utils::tail(readLines(kept), 1L), "# my own line")
})

test_that("it cannot be told whether the SPEC changed: that report does not run, the others do (5-2-11-1)", {
  skip_on_cran()
  local_home()
  s <- rp_study()
  g <- rp_file(s, "tfl")
  y <- c(grep("^#  Checksum", readLines(g), value = TRUE, invert = TRUE), "# my own line")
  writeLines(y, g)
  e <- expect_error(run_batch(s, only = rp_id), class = "tflplanner_programs_unknown")
  expect_match(conditionMessage(e), "Not run: programs/tfl/T-14-1-1.R was edited by hand", fixed = TRUE)
  expect_match(conditionMessage(e), "save_study()", fixed = TRUE)
  b <- rp_said(run_batch(s, only = c(rp_id, "T-14-1-2")))
  expect_match(b$said, "Not run: programs/tfl/T-14-1-1.R", fixed = TRUE)
  expect_identical(unique(b$value$result$output_id), "T-14-1-2")
  # (the run's end and its record name it, and so does the file its reports are combined in)
  expect_identical(b$value$left_out, rp_id)
  expect_match(b$value$output, "1 report(s) not run: T-14-1-1", fixed = TRUE, all = FALSE)
  expect_identical(.run_left_out(b$value$batch), rp_id)
  expect_message(x <- combine_batch(s), "1 report(s) the run left out: T-14-1-1.", fixed = TRUE)
  expect_identical(x$not_run, rp_id)
  expect_match(readLines(file.path(b$value$batch, "batch.txt")), "^Combined .*; not run: T-14-1-1", all = FALSE)
  expect_identical(readLines(g), y)
})

test_that("programs that cannot be written: no run, and what to do (5-2-11)", {
  skip_on_cran()
  skip_on_os("windows")
  skip_if(identical(Sys.info()[["effective_user"]], "root"))
  local_home()
  s <- rp_study()
  rp_women(s)
  s <- suppressMessages(open_study("SAMPLE-01"))
  f <- rp_file(s, "ard")
  Sys.chmod(f, "444")
  withr::defer(Sys.chmod(f, "644"))
  e <- expect_error(run_batch(s, only = rp_id), class = "tflplanner_programs_unwritten")
  expect_match(conditionMessage(e), "programs/ard/T-14-1-1.R", fixed = TRUE)
  expect_identical(nrow(list_batches(s)), 0L)
  expect_null(.save_unfinished(s$path))
})

test_that("the app's official run writes the old programs first and says it (5-2-11)", {
  skip_on_cran()
  local_home()
  s <- rp_study()
  rp_women(s)
  shiny::testServer(server_for("SAMPLE-01"), {
    rv <- session$userData$rv
    session$setInputs(adopt_parts = rv$spec$parts, adopt_ok = 1)
    expect_false(shiny::isolate(session$userData$dirty()))
    session$setInputs(batch_parts = "all", batch_reports = rp_id, batch_code = TRUE,
                      batch_data = FALSE)
    session$setInputs(batch_run = 1)
    expect_match(rv$job_programs, "programs/ard/T-14-1-1.R", fixed = TRUE, all = FALSE)
    expect_match(output$job$html, "programs/ard/T-14-1-1.R", fixed = TRUE)
    rv$job$wait()
    session$elapse(1100)
    expect_null(rv$job_programs)
    expect_identical(rp_n(list_batches(s)$path[1L]), c(41L, 30L))
  })
})
