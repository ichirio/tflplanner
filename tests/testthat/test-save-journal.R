# A save that does not finish (#1125): the state is written whole or not at
# all, and the study folder is put back from the save's journal.
skip_on_cran()

test_that("a rename refused leaves the old file whole, names it and takes the tmp away", {
  d <- withr_tempdir()
  f <- file.path(d, "state.json")
  writeLines("old", f)
  tmp <- paste0(f, ".tmp-", Sys.getpid())
  # (the rename refused: what is to be renamed is gone when it is tried)
  local_mocked_bindings(.save_step = function(name) unlink(tmp))
  expect_error(.write_lines_atomic("new", f), "Could not write .*state[.]json")
  expect_identical(readLines(f), "old")
  expect_false(file.exists(tmp))
})

# every file of the study folder by md5, but the journal and the copies a
# putting back keeps
journal_files <- function(root) {
  f <- list.files(root, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  f <- f[!startsWith(f, ".unfinished-save/") & !startsWith(f, ".tflplanner-saving.rds")]
  stats::setNames(unname(tools::md5sum(file.path(root, f))), f)
}
# the same for two saves of one edit in two folders: study.yml without its
# time, the programs' record without its definitions' checksums (they hold
# the folder)
journal_saved_files <- function(root) {
  out <- journal_files(root)
  yml <- readLines(file.path(root, "study.yml"), encoding = "UTF-8", warn = FALSE)
  out[["study.yml"]] <- paste(yml[!startsWith(yml, "updated:")], collapse = "\n")
  defs <- "programs/tfl/.definitions.csv"
  out[[defs]] <- paste(sub(",[^,]*$", "", readLines(file.path(root, defs))), collapse = "\n")
  out[order(names(out))]
}

# an R of its own that runs `what` ("save": a report added, one removed;
# "open") and is killed at the point `step` (its `n`th time).  For "save" the
# points are the save's own: what the open before it writes (the state, when
# it reads the files again) is not counted
journal_child <- function(home, id, what, step, n = 1L) {
  script <- tempfile(fileext = ".R")
  on.exit(unlink(script), add = TRUE)
  writeLines(c(
    "a <- commandArgs(TRUE)",
    "options(tflplanner.home = a[1L], tflplanner.check_updates = FALSE)",
    "suppressMessages(library(tflplanner))",
    "cat(\"PID\", Sys.getpid(), \"\\n\")",
    "hits <- 0L",
    "counting <- a[3L] != \"save\"",
    "assignInNamespace(\".save_step\", function(name) {",
    "  if (!counting || name != a[4L]) return(invisible())",
    "  hits <<- hits + 1L",
    "  if (hits >= as.integer(a[5L])) {",
    "    cat(\"CUT\\n\")",
    "    flush(stdout())",
    # (Windows has no SIGKILL: SIGTERM ends the process there and then)
    "    tools::pskill(Sys.getpid(), if (.Platform$OS.type == \"windows\") tools::SIGTERM else tools::SIGKILL)",
    "    Sys.sleep(60)",
    "    stop(\"the process went on\")",
    "  }",
    "}, \"tflplanner\")",
    "s <- suppressMessages(open_study(a[2L]))",
    "if (a[3L] == \"save\") {",
    "  p <- s$planner",
    "  p <- add_output(p, \"T-NEW-1\", type = \"table\")",
    "  p <- remove_output(p, \"L-16-2-7\")",
    "  s$planner <- tflplanner:::.spec_ensure(p)",
    "  counting <- TRUE",
    "  s <- suppressMessages(save_study(s))",
    "}",
    "cat(\"END\\n\")"), script)
  r <- processx::run(file.path(R.home("bin"), "Rscript"), c(script, home, id, what, step, n),
                     env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
                     error_on_status = FALSE, stderr_to_stdout = TRUE)
  # (Windows still has a process for a moment after it is ended: opened then,
  # the study is rightly said to be being saved)
  pid <- as.integer(sub("(?s)^.*PID ([0-9]+) .*$", "\\1", r$stdout, perl = TRUE))
  for (i in 1:200) if (is.na(.proc_created(pid)) || .pid_zombie(pid)) break else Sys.sleep(0.05)
  r$stdout
}

test_that("an open cut while it writes the state leaves the study's files and the state as they were", {
  skip_on_cran()
  local_home()
  home <- getOption("tflplanner.home")
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  id <- s$meta$study_id
  root <- s$path
  # (a state made by another build: the open reads the files and writes it)
  state <- .state_file(id, home)
  st <- .read_state(id, home)
  st$made_by$tflplanner <- "0.0.0"
  .write_lines_atomic(.json(st), state)
  before <- journal_files(root)
  was <- readBin(state, "raw", file.size(state))
  out <- journal_child(home, id, "open", "state tmp")
  expect_match(out, "CUT")
  expect_identical(readBin(state, "raw", file.size(state)), was)
  expect_identical(journal_files(root), before)
  expect_false(file.exists(file.path(root, ".tflplanner-saving.rds")))
  s <- suppressMessages(open_study(id))
  expect_false(identical(s$spec$status, "invalid"))
  expect_false(identical(.read_state(id, home)$made_by$tflplanner, "0.0.0"))
  expect_identical(journal_files(root), before)
})

test_that("a save cut at any point is put back at the next open, or is the finished save", {
  skip_on_cran()
  local_home()
  home <- getOption("tflplanner.home")
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  id <- s$meta$study_id
  root <- s$path
  # (a file with CRLF ends and non-ASCII text: it comes back byte for byte)
  note <- file.path(root, "programs", "note.txt")
  writeBin(c(charToRaw("a\r\n"), as.raw(c(0xc3, 0xa9, 0x0d, 0x0a))), note)
  before <- journal_files(root)
  journal <- file.path(root, ".tflplanner-saving.rds")
  reopen <- function() suppressMessages(open_study(id))

  # ("state tmp": the state being written, the last moment before the commit)
  for (step in c("journal tmp", "armed", "spec file", "program", "ard", "setup", "before commit",
                 "state tmp")) {
    out <- journal_child(home, id, "save", step)
    expect_match(out, "CUT", info = step)
    expect_identical(file.exists(journal), step != "journal tmp", info = step)
    if (!step %in% c("journal tmp", "armed")) {
      expect_false(identical(journal_files(root), before), info = step)
    }
    reopen()
    expect_identical(journal_files(root), before, info = step)
    expect_false(file.exists(journal), info = step)
  }

  # the putting back cut after some files, then done again; a file edited
  # after the crash keeps its text in .unfinished-save/
  out <- journal_child(home, id, "save", "before commit")
  expect_match(out, "CUT")
  writeBin(charToRaw("edited after the crash\n"), note)
  # (the user's own file at the study's top, put there since: left alone)
  own <- file.path(root, "letter.txt")
  writeLines("mine", own)
  unlink(file.path(root, ".unfinished-save"), recursive = TRUE)
  out <- journal_child(home, id, "open", "recover", 2L)
  expect_match(out, "CUT")
  expect_true(file.exists(journal))
  expect_message(open_study(id), "did not finish")
  expect_identical(readLines(own), "mine")
  unlink(own)
  expect_identical(journal_files(root), before)
  kept <- list.files(file.path(root, ".unfinished-save"), "^note[.]txt$", recursive = TRUE,
                     full.names = TRUE)
  expect_true(any(vapply(kept, function(f) identical(readLines(f), "edited after the crash"), NA)))

  # after the commit, the journal still there: the folder is as saved, and
  # nothing is said
  whole <- suppressMessages(open_study(id))
  other <- file.path(home, "uncut")
  dir.create(other)
  expect_true(file.copy(root, other, recursive = TRUE, copy.date = TRUE))
  uncut_home <- tempfile("tflplanner-uncut")
  dir.create(uncut_home)
  on.exit(unlink(uncut_home, recursive = TRUE), add = TRUE)
  suppressMessages(register_study(file.path(other, basename(root)), home = uncut_home))
  out <- journal_child(uncut_home, id, "save", "never")
  expect_match(out, "END")
  uncut <- journal_saved_files(file.path(other, basename(root)))
  h <- tempfile("tflplanner-after")
  dir.create(file.path(h, "s"), recursive = TRUE)
  on.exit(unlink(h, recursive = TRUE), add = TRUE)
  expect_true(file.copy(root, file.path(h, "s"), recursive = TRUE, copy.date = TRUE))
  copy <- file.path(h, "s", basename(root))
  suppressMessages(register_study(copy, home = h))
  out <- journal_child(h, id, "save", "committed")
  expect_match(out, "CUT")
  expect_true(file.exists(file.path(copy, ".tflplanner-saving.rds")))
  expect_message(open_study(id, home = h), NA)
  expect_false(file.exists(file.path(copy, ".tflplanner-saving.rds")))
  expect_identical(journal_saved_files(copy), uncut)
})

test_that("a save that stops with an error leaves no journal and the files as they were", {
  skip_on_cran()
  local_home()
  home <- getOption("tflplanner.home")
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  journal <- file.path(s$path, ".tflplanner-saving.rds")
  state <- file.path(home, "state", s$meta$study_id, "state.json")
  edited <- s
  edited$planner <- .spec_ensure(add_output(s$planner, "T-NEW-1", type = "table"))
  before <- journal_files(s$path)
  local({
    local_mocked_bindings(.save_step = function(name) if (name == "setup") stop("stopped here"))
    expect_error(suppressMessages(save_study(edited)), "stopped here")
  })
  expect_false(file.exists(journal))
  expect_identical(journal_files(s$path), before)
  # the new state refused: the old one stays whole
  was <- unname(tools::md5sum(state))
  local({
    local_mocked_bindings(.save_step = function(name) {
      if (name == "state tmp") unlink(paste0(state, ".tmp-", Sys.getpid()))
    })
    expect_error(suppressMessages(save_study(edited)), "Could not write")
  })
  expect_identical(unname(tools::md5sum(state)), was)
  expect_identical(journal_files(s$path), before)
  expect_false(file.exists(journal))
})

test_that("a save going on or not known to have ended stops; an ended one is put back", {
  skip_on_cran()
  local_home()
  home <- getOption("tflplanner.home")
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  id <- s$meta$study_id
  journal <- file.path(s$path, ".tflplanner-saving.rds")
  yml <- file.path(s$path, "study.yml")
  before <- journal_files(s$path)
  other <- processx::process$new(file.path(R.home("bin"), "Rscript"), c("-e", "Sys.sleep(120)"))
  on.exit(other$kill(), add = TRUE)
  arm <- function(...) {
    job <- .journal_new(id, .save_snapshot(s$path))
    job$pid <- other$get_pid()
    job$created <- .proc_created(job$pid)
    job <- utils::modifyList(job, list(...), keep.null = TRUE)
    saveRDS(job, journal, compress = FALSE)
    cat("# half a save\n", file = yml, append = TRUE)
    job
  }
  cond <- function(expr) tryCatch(expr, tflplanner_save_unfinished = function(e) e)

  job <- arm()
  e <- cond(open_study(id))
  expect_identical(e$state, "running")
  expect_match(conditionMessage(e), "being saved now")
  expect_identical(cond(save_study(s))$state, "running")
  expect_identical(cond(run_batch(s, "ard"))$state, "running")
  expect_identical(cond(reload_from_spec(id))$state, "running")
  expect_identical(cond(register_study(s$path))$state, "running")
  expect_false(identical(journal_files(s$path), before))
  writeBin(job$files[["study.yml"]], yml)

  # another computer's, ten minutes old: nothing is put back, the opening
  # stops with who saves and from when it opens
  job <- arm(host = "elsewhere")
  Sys.setFileTime(journal, Sys.time() - 600)
  e <- cond(open_study(id))
  expect_identical(e$state, "unknown")
  for (part in c(job$user, "elsewhere", job$started)) {
    expect_match(conditionMessage(e), part, fixed = TRUE)
  }
  expect_match(conditionMessage(e), "opened from [0-9]{2}:[0-9]{2}[.]")
  expect_identical(cond(save_study(s))$state, "unknown")
  expect_true(file.exists(journal))
  expect_false(identical(journal_files(s$path), before))
  # two hours old: ended
  Sys.setFileTime(journal, Sys.time() - 7200)
  expect_message(open_study(id), "changes are lost")
  expect_identical(journal_files(s$path), before)
  expect_false(file.exists(journal))

  # this computer's, two hours old, its process there: never by age
  job <- arm()
  Sys.setFileTime(journal, Sys.time() - 7200)
  expect_identical(cond(open_study(id))$state, "running")
  writeBin(job$files[["study.yml"]], yml)
  unlink(journal)

  # the pid now another process's: ended (its state file not one of here:
  # put back all the same)
  job <- arm(created = .proc_created(other$get_pid()) - 100,
             state = file.path(home, "elsewhere", "state.json"))
  expect_identical(cond(run_batch(s, "ard"))$state, "dead")
  expect_message(open_study(id), "did not finish")
  expect_identical(journal_files(s$path), before)

  # this computer started again since (another start, another process with
  # the number): ended at once; its clock set meanwhile: still going on
  m <- .this_machine()
  now <- .proc_created(other$get_pid())
  job <- arm(boot = m$boot - 5000, created = now - 4000)
  expect_message(open_study(id), "did not finish")
  expect_identical(journal_files(s$path), before)
  job <- arm(boot = m$boot - 500, created = now - 500)
  expect_identical(cond(open_study(id))$state, "running")
  writeBin(job$files[["study.yml"]], yml)
  unlink(journal)

  # another computer's, with a home of its own at the same path as here: the
  # state here is not that save's, so it is not taken for finished
  arm(host = "elsewhere")
  Sys.setFileTime(journal, Sys.time() - 7200)
  st <- .state_file(id, home)
  cat("\n", file = st, append = TRUE)
  expect_message(open_study(id), "changes are lost")
  expect_identical(journal_files(s$path), before)

  # this process's own pid: going on only while it saves
  arm(pid = Sys.getpid(), created = .proc_created(Sys.getpid()))
  .saving[[.journal_key(s$path)]] <- TRUE
  expect_identical(.save_unfinished(s$path)$state, "running")
  rm(list = .journal_key(s$path), envir = .saving)
  expect_identical(.save_unfinished(s$path)$state, "dead")
  suppressMessages(open_study(id))
  expect_identical(journal_files(s$path), before)

  # a finished save's record that could not be removed, its process alive:
  # finished for everyone, on another computer too, and nothing is said
  for (host in c(Sys.info()[["nodename"]], "elsewhere")) {
    job <- arm(host = host)
    writeBin(job$files[["study.yml"]], yml)
    local({
      local_mocked_bindings(.journal_remove = function(...) FALSE)
      .journal_done(s$path, job)
    })
    expect_true(file.exists(journal))
    expect_identical(.save_unfinished(s$path)$state, "done")
    expect_message(open_study(id), NA)
    expect_false(file.exists(journal))
    expect_identical(journal_files(s$path), before)
  }

  # an R started from the app waits for a save going on
  job <- arm()
  writeBin(job$files[["study.yml"]], yml)
  expect_error(.wait_saved(s$path, secs = 0), class = "tflplanner_save_unfinished")
  local({
    asked <- 0L
    local_mocked_bindings(.check_unfinished_save = function(root) {
      asked <<- asked + 1L
      if (asked == 1L) stop(.unfinished_condition(root, list(state = "running", job = job)))
      unlink(journal)
    })
    expect_null(.wait_saved(s$path))
    expect_identical(asked, 2L)
  })

  # a save that changes nothing writes its number in the state too
  suppressMessages(save_study(suppressMessages(open_study(id))))
  one <- .read_state(id, home)$save
  suppressMessages(save_study(suppressMessages(open_study(id))))
  expect_false(identical(.read_state(id, home)$save, one))
  before <- journal_files(s$path)

  # a record that does not read: the opening and the save stop, naming it
  writeLines("not a journal", journal)
  e <- cond(open_study(id))
  expect_identical(e$state, "unreadable")
  expect_match(conditionMessage(e), ".tflplanner-saving.rds", fixed = TRUE)
  expect_identical(cond(save_study(s))$state, "unreadable")
  expect_identical(journal_files(s$path), before)
  expect_identical(readLines(journal), "not a journal")
})

test_that("a journal naming a file outside the study is not used", {
  expect_true(.journal_paths_ok(c("study.yml", "spec/outputs/T-1.yml", "programs/tfl/t.R")))
  for (bad in c("../x", "spec/../../x", "/etc/x", "data/adam/x", ".tflplanner-saving.rds")) {
    expect_false(.journal_paths_ok(bad), info = bad)
  }
})

test_that("the app says a save it cannot tell has ended, and keeps the study open", {
  skip_on_cran()
  home <- local_home()
  two_studies()
  s2 <- file.path(home, "ws", "S2")
  journal <- file.path(s2, ".tflplanner-saving.rds")
  job <- .journal_new("S2", .save_snapshot(s2))
  job$host <- "elsewhere"
  saveRDS(job, journal, compress = FALSE)
  cat("# half a save\n", file = file.path(s2, "study.yml"), append = TRUE)
  left <- journal_files(s2)
  suppressWarnings(shiny::testServer(server_for("S1"), {
    session$setInputs(studies_rows_selected = 2L, open_study = 1L)
    expect_equal(session$userData$rv$study$meta$study_id, "S1")
  }))
  expect_true(file.exists(journal))
  expect_identical(journal_files(s2), left)
})

test_that("a save names the file it cannot write, and writes over none it cannot copy", {
  skip_on_cran()
  local_home()
  home <- getOption("tflplanner.home")
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  journal <- file.path(s$path, ".tflplanner-saving.rds")
  edited <- s
  edited$planner <- .spec_ensure(add_output(s$planner, "T-NEW-1", type = "table"))
  toc <- file.path(s$path, "spec/toc.yml")
  Sys.chmod(toc, "444")
  on.exit(Sys.chmod(toc, "644"), add = TRUE)
  skip_if(file.access(toc, 2L) == 0L, "written all the same (root)")
  before <- journal_files(s$path)
  expect_error(suppressMessages(save_study(edited)), "Could not write spec/toc[.]yml: ")
  expect_identical(journal_files(s$path), before)
  expect_false(file.exists(journal))
  Sys.chmod(toc, "644")

  # a program edited by hand, no copy of it possible
  prog <- file.path(s$path, "programs/tfl/F-14-2-1.R")
  cat("# by hand\n", file = prog, append = TRUE)
  unlink(file.path(s$path, "programs/.edited"), recursive = TRUE)
  writeLines("x", file.path(s$path, "programs/.edited"))
  before <- journal_files(s$path)
  expect_error(suppressMessages(save_study(edited)),
               "Could not keep a copy of programs/tfl/F-14-2-1[.]R ")
  expect_identical(journal_files(s$path), before)
  expect_false(file.exists(journal))
})

test_that("a save whose journal is taken away stops and leaves the files as they are", {
  skip_on_cran()
  local_home()
  home <- getOption("tflplanner.home")
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  journal <- file.path(s$path, ".tflplanner-saving.rds")
  state <- file.path(home, "state", s$meta$study_id, "state.json")
  edited <- s
  edited$planner <- .spec_ensure(add_output(s$planner, "T-NEW-1", type = "table"))
  before <- journal_files(s$path)
  was <- unname(tools::md5sum(state))
  # another session puts the files back after the first program is written
  local({
    hit <- FALSE
    local_mocked_bindings(.save_step = function(name) {
      if (name != "program" || hit) return(invisible())
      hit <<- TRUE
      .save_recover(s$path, .journal_read(s$path))
    })
    expect_error(suppressMessages(save_study(edited)), "still unsaved",
                 class = "tflplanner_save_overtaken")
  })
  expect_identical(journal_files(s$path), before)
  expect_identical(unname(tools::md5sum(state)), was)
  expect_false(file.exists(journal))
  # another save's journal there instead: not touched, nothing rolled back
  local({
    local_mocked_bindings(.save_step = function(name) {
      if (name != "setup") return(invisible())
      job <- .journal_read(s$path)
      job$id <- "other"
      job$pid <- 1L
      saveRDS(job, journal, compress = FALSE)
    })
    expect_error(suppressMessages(save_study(edited)), class = "tflplanner_save_overtaken")
  })
  expect_identical(.journal_read(s$path)$id, "other")
  expect_identical(unname(tools::md5sum(state)), was)
  expect_false(identical(journal_files(s$path), before))
})

test_that("in the app a save stopped that way leaves the study unsaved", {
  test_frame <- environment()
  skip_on_cran()
  home <- local_home()
  two_studies()
  s1 <- file.path(home, "ws", "S1")
  state <- .state_file("S1", getOption("tflplanner.home"))
  was <- NULL
  suppressWarnings(shiny::testServer(server_for("S1"), {
    session$setInputs(target = "A", process_code = "a <- 1")
    session$setInputs(process_code = "a <- 10")
    was <<- unname(tools::md5sum(state))
    local_mocked_bindings(.save_step = function(name) {
      if (name == "setup") unlink(file.path(s1, ".tflplanner-saving.rds"))
    }, .env = test_frame)
    session$setInputs(save = 1L)
    expect_true(session$userData$dirty())
    expect_identical(unname(tools::md5sum(state)), was)
  }))
})
