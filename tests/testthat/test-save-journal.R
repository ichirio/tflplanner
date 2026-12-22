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
# "open") and is killed at the point `step` (its `n`th time)
journal_child <- function(home, id, what, step, n = 1L) {
  script <- tempfile(fileext = ".R")
  on.exit(unlink(script), add = TRUE)
  writeLines(c(
    "a <- commandArgs(TRUE)",
    "options(tflplanner.home = a[1L], tflplanner.check_updates = FALSE)",
    "suppressMessages(library(tflplanner))",
    "hits <- 0L",
    "assignInNamespace(\".save_step\", function(name) {",
    "  if (name != a[4L]) return(invisible())",
    "  hits <<- hits + 1L",
    "  if (hits >= as.integer(a[5L])) { cat(\"CUT\\n\"); tools::pskill(Sys.getpid(), tools::SIGKILL); Sys.sleep(60) }",
    "}, \"tflplanner\")",
    "s <- suppressMessages(open_study(a[2L]))",
    "if (a[3L] == \"save\") {",
    "  p <- s$planner",
    "  p <- add_output(p, \"T-NEW-1\", type = \"table\")",
    "  p <- remove_output(p, \"L-16-2-7\")",
    "  s$planner <- tflplanner:::.spec_ensure(p)",
    "  s <- suppressMessages(save_study(s))",
    "}",
    "cat(\"END\\n\")"), script)
  r <- processx::run(file.path(R.home("bin"), "Rscript"), c(script, home, id, what, step, n),
                     env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
                     error_on_status = FALSE, stderr_to_stdout = TRUE)
  r$stdout
}

test_that("a save cut at any point is put back at the next open, or is the finished save", {
  skip_on_cran()
  local_home()
  home <- getOption("tflplanner.home")
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  id <- s$meta$study_id
  root <- s$path
  # (a file with CRLF ends and non-ASCII text: it comes back byte for byte)
  note <- file.path(root, "note.txt")
  writeBin(c(charToRaw("a\r\n"), as.raw(c(0xc3, 0xa9, 0x0d, 0x0a))), note)
  before <- journal_files(root)
  journal <- file.path(root, ".tflplanner-saving.rds")
  reopen <- function() suppressMessages(open_study(id))

  for (step in c("journal tmp", "armed", "spec file", "program", "ard", "setup", "before commit")) {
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
  unlink(file.path(root, ".unfinished-save"), recursive = TRUE)
  out <- journal_child(home, id, "open", "recover", 2L)
  expect_match(out, "CUT")
  expect_true(file.exists(journal))
  expect_message(open_study(id), "did not finish")
  expect_identical(journal_files(root), before)
  kept <- list.files(file.path(root, ".unfinished-save"), "^note[.]txt$", recursive = TRUE,
                     full.names = TRUE)
  expect_true(any(vapply(kept, function(f) identical(readLines(f), "edited after the crash"), NA)))

  # after the commit the folder holds the finished save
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
  for (step in c("committed", "state tmp")) {
    h <- tempfile("tflplanner-after")
    dir.create(file.path(h, "s"), recursive = TRUE)
    expect_true(file.copy(root, file.path(h, "s"), recursive = TRUE, copy.date = TRUE))
    copy <- file.path(h, "s", basename(root))
    suppressMessages(register_study(copy, home = h))
    state <- file.path(h, "state", id, "state.json")
    was <- unname(tools::md5sum(state))
    out <- journal_child(h, id, "save", step)
    expect_match(out, "CUT", info = step)
    expect_false(file.exists(file.path(copy, ".tflplanner-saving.rds")), info = step)
    expect_identical(unname(tools::md5sum(state)), was, info = step)
    suppressMessages(open_study(id, home = h))
    expect_identical(journal_saved_files(copy), uncut, info = step)
    unlink(h, recursive = TRUE)
  }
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
  # the files put back by another session while it was being saved
  local({
    local_mocked_bindings(.save_step = function(name) if (name == "before commit") unlink(journal))
    expect_error(suppressMessages(save_study(edited)), "put back by another session")
  })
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
  # (committed before: the folder keeps the finished save)
  expect_false(file.exists(journal))
  expect_false(identical(journal_files(s$path), before))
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
  expect_error(.restore_unfinished_save(s$path), class = "tflplanner_save_unfinished")
  expect_false(identical(journal_files(s$path), before))
  writeBin(job$files[["study.yml"]], yml)

  # another computer: unknown; put back only when asked
  job <- arm(host = "elsewhere")
  e <- cond(open_study(id))
  expect_identical(e$state, "unknown")
  expect_true(file.exists(journal))
  expect_message(.restore_unfinished_save(s$path, e$job), "did not finish")
  expect_identical(journal_files(s$path), before)
  expect_false(file.exists(journal))

  # the pid now another process's: ended
  job <- arm(created = .proc_created(other$get_pid()) - 100)
  expect_identical(cond(run_batch(s, "ard"))$state, "dead")
  expect_message(open_study(id), "did not finish")
  expect_identical(journal_files(s$path), before)

  # this process's own pid: going on only while it saves
  arm(pid = Sys.getpid(), created = .proc_created(Sys.getpid()))
  .saving[[.journal_key(s$path)]] <- TRUE
  expect_identical(.save_unfinished(s$path)$state, "running")
  rm(list = .journal_key(s$path), envir = .saving)
  expect_identical(.save_unfinished(s$path)$state, "dead")
  suppressMessages(open_study(id))
  expect_identical(journal_files(s$path), before)

  # a journal that does not read: named, left; a save keeps it aside
  writeLines("not a journal", journal)
  expect_message(open_study(id), "cannot be read")
  expect_true(file.exists(journal))
  suppressMessages(save_study(open_study(id)))
  expect_false(file.exists(journal))
  expect_length(list.files(file.path(s$path, ".unfinished-save"), "^unreadable-"), 1L)
})

test_that("a journal naming a file outside the study is not used", {
  expect_true(.journal_paths_ok(c("study.yml", "spec/outputs/T-1.yml", "programs/tfl/t.R")))
  for (bad in c("../x", "spec/../../x", "/etc/x", "data/adam/x", ".tflplanner-saving.rds")) {
    expect_false(.journal_paths_ok(bad), info = bad)
  }
})

test_that("the app asks before it puts back a save of another computer, then opens the study", {
  skip_on_cran()
  home <- local_home()
  two_studies()
  s2 <- file.path(home, "ws", "S2")
  journal <- file.path(s2, ".tflplanner-saving.rds")
  before <- journal_files(s2)
  job <- .journal_new("S2", .save_snapshot(s2))
  job$host <- "elsewhere"
  saveRDS(job, journal, compress = FALSE)
  cat("# half a save\n", file = file.path(s2, "study.yml"), append = TRUE)
  suppressWarnings(shiny::testServer(server_for("S1"), {
    session$setInputs(studies_rows_selected = 2L, open_study = 1L)
    expect_equal(session$userData$rv$study$meta$study_id, "S1")
    expect_true(file.exists(journal))
    suppressMessages(session$setInputs(unfinished_restore = 1L))
    expect_equal(session$userData$rv$study$meta$study_id, "S2")
  }))
  expect_false(file.exists(journal))
  expect_identical(journal_files(s2), before)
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
