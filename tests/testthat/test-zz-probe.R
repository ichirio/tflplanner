# The programs' checksums kept between sessions (R/program_hashes.R, #749):
# a new session's first save makes no program it does not write, and writes
# the same files as without the record.

# A new R session as far as the save is concerned: every cache of the spec
# and the programs emptied, the record read again from its file
hashes_fresh <- function() {
  for (e in .spec_base_cache$entries) unlink(e$was$dir, recursive = TRUE)
  .spec_base_cache$entries <- NULL
  for (k in c("out", "p", "meta", "codelists")) .spec_sync_cache[[k]] <- NULL
  .ard_spec_cache$kept <- NULL
  for (e in list(.program_cache, .ard_prog_cache, .put_cache, .state_cache, .batch_cache)) {
    rm(list = ls(e, all.names = TRUE), envir = e)
  }
  .code_hash_flush()
  builds <- .code_hash_rec$builds
  rm(list = ls(.code_hash_rec, all.names = TRUE), envir = .code_hash_rec)
  .code_hash_rec$builds <- builds
  invisible()
}

hashes_new_copy <- function(old = NULL) {
  if (!is.null(old)) {
    unregister_study(old$meta$study_id)
    unlink(old$path, recursive = TRUE)
  }
  suppressMessages(sample_study_copy())
}

# (the study's programs without the record of their definitions beside
# them, so their states need the session's record -- what these tests are
# about; with it they need neither, test-study.R)
hashes_no_defs <- function(path) {
  unlink(file.path(path, "programs", "tfl", ".definitions.csv"))
}


test_that("probe: the record's key here and in a started R", {
  local_home()
  s <- hashes_new_copy()
  hashes_no_defs(s$path)
  .use_study(s$path)
  hashes_fresh()
  unlink(file.path(tflplanner_home(), "cache"), recursive = TRUE)
  .use_study(s$path)
  expect_false(.runs_state_warm(s$planner))
  ids <- utils::head(s$planner$outputs$output_id, 3L)
  look <- function() list(root = .code_context$root, home = tflplanner_home(), file = .code_hash_file(), env = .code_hash_env(),
    pk = .program_key(s$planner, ids[1L]), keys = vapply(ids, function(id) .code_hash_key("report", id, .program_key(s$planner, id)), ""),
    lib = .libPaths(), tmp = tempdir(), loc = Sys.getlocale())
  mine <- look(); mine$used <- mine$env
  tmp <- tempfile("probe"); dir.create(tmp)
  opts <- options()
  opts <- opts[grepl("^(tflplanner|tflspec|rtfreporter)[.]", names(opts)) & !vapply(opts, is.function, NA)]
  saveRDS(list(s = s, options = opts, ids = ids, look = deparse(look)), file.path(tmp, "in.rds"))
  writeLines(c("inp <- readRDS(commandArgs(TRUE)[1L])", "options(inp$options)", "loadNamespace(\"tflplanner\")",
    "x <- tryCatch({st <- tflplanner::study_status(inp$s); \"ok\"}, error = conditionMessage); print(x)",
    "e <- new.env(parent = asNamespace(\"tflplanner\")); e$s <- inp$s; e$ids <- inp$ids",
    "was <- tflplanner:::.code_hash_rec$env; tflplanner:::.use_study(inp$s$path)", "f <- eval(parse(text = inp$look), e)",
    "o <- tryCatch(f(), error = conditionMessage); if (is.list(o)) o$used <- was; saveRDS(o, commandArgs(TRUE)[2L])"), file.path(tmp, "x.R"))
  r <- processx::run(file.path(R.home("bin"), "Rscript"), c("--no-init-file", "--no-environ", file.path(tmp, "x.R"),
    file.path(tmp, "in.rds"), file.path(tmp, "out.rds")), wd = s$path, env = .child_r_env(), stderr_to_stdout = TRUE,
    error_on_status = FALSE)
  its <- if (file.exists(file.path(tmp, "out.rds"))) readRDS(file.path(tmp, "out.rds")) else "none"
  out <- character()
  say <- function(...) out <<- c(out, paste("PROBE", ...))
  say("status", r$status); for (l in strsplit(r$stdout, "\n")[[1L]]) say("out:", l)
  if (!is.list(its)) {
    say("its:", its)
  } else {
    say("same:", names(mine)[vapply(names(mine), function(n) identical(mine[[n]], its[[n]]), NA)])
    for (n in names(mine)) if (!identical(mine[[n]], its[[n]])) {
      for (l in utils::capture.output(print(all.equal(mine[[n]], its[[n]])))) say(n, l)
      if (is.character(mine[[n]])) { say(n, "here ", mine[[n]]); say(n, "there", its[[n]]) }
    }
    for (w in c("env", "used")) for (n in names(mine$env)) if (!identical(mine$env[[n]], its[[w]][[n]])) {
      say(w, n); for (l in utils::capture.output(utils::str(mine$env[[n]]), utils::str(its[[w]][[n]]))) say("  ", l)
    }
  }
  say("files", list.files(file.path(tflplanner_home(), "cache", "programs"), full.names = TRUE))
  # (said as a failure: the shard run shows only those)
  for (l in out) fail(l)
})
