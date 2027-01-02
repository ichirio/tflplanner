# Every test file of tests/testthat, in TEST_PROCS (default 4) R processes
# side by side, each file in exactly one of them.  The files are handed out
# from one queue, the biggest first: a worker takes the first file by moving
# its token from queue/ to its own folder (a rename is atomic, so no file goes
# to two workers).  Each file runs with testthat::test_file() on the installed
# package, as test_dir() runs it.  At the end: every failure (file, test,
# message), a line "N files, N checks, N failed, N errors, N skipped", and
# exit status 1 if anything failed or errored, a worker died, or a file has no
# result.  Run from the package's root:  Rscript .github/run-tests.R
# (Rscript .github/run-tests.R worker <dir> <id> is the worker.)
# Environment: TEST_PROCS (processes, default 4); TEST_FILES (only these files,
# names separated by spaces or commas; default every test-*.R);
# TEST_ERROR_WARNINGS=true (a warning that starts with "Error in " counts as a
# problem: an error of shiny's server under testServer() is only that);
# TEST_FILE_LIMIT (seconds one file may take, default 1800: a worker that is
# on a file longer is killed and the file named as a problem).

args <- commandArgs(TRUE)
pkg <- read.dcf("DESCRIPTION", fields = "Package")[1L, 1L]
tdir <- "tests/testthat"
script <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1L]))

# (a text with bytes that aren't valid UTF-8 is shown with <xx>: gsub() stops at it and the worker died)
one_line <- function(x) {
  x <- iconv(paste(x, collapse = " "), "", "UTF-8", sub = "byte")
  trimws(gsub("[\r\n\t]+", " | ", x))
}

# ---- a worker --------------------------------------------------------------
# (a function of its own, and the global environment empty before the first
# file: the tests see no variable of this script -- a test's `toupper(x)`
# once read this loop's `x`)
run_worker <- function(work, id, pkg, tdir, one_line) {
  force(work); force(id); force(pkg); force(tdir); force(one_line)
  rm(list = ls(globalenv(), all.names = TRUE), envir = globalenv())
  suppressMessages({
    library(testthat)
    library(pkg, character.only = TRUE)
  })
  options(Ncpus = 1L, testthat.progress.max_fails = Inf)
  # what a test file can leave behind in the worker: the folder, the options
  # and variables, the entries of the home folders, the connections
  snapshot <- function() {
    ls_dir <- function(d) if (nzchar(d) && dir.exists(d)) sort(list.files(d, all.files = TRUE, no.. = TRUE)) else character()
    list(wd = getwd(),
         opts = vapply(options(), function(o) paste(utils::capture.output(str(o, give.attr = FALSE)), collapse = " "), ""),
         env = Sys.getenv(),
         home = ls_dir(Sys.getenv("HOME")),
         data = ls_dir(Sys.getenv("R_USER_DATA_DIR")),
         config = ls_dir(Sys.getenv("R_USER_CONFIG_DIR")),
         conns = nrow(showConnections(all = TRUE)))
  }
  compare_snapshots <- function(a, b) {
    out <- character()
    if (!identical(a$wd, b$wd)) out <- c(out, sprintf("folder is now %s", b$wd))
    chg <- function(x, y) sort(unique(c(setdiff(names(y), names(x)), setdiff(names(x), names(y)),
                                         names(x)[names(x) %in% names(y) & x[names(x)] != y[names(x)]])))
    o <- chg(a$opts, b$opts)
    # (a package's options appear when it is first used: only ours, and the changed ones)
    o <- o[o %in% names(a$opts) | grepl("^(tflplanner|tflspec|rtfreporter)[.]", o)]
    if (length(o)) out <- c(out, paste("options changed:", paste(utils::head(o, 8L), collapse = ", ")))
    e <- chg(a$env, b$env)
    if (length(e)) out <- c(out, paste("variables changed:", paste(utils::head(e, 8L), collapse = ", ")))
    for (k in c("home", "data", "config")) {
      new <- setdiff(b[[k]], a[[k]])
      if (length(new)) out <- c(out, sprintf("new in %s: %s", k, paste(utils::head(new, 6L), collapse = ", ")))
    }
    if (b$conns > a$conns) out <- c(out, sprintf("connections %d -> %d", a$conns, b$conns))
    out
  }
  out <- file.path(work, paste0("result-", id, ".tsv"))
  mine <- file.path(work, paste0("claimed-", id))
  dir.create(mine, showWarnings = FALSE)
  say <- function(...) cat(paste(..., sep = "\t"), "\n", sep = "", file = out, append = TRUE)
  repeat {
    tok <- sort(list.files(file.path(work, "queue")))
    if (!length(tok)) break
    got <- NA_character_
    for (t in tok) {
      if (file.rename(file.path(work, "queue", t), file.path(mine, t))) {
        got <- t
        break
      }
    }
    if (is.na(got)) next
    f <- sub("^[0-9]+__", "", got)
    say("START", f, as.numeric(Sys.time()))
    before <- snapshot()
    t0 <- Sys.time()
    res <- tryCatch(
      testthat::test_file(file.path(tdir, f), reporter = "silent", package = pkg,
                          load_package = "installed", stop_on_failure = FALSE),
      error = function(e) e)
    secs <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")))
    if (inherits(res, "error")) {
      say("FILE-ERROR", f, secs, one_line(conditionMessage(res)))
      next
    }
    n <- 0L
    nf <- 0L
    ne <- 0L
    ns <- 0L
    # (what the worker holds when the file is done: the folder it is in, the
    # open files and connections -- for an error that names no file)
    state <- function() {
      fds <- if (dir.exists("/proc/self/fd")) length(list.files("/proc/self/fd")) else NA_integer_
      sprintf(" [wd=%s, open files=%s, connections=%d]", getwd(), fds, nrow(showConnections(all = TRUE)))
    }
    for (t in res) {
      # (the warnings that came before a failure often name the file or
      # the cause: the first three, 300 characters each)
      warned <- character()
      for (x in t$results) {
        n <- n + 1L
        if (inherits(x, "expectation_warning")) warned <- c(warned, substr(one_line(conditionMessage(x)), 1L, 300L))
        pre <- if (length(warned)) paste0(" [warnings before: ", paste(utils::head(warned, 3L), collapse = " // "), "]") else ""
        if (inherits(x, "expectation_failure")) {
          nf <- nf + 1L
          say("FAILED", f, t$test, if (length(x$srcref)) x$srcref[1L] else "", paste0(one_line(conditionMessage(x)), pre))
        } else if (inherits(x, "expectation_error")) {
          ne <- ne + 1L
          say("ERROR", f, t$test, if (length(x$srcref)) x$srcref[1L] else "", paste0(one_line(conditionMessage(x)), pre, state()))
        } else if (inherits(x, "expectation_skip")) {
          ns <- ns + 1L
          say("SKIPPED", f, t$test, "", one_line(sub("^Reason: ", "", conditionMessage(x))))
        } else if (identical(Sys.getenv("TEST_ERROR_WARNINGS"), "true") && inherits(x, "expectation_warning") &&
                   grepl("^Error in ", conditionMessage(x))) {
          say("HIDDEN", f, t$test, "", one_line(conditionMessage(x)))
        }
      }
    }
    # (what the file left in the worker, as a line, not a failure: the next
    # files in this process find it)
    left <- compare_snapshots(before, snapshot())
    if (length(left)) say("LEFT", f, "", "", paste(left, collapse = "; "))
    say("DONE", f, secs, n, nf, ne, ns)
  }
  quit(status = 0L)
}
if (length(args) && identical(args[1L], "worker")) run_worker(args[2L], args[3L], pkg, tdir, one_line)

# ---- the main process ------------------------------------------------------
nproc <- suppressWarnings(as.integer(Sys.getenv("TEST_PROCS", "4")))
if (is.na(nproc) || nproc < 1L) nproc <- 4L
files <- sort(list.files(tdir, "^test-.*[.][Rr]$"))
only <- Sys.getenv("TEST_FILES")
if (nzchar(only)) {
  only <- unique(strsplit(trimws(only), "[ ,\n]+")[[1L]])
  if (length(setdiff(only, files))) stop("no such test file: ", paste(setdiff(only, files), collapse = ", "))
  files <- sort(only)
}
if (!length(files)) stop("no test files in ", tdir)
# the known slow files first, in the order of .github/slow-tests.txt (one file
# name a line, the slowest first; a missing list or a file not in it is fine),
# then the rest, the biggest first (a file's size stands for its time)
slow <- if (file.exists(".github/slow-tests.txt")) trimws(readLines(".github/slow-tests.txt", warn = FALSE)) else character()
slow <- intersect(slow, files)
rest <- setdiff(files, slow)
files_q <- c(slow, rest[order(-file.size(file.path(tdir, rest)), rest)])

work <- tempfile("tests-par-")
dir.create(file.path(work, "queue"), recursive = TRUE)
for (i in seq_along(files_q)) file.create(file.path(work, "queue", sprintf("%05d__%s", i, files_q[i])))

if (!requireNamespace("processx", quietly = TRUE)) stop("processx is needed (testthat imports it)")
procs <- lapply(seq_len(nproc), function(i) {
  home <- file.path(work, paste0("home-", i))
  tmp <- file.path(work, paste0("tmp-", i))
  dir.create(home)
  dir.create(tmp)
  processx::process$new(
    file.path(R.home("bin"), "Rscript"), c("--no-init-file", script, "worker", work, as.character(i)),
    env = c("current", HOME = home, TMPDIR = tmp, TMP = tmp, TEMP = tmp, TESTTHAT_CPUS = "1",
            R_USER_CONFIG_DIR = file.path(home, "config"), R_USER_DATA_DIR = file.path(home, "data"),
            R_USER_CACHE_DIR = file.path(home, "cache")),
    stdout = file.path(work, paste0("worker-", i, ".log")), stderr = "2>&1")
})
cat(sprintf("%d test files, %d processes\n", length(files), nproc))

read_results <- function() {
  fs <- list.files(work, "^result-.*[.]tsv$", full.names = TRUE)
  lines <- unlist(lapply(fs, readLines, warn = FALSE))
  if (is.null(lines)) character() else lines
}
limit <- suppressWarnings(as.numeric(Sys.getenv("TEST_FILE_LIMIT", "1800")))
if (is.na(limit) || limit <= 0) limit <- 1800
# (12-28: the file whose heavy part takes 25 minutes on a quiet machine; to be split with step 7)
limit_of <- function(file) if (basename(file) %in% "test-card-table-edit.R") max(limit, 3600) else limit
timed_out <- character()
# the file a worker is on: its last START line when no DONE / FILE-ERROR follows
current <- function(i) {
  f <- file.path(work, paste0("result-", i, ".tsv"))
  if (!file.exists(f)) return(NULL)
  l <- readLines(f, warn = FALSE)
  if (!length(l)) return(NULL)
  p <- strsplit(l[length(l)], "\t", fixed = TRUE)[[1L]]
  if (identical(p[1L], "START")) list(file = p[2L], since = as.numeric(p[3L])) else NULL
}
printed <- character()
repeat {
  alive <- vapply(procs, function(p) p$is_alive(), NA)
  for (i in which(alive)) {
    cur <- current(i)
    if (!is.null(cur) && as.numeric(Sys.time()) - cur$since > limit_of(cur$file)) {
      procs[[i]]$kill()
      timed_out <- c(timed_out, sprintf("TIMEOUT: %s ran over %d s; its worker %d was killed", cur$file, as.integer(limit_of(cur$file)), i))
      cat(timed_out[length(timed_out)], "\n", sep = "")
    }
  }
  alive <- vapply(procs, function(p) p$is_alive(), NA)
  so_far <- read_results()
  done <- grep("^DONE\t", so_far, value = TRUE)
  for (l in done) {
    p <- strsplit(l, "\t", fixed = TRUE)[[1L]]
    if (!p[2L] %in% printed) {
      printed <- c(printed, p[2L])
      cat(sprintf("done %s: %s checks, %s failed, %s errors, %s skipped, %s s\n", p[2L], p[4L], p[5L], p[6L], p[7L], p[3L]))
      # (what failed, at once: a job cut off by its time limit has no summary)
      for (b in strsplit(grep("^(FAILED|ERROR|HIDDEN|LEFT)\t", so_far, value = TRUE), "\t", fixed = TRUE)) {
        if (!identical(b[2L], p[2L])) next
        if (identical(b[1L], "LEFT")) cat(sprintf("   left behind: %s\n", substr(b[5L], 1L, 1000L)))
        else cat(sprintf("   %s | %s (line %s): %s\n", b[1L], b[3L], b[4L], substr(b[5L], 1L, 1000L)))
      }
      flush(stdout())
    }
  }
  if (!any(alive)) break
  Sys.sleep(2)
}

dead <- which(vapply(procs, function(p) !identical(p$get_exit_status(), 0L), NA))
res <- strsplit(read_results(), "\t", fixed = TRUE)
kind <- vapply(res, `[`, "", 1L)
done <- res[kind == "DONE"]
done_files <- vapply(done, `[`, "", 2L)
num <- function(i) sum(vapply(done, function(p) as.numeric(p[i]), 0))
problems <- timed_out
for (p in res[kind %in% c("FAILED", "ERROR", "HIDDEN")]) {
  problems <- c(problems, sprintf("%s: %s | %s (line %s): %s", p[1L], p[2L], p[3L], p[4L], p[5L]))
}
for (p in res[kind == "FILE-ERROR"]) {
  problems <- c(problems, sprintf("FILE-ERROR: %s: %s", p[2L], p[4L]))
}
nores <- setdiff(files, done_files)
nores <- setdiff(nores, vapply(res[kind == "FILE-ERROR"], `[`, "", 2L))
for (f in nores) problems <- c(problems, paste("NO RESULT:", f))
for (i in dead) {
  problems <- c(problems, sprintf("WORKER %d DIED (exit status %s); its log:", i, procs[[i]]$get_exit_status()))
  lg <- file.path(work, paste0("worker-", i, ".log"))
  if (file.exists(lg)) problems <- c(problems, paste("   ", utils::tail(readLines(lg, warn = FALSE), 15L)))
}
if (length(problems)) {
  cat("\n==== problems ====\n")
  cat(paste0(problems, "\n"), sep = "")
}
summary_line <- sprintf("%d files, %d checks, %d failed, %d errors, %d skipped",
                        length(done), as.integer(num(4L)), as.integer(num(5L)), as.integer(num(6L)), as.integer(num(7L)))
cat("\n", summary_line, "\n", sep = "")
# (what was not run, by name and reason: a green run without this list says less than it seems)
skipped <- vapply(res[kind == "SKIPPED"], function(p) sprintf("SKIPPED: %s | %s | %s", p[2L], p[5L], p[3L]), "")
if (length(skipped)) cat("\n==== skipped ====\n", paste0(sort(skipped), "\n"), sep = "")
# (the job's summary page, when GitHub gives one)
gs <- Sys.getenv("GITHUB_STEP_SUMMARY")
if (nzchar(gs)) {
  cat(c("## Tests", summary_line, if (length(problems)) c("", "Problems:", problems)), file = gs, sep = "\n", append = TRUE)
}
quit(status = if (length(problems)) 1L else 0L)
