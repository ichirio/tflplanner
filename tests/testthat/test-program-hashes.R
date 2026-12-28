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
  .own_common$study <- NULL
  for (e in list(.code_spec_cache, .hand_over_cache)) rm(list = ls(e, all.names = TRUE), envir = e)
  assign("kept", NULL, envir = asNamespace("tflspec")$.ard_inner_memo)
  for (e in list(.program_cache, .ard_prog_cache, .put_cache, .state_cache, .batch_cache)) {
    rm(list = ls(e, all.names = TRUE), envir = e)
  }
  .code_hash_flush()
  builds <- .code_hash_rec$builds
  rm(list = ls(.code_hash_rec, all.names = TRUE), envir = .code_hash_rec)
  .code_hash_rec$builds <- builds
  invisible()
}

# The files a save writes, their bytes by md5 (study.yml without the time
# it was saved)
hashes_files <- function(root) {
  f <- list.files(root, recursive = TRUE, all.files = TRUE)
  f <- f[grepl("^(spec|programs)/|^study\\.yml$", f) & !grepl("(^|/)\\.edited/|^spec/\\.rejected/", f)]
  md5 <- stats::setNames(unname(tools::md5sum(file.path(root, f))), f)
  yml <- readLines(file.path(root, "study.yml"), encoding = "UTF-8", warn = FALSE)
  md5[["study.yml"]] <- paste(yml[!startsWith(yml, "updated:")], collapse = "\n")
  md5[order(names(md5))]
}

# The short title changed by one character and saved as the app saves
# (merged with the study as opened, the widths filled).  `count()`: the
# programs made.  The save's result.
hashes_title_save <- function(id) {
  s <- open_study(id)
  st <- s
  st$meta$short_title <- paste0(s$meta$short_title %||% "", "X")
  suppressMessages(save_study(st, base = s, fill_widths = TRUE))
}

hashes_counting <- function(env = parent.frame()) {
  n <- new.env()
  prog <- program_code
  ard <- ard_program_code
  testthat::local_mocked_bindings(
    program_code = function(...) {
      n$report <- (n$report %||% 0L) + 1L
      prog(...)
    },
    ard_program_code = function(...) {
      n$ard <- (n$ard %||% 0L) + 1L
      ard(...)
    },
    .env = env)
  function() c(report = n$report %||% 0L, ard = n$ard %||% 0L)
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

# Under covr each process with the package writes what it ran into the
# library's folder when it ends, one an earlier test started too.  The library
# has changed then, and the record rightly no longer stands for it: what is
# left of the test asks for a record that stands.  `libs`: hashes_libs()
# when the record was made.
hashes_libs <- function() file.mtime(.libPaths())
hashes_skip_new_library <- function(libs) {
  skip_if(identical(Sys.getenv("R_COVR"), "true") && !identical(hashes_libs(), libs),
          "covr wrote into the library meanwhile")
}

test_that("a new session's first save makes no program and writes the same files as without the record", {
  skip_on_cran()
  local_home()
  count <- hashes_counting()
  s <- hashes_new_copy()
  hashes_no_defs(s$path)
  .use_study(s$path)
  skip_if(is.null(.code_hash_env()), "tflplanner, tflspec or rtfreporter has no build time (load_all())")
  # without a record (its file removed): every program made to compare it
  hashes_fresh()
  unlink(file.path(tflplanner_home(), "cache"), recursive = TRUE)
  n0 <- count()
  libs <- hashes_libs()
  without <- hashes_title_save(s$meta$study_id)
  made <- count() - n0
  expect_gt(made[["report"]], 10L)
  expect_gt(made[["ard"]], 0L)
  files_without <- hashes_files(s$path)
  # the record that save left
  expect_length(list.files(file.path(tflplanner_home(), "cache", "programs")), 1L)
  # the same study again, the same edit, in a new session with the record
  s <- hashes_new_copy(s)
  hashes_no_defs(s$path)
  hashes_fresh()
  n0 <- count()
  with <- hashes_title_save(s$meta$study_id)
  made <- count() - n0
  expect_identical(hashes_files(s$path), files_without)
  expect_identical(with$files$status, without$files$status)
  expect_identical(basename(with$files$file), basename(without$files$file))
  hashes_skip_new_library(libs)
  expect_identical(made, c(report = 0L, ard = 0L))
})

test_that("a figure's packages are recorded with its checksum; a record without them asks its program once", {
  skip_on_cran()
  local_home()
  s <- hashes_new_copy()
  .use_study(s$path)
  skip_if(is.null(.code_hash_env()), "tflplanner, tflspec or rtfreporter has no build time (load_all())")
  p <- s$planner
  # (every figure: its program says its packages)
  cards <- Filter(function(id) identical(report_info(p, id)$type, "figure"),
                  as.character(p$outputs$output_id))
  expect_gt(length(cards), 0L)
  id <- cards[1L]
  n <- 0L
  prog <- program_code
  local_mocked_bindings(program_code = function(p, output_id, ...) {
    n <<- n + 1L
    c(prog(p, output_id, ...), if (identical(output_id, id)) "p <- ggsurvfit(fit)")
  })
  hashes_fresh()
  libs <- hashes_libs()
  .program_hash_last(p, id)
  expect_true("ggsurvfit" %in% .fig_setup_libs(p))
  # a new session with the record: the same, no program made
  hashes_fresh()
  n <- 0L
  expect_true("ggsurvfit" %in% .fig_setup_libs(p))
  hashes_skip_new_library(libs)
  expect_identical(n, 0L)
  # a record of an earlier version, the checksum with no packages: not known,
  # so each program is made once
  f <- .code_hash_file()
  e <- readRDS(f)
  expect_true(id %in% names(e))
  saveRDS(e[!endsWith(names(e), " libs")], f)
  hashes_fresh()
  expect_true("ggsurvfit" %in% .fig_setup_libs(p))
  expect_identical(n, length(cards))
  expect_true("ggsurvfit" %in% .fig_setup_libs(p))
  expect_identical(n, length(cards))
})

test_that("a program edited by hand is written again whatever the record says", {
  skip_on_cran()
  local_home()
  s <- hashes_new_copy()
  .use_study(s$path)
  skip_if(is.null(.code_hash_env()), "tflplanner, tflspec or rtfreporter has no build time (load_all())")
  hashes_fresh()
  hashes_title_save(s$meta$study_id)
  lay <- study_layout()
  id <- s$planner$outputs$output_id[1L]
  rep_f <- file.path(s$path, lay[["programs_tfl"]], report_info(s$planner, id)$program)
  ard_f <- list.files(file.path(s$path, lay[["programs_ard"]]), "^[TFL]-.*\\.R$", full.names = TRUE)[1L]
  for (f in c(rep_f, ard_f)) {
    expect_true(file.exists(f))
    cat("# by hand\n", file = f, append = TRUE)
  }
  hashes_fresh()
  out <- hashes_title_save(s$meta$study_id)
  st <- stats::setNames(out$files$status, normalizePath(out$files$file, "/", mustWork = FALSE))
  expect_identical(unname(st[normalizePath(c(rep_f, ard_f), "/")]), c("rewritten", "rewritten"))
  for (f in c(rep_f, ard_f)) {
    expect_false(any(grepl("# by hand", readLines(f, warn = FALSE), fixed = TRUE)))
  }
})

test_that("the record keeps a few input md5s a program, the newest first, and its file whole", {
  local_home()
  local_code_context()
  .code_context$root <- file.path(tflplanner_home(), "a-study")
  builds <- .code_hash_rec$builds
  on.exit({
    rm(list = ls(.code_hash_rec, all.names = TRUE), envir = .code_hash_rec)
    .code_hash_rec$builds <- builds
  }, add = TRUE)
  rm(list = ls(.code_hash_rec, all.names = TRUE), envir = .code_hash_rec)
  .code_hash_rec$builds <- builds
  for (i in 1:5) .code_hash_put("T1", paste0("k", i), paste0("h", i))
  expect_identical(names(.code_hash_rec$entries$T1), c("k5", "k4", "k3"))
  expect_identical(.code_hash_get("T1", "k4"), "h4")
  expect_null(.code_hash_get("T1", "k1"))
  expect_null(.code_hash_get("T1", NULL))
  expect_null(.code_hash_get("T2", "k5"))
  .code_hash_flush()
  f <- .code_hash_file()
  expect_true(file.exists(f))
  expect_length(list.files(dirname(f)), 1L)
  # read back in a new session
  rm(list = setdiff(ls(.code_hash_rec, all.names = TRUE), "builds"), envir = .code_hash_rec)
  expect_identical(.code_hash_get("T1", "k5"), "h5")
  # a file that does not read: an empty record
  writeLines("not an rds", f)
  rm(list = setdiff(ls(.code_hash_rec, all.names = TRUE), "builds"), envir = .code_hash_rec)
  expect_null(.code_hash_get("T1", "k5"))
  # no study: nothing kept
  .code_context$root <- NULL
  expect_null(.code_hash_key("report", "T1", list()))
  expect_null(.code_hash_entries())
})

test_that("a program file's own checksum, only while its body has it", {
  f <- tempfile(fileext = ".R")
  on.exit(unlink(f), add = TRUE)
  expect_identical(.program_file_hash(f), NA_character_)
  .write_program(c("# ====", "#  Generated  : tflplanner, 2026-01-01", "# ====", "x <- 1"), f)
  h <- .program_file_hash(f)
  expect_match(h, "^[0-9a-f]{32}$")
  expect_identical(h, .body_hash(readLines(f)))
  cat("y <- 2\n", file = f, append = TRUE)
  expect_identical(.program_file_hash(f), NA_character_)
  writeLines("x <- 1", f)
  expect_identical(.program_file_hash(f), NA_character_)
})

test_that("an object's md5 works on R before 4.5 and leaves no file", {
  before <- list.files(tempdir())
  h <- .code_hash_md5(list("report", "t1", 1:3))
  expect_true(is.character(h) && length(h) == 1L && grepl("^[0-9a-f]{32}$", h))
  expect_identical(.code_hash_md5(list("report", "t1", 1:3)), h)
  expect_false(identical(.code_hash_md5(list("report", "t2", 1:3)), h))
  expect_identical(list.files(tempdir()), before)
})

test_that("an edit of the study's series copy writes the reports' programs again (review 2026-12-06, 1)", {
  skip_on_cran()
  local_home()
  s <- hashes_new_copy()
  .use_study(s$path)
  hashes_fresh()
  hashes_title_save(s$meta$study_id)
  # the study's look: the copy's style_table (its plan_cells' text for NA)
  f <- file.path(s$path, "spec", "series", "tflspec_v1", "templates", "style_table.yml")
  txt <- readLines(f, encoding = "UTF-8", warn = FALSE)
  expect_true(any(grepl('na: "-"}$', txt)))
  writeLines(sub('na: "-"}$', 'na: "n/a"}', txt), f, useBytes = TRUE)
  # the same session (its programs cached by their key), and a new one (the
  # record on disk): either way the tables' programs are written again
  for (fresh in c(FALSE, TRUE)) {
    if (fresh) {
      writeLines(txt, f, useBytes = TRUE)
      hashes_title_save(s$meta$study_id)
      writeLines(sub('na: "-"}$', 'na: "n/a"}', txt), f, useBytes = TRUE)
      hashes_fresh()
    }
    out <- hashes_title_save(s$meta$study_id)
    progs <- list.files(file.path(s$path, study_layout()[["programs_tfl"]]), "[.]R$", full.names = TRUE)
    has <- vapply(progs, function(p) any(grepl("n/a", readLines(p, warn = FALSE), fixed = TRUE)), NA)
    expect_true(any(has), info = paste("fresh:", fresh))
    expect_true(any(out$files$status %in% c("written", "rewritten") &
                      grepl("programs/tfl/.*[.]R$", out$files$file)), info = paste("fresh:", fresh))
  }
})

test_that("a session that only shows the reports' state leaves the record: the next makes no program", {
  skip_on_cran()
  local_home()
  count <- hashes_counting()
  s <- hashes_new_copy()
  hashes_no_defs(s$path)
  .use_study(s$path)
  skip_if(is.null(.code_hash_env()), "tflplanner, tflspec or rtfreporter has no build time (load_all())")
  hashes_fresh()
  unlink(file.path(tflplanner_home(), "cache"), recursive = TRUE)
  # (a session that ends without a save: its memory gone, nothing written
  # on the way out -- hashes_fresh() writes the record first, an app closed
  # does not)
  session_ends <- function() {
    .code_hash_rec$dirty <- FALSE
    hashes_fresh()
  }
  n0 <- count()
  libs <- hashes_libs()
  st1 <- study_status(open_study(s$meta$study_id))
  expect_gt((count() - n0)[["report"]], 10L)
  expect_length(list.files(file.path(tflplanner_home(), "cache", "programs")), 1L)
  session_ends()
  n0 <- count()
  st2 <- study_status(open_study(s$meta$study_id))
  expect_identical(st2, st1)
  hashes_skip_new_library(libs)
  expect_identical((count() - n0)[["report"]], 0L)
})

test_that("a program made on another platform is not one edited by hand", {
  code <- c("# ====", "#  Generated  : today", "# ====", "x <- \"caf\u00e9\"", "y <- 1")
  f <- withr::local_tempfile()
  # (its checksum: of lines that end in \n, or, one of an earlier version
  # on Windows, in \r\n; the file as either writes it)
  for (chk in c("\n", "\r\n")) for (eol in c("\n", "\r\n")) {
    body <- code[!grepl(.gen_line, code)]
    lines <- append(code, paste("#  Checksum   :", .md5_lines(body, chk)), 2L)
    writeBin(charToRaw(paste0(enc2utf8(lines), eol, collapse = "")), f)
    expect_identical(.program_state_read(f, .body_hash(code)), "current")
    expect_identical(.program_state_file(readLines(f, encoding = "UTF-8"), .md5_lines(body, chk)), "current")
    expect_identical(.program_file_hash(f), .body_hash(code))
    expect_identical(.ard_program_state(code, f), "current")
    writeBin(charToRaw(paste0(enc2utf8(c(lines, "z <- 2")), eol, collapse = "")), f)
    expect_identical(.program_state_read(f, .body_hash(code)), "edited")
    expect_identical(.program_file_hash(f), NA_character_)
  }
})

test_that("an md5 worked out in memory is the md5 of the file the bytes or lines were written to", {
  # (each line ended by \n, whatever the platform)
  lines <- c("# a program", "x <- \"caf\u00e9\"", "", "y <- 1 # two\nlines", "z <- \"\u65e5\u672c\"")
  f <- withr::local_tempfile()
  writeBin(charToRaw(paste0(enc2utf8(lines), "\n", collapse = "")), f)
  expect_identical(.md5_lines(lines), unname(tools::md5sum(f)))
  expect_identical(.body_hash(c(lines, "#  Generated  : today")), unname(tools::md5sum(f)))
  b <- serialize(list(a = 1, b = "x"), NULL, xdr = FALSE)
  writeBin(b, f)
  expect_identical(.md5_raw(b), unname(tools::md5sum(f)))
  # (an R without md5sum(bytes =): the file route, the same md5)
  was <- .code_hash_rec$bytes
  on.exit(.code_hash_rec$bytes <- was, add = TRUE)
  .code_hash_rec$bytes <- FALSE
  expect_identical(.md5_raw(b), unname(tools::md5sum(f)))
  writeBin(charToRaw(paste0(enc2utf8(lines), "\n", collapse = "")), f)
  expect_identical(.md5_lines(lines), unname(tools::md5sum(f)))
})

test_that("a cold record: the programs' states are worked out in an R process of its own, then read from the record (#1204)", {
  skip_on_cran()
  # (testthat sorts as C does; the environment, which that R process gets,
  # says another locale where there is one, as on macOS)
  if (any(grepl("^en_US[.](utf8|UTF-8)$", suppressWarnings(tryCatch(system2("locale", "-a", stdout = TRUE, stderr = FALSE),
                                                                    error = function(e) ""))))) {
    withr::local_envvar(LC_COLLATE = "en_US.UTF-8")
  }
  local_home()
  s <- hashes_new_copy()
  hashes_no_defs(s$path)
  .use_study(s$path)
  skip_if(is.null(.code_hash_env()), "tflplanner, tflspec or rtfreporter has no build time (load_all())")
  hashes_fresh()
  unlink(file.path(tflplanner_home(), "cache"), recursive = TRUE)
  .use_study(s$path)
  expect_false(.runs_state_warm(s$planner))
  env <- .code_hash_env()
  px <- .runs_state_bg_start(s)
  skip_if(is.null(px), "no R process could be started")
  expect_true(.runs_state_bg_running(s$path))
  # (a second start while it works: none)
  expect_null(.runs_state_bg_start(s))
  px$wait(180000)
  expect_identical(px$get_exit_status(), 0L, info = paste(readLines(file.path(dirname(px$get_cmdline()[4L]),
                                                                              "output.txt")), collapse = "\n"))
  # ended: taken off, the record read again -- it vouches for the reports
  expect_false(.runs_state_bg_running(s$path))
  # (covr writes what the process ran into the library's folder when it ends:
  # the library has changed then, and the record no longer stands for it)
  skip_on_covr()
  .use_study(s$path)
  # (not warm: did what the programs are made from change here meanwhile, or
  # was it another in the process?)
  expect_true(.runs_state_warm(s$planner), info = paste(utils::capture.output({
    print(all.equal(env, .code_hash_env()))
    print(env[c("builds", "r", "locale", "libs")])
    print(lapply(.code_hash_entries(), names))
  }), collapse = "\n"))
  # a warm record: none started
  expect_null(.runs_state_bg_start(s))
})

test_that("a record another process wrote is taken in, the session's own entries kept (#1204)", {
  local_home()
  f <- file.path(tflplanner_home(), "cache", "programs", "x.rds")
  dir.create(dirname(f), recursive = TRUE)
  old <- as.list(.code_hash_rec)
  on.exit({
    rm(list = ls(.code_hash_rec, all.names = TRUE), envir = .code_hash_rec)
    for (n in names(old)) assign(n, old[[n]], envir = .code_hash_rec)
  }, add = TRUE)
  .code_hash_rec$file <- f
  .code_hash_rec$entries <- list(A = list(k1 = "mine"))
  .code_hash_rec$dirty <- TRUE
  saveRDS(list(A = list(k1 = "theirs", k0 = "old"), B = list(k2 = "b")), f)
  .code_hash_take_file()
  e <- readRDS(f)
  expect_identical(e$A$k1, "mine")
  expect_identical(e$A$k0, "old")
  expect_identical(e$B$k2, "b")
  expect_identical(.code_hash_rec$entries, e)
})

test_that("each ARD program from its report's own rows: the same text; one report's analysis edited makes its program alone (#1203 G3)", {
  skip_on_cran()
  local_home()
  s <- hashes_new_copy()
  p <- s$planner
  .use_study(s$path)
  lists <- .study_codelists(p)
  ids <- .ard_report_ids(p)
  expect_gt(length(ids), 3L)
  spec <- .ard_hand_over(p)
  own_lists <- .ard_rows_by_report(lists)
  for (id in ids) {
    expect_identical(.ard_program_or_stop(spec, id, s$path, own_lists(id)),
                     .ard_program_or_stop(spec, id, s$path, lists))
  }
  hashes_fresh()
  libs <- hashes_libs()
  .code_hash_pass(.save_ard_programs(spec, s$path, lists, ids))
  # another definition for one report, in this session and in a new one
  count <- hashes_counting()
  edit <- function(text) {
    a <- p$ard
    i <- match(ids[2L], a$analyses$output_id)
    a$analyses$label[i] <- text
    q <- p
    q$ard <- a
    .ard_hand_over(q)
  }
  .code_hash_pass(.save_ard_programs(edit("An edited label"), s$path, lists, ids))
  made <- count()[["ard"]]
  hashes_fresh()
  .code_hash_pass(out <- .save_ard_programs(edit("Another label"), s$path, lists, ids))
  made <- c(made, count()[["ard"]])
  written <- basename(out$file[out$status != "unchanged"])
  expect_identical(written, .ard_prog_name(ids[2L]))
  expect_true(any(grepl("Another label", readLines(file.path(s$path, study_layout()[["programs_ard"]], written)),
                        fixed = TRUE)))
  hashes_skip_new_library(libs)
  expect_identical(made[1L], 1L)
  if (!is.null(.code_hash_env())) expect_identical(made[2L], 2L)
})

test_that("an own ARD function file edited: a save writes the ARD programs with the new fingerprint", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  id <- "T-14-1-1"
  f <- file.path(s$path, "programs", "ard", "functions", "ard_cv_geomean.R")
  expect_true(file.exists(f))
  prog <- file.path(s$path, "programs", "ard", paste0(id, ".R"))
  # (the fingerprints the app takes as current: the definition with the study's lists, SR1389, and the ones before it)
  accepted <- function(s) .ard_hash_accepted(s, id)
  written <- function() sub('.*definition = "([^"]+)".*', "\\1", grep("definition = ", readLines(prog), value = TRUE)[1L])
  s <- suppressMessages(save_study(s))
  h0 <- written()
  expect_true(h0 %in% accepted(s))
  cat("# a fix made outside the app\n", file = f, append = TRUE)
  # the edit makes the written fingerprint outdated: it is not among the current ones
  expect_false(h0 %in% accepted(s))
  suppressMessages(save_study(open_study(s$path)))
  expect_false(identical(written(), h0))
  expect_true(written() %in% accepted(s))
  # nothing edited since: nothing written
  t0 <- file.mtime(prog)
  suppressMessages(save_study(open_study(s$path)))
  expect_identical(file.mtime(prog), t0)
})

test_that("a report's ARD program is recorded for its key: a changed series file, data.yml, code list or library makes it again in a new session", {
  skip_on_cran()
  local_home()
  s <- hashes_new_copy()
  hashes_no_defs(s$path)
  .use_study(s$path)
  skip_if(is.null(.code_hash_env()), "tflplanner, tflspec or rtfreporter has no build time (load_all())")
  hashes_fresh()
  hashes_title_save(s$meta$study_id)
  recorded <- function(lists_of = NULL) {
    hashes_fresh()   # (a new session: nothing kept in memory)
    p <- open_study(s$meta$study_id)$planner
    ids <- .ard_report_ids(p)
    id <- ids[file.exists(file.path(s$path, study_layout()[["programs_ard"]], vapply(ids, .ard_prog_name, "")))][[1L]]
    obj <- .ard_hand_over(p)
    lo <- lists_of %||% .ard_rows_by_report(.study_codelists(p))
    .ard_program_recorded(obj, id, s$path, lo, .ard_src_md5(obj, id, s$path))
  }
  expect_true(recorded())
  # a library changed (the record's environment)
  with_mocked_bindings(expect_false(recorded()), .code_hash_env = function(...) list(changed = TRUE))
  # a code list changed
  p <- open_study(s$meta$study_id)$planner
  cl <- .study_codelists(p)
  if (is.data.frame(cl) && nrow(cl)) {
    if ("output_id" %in% names(cl)) cl$output_id <- NA_character_   # (rows of every report)
    cl[[names(cl)[ncol(cl)]]] <- paste0(as.character(cl[[names(cl)[ncol(cl)]]]), "x")
    expect_false(recorded(.ard_rows_by_report(cl)))
  }
  # a file of the series' copy (its methods, a template), the study's data
  # catalog (its sets, its populations), its settings (the rounding): changed one
  # after the other, each makes the program again; put back, it is recorded again
  series <- file.path(s$path, "spec", "series", list.files(file.path(s$path, "spec", "series"))[[1L]])
  tpl <- list.files(file.path(series, "templates"), full.names = TRUE)[[1L]]
  edits <- list(
    ard_methods = list(file.path(series, "ard_methods.yml"), function(x) c(x, "# changed by a test")),
    template = list(tpl, function(x) c(x, "# changed by a test")),
    data_yml = list(file.path(s$path, "spec", "data.yml"), function(x) c(x, "# changed by a test")),
    population = list(file.path(s$path, "spec", "data.yml"), function(x) {
      i <- grep("^populations:", x)[1L]
      x[i + 1L] <- paste0(x[i + 1L], " # changed by a test")
      x
    }),
    NULL)
  edits <- Filter(Negate(is.null), edits)
  for (nm in names(edits)) {
    f <- edits[[nm]][[1L]]
    skip_if_not(file.exists(f))
    was <- readBin(f, "raw", file.size(f))
    writeLines(edits[[nm]][[2L]](readLines(f, warn = FALSE)), f)
    expect_false(recorded(), info = nm)
    writeBin(was, f)
    expect_true(recorded(), info = nm)
  }
  # the study's setting (the rounding), changed in the planner, not yet saved
  # or saved: the key sees it
  p <- open_study(s$meta$study_id)$planner
  hashes_fresh()
  id <- .ard_report_ids(p)[file.exists(file.path(s$path, study_layout()[["programs_ard"]], vapply(.ard_report_ids(p), .ard_prog_name, "")))][[1L]]
  lists_of <- .ard_rows_by_report(.study_codelists(p))
  src <- .ard_src_md5(.ard_hand_over(p), id, s$path)
  expect_true(.ard_program_recorded(.ard_hand_over(p), id, s$path, lists_of, src))
  q <- set_study_settings(p, rounding = if (identical(p$spec$study$options$rounding, "r")) "sas" else "r")
  expect_false(.ard_program_recorded(.ard_hand_over(q), id, s$path, lists_of, src))
})

test_that("one save that changes a population's condition and one report gives the same files as the two edits saved in two sessions (tflplanner#1513, step 0)", {
  skip_on_cran()
  local_home()
  edit_pop <- function(p) {
    po <- ard_rows(p, "populations")
    i <- match("SAF", po$population_id)
    po$where[i] <- paste0(po$where[i], " & !is.na(USUBJID)")
    set_ard_rows(p, "populations", "", po)
  }
  edit_report <- function(p) set_page_cell(p, "page", "paper_size", .ard_report_ids(p)[[1L]], "a4")
  save_with <- function(id, edit) {
    s <- open_study(id)
    s$planner <- edit(s$planner)
    suppressMessages(suppressWarnings(save_study(s, base = open_study(id), fill_widths = TRUE)))
  }
  # both edits, one save
  s <- hashes_new_copy()
  hashes_no_defs(s$path)
  .use_study(s$path)
  hashes_fresh()
  save_with(s$meta$study_id, function(p) edit_report(edit_pop(p)))
  once <- hashes_files(s$path)
  # the same two edits, each saved in a session of its own
  s <- hashes_new_copy(s)
  hashes_no_defs(s$path)
  hashes_fresh()
  save_with(s$meta$study_id, edit_pop)
  hashes_fresh()
  save_with(s$meta$study_id, edit_report)
  expect_identical(hashes_files(s$path), once)
  # (the population's condition did reach the programs)
  expect_true(any(grepl("!is.na(USUBJID)", unlist(lapply(
    list.files(file.path(s$path, study_layout()[["programs_ard"]]), pattern = "[.]R$", full.names = TRUE), readLines, warn = FALSE)),
    fixed = TRUE)))
})
