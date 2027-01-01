# One fingerprint for an ARD built in the R console beside the app
# (tfl_build_ard(save = TRUE)) and the app's own: tflspec counts the study's
# rounding and its adam_meta (define.xml), so the app does too; an ARD
# recorded before that, with the fingerprint of the definition alone, is still
# the same definition, so still built (tflplanner#1336).  Fictional data:
# the sample study (a define.xml, a rounding) and cards::ADSL.

skip_on_cran()
skip_if_not("tfl_report_codelists" %in% getNamespaceExports("tflspec"))
skip_if_not("tfl_study_rounding" %in% getNamespaceExports("tflspec"))
skip_if_not(".adam_meta_used" %in% getNamespaceExports("tflspec"))
skip_if_not_installed("cards")

fp_home <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  withr::local_options(tflplanner.home = home, .local_envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "ws")))
  home
}

# the fingerprint of the definition alone: what the app recorded before
fp_legacy <- function(s, id) {
  tflspec::tfl_ard_spec_hash(structure(s$planner$ard, class = "tfl_ard_spec"), id,
                             dir = s$path, codelists = .study_codelists(s$planner))
}

fp_state <- function(s, id) {
  st <- ard_status(s)
  st$state[st$output_id == id]
}

# the ARD of `id` built as the console does, the study read again
fp_console_build <- function(s, id) {
  suppressMessages(tflspec::tfl_build_ard(s$planner$spec$study, dir = s$path,
                                          output_id = id, save = TRUE))
}

# the record of `id`'s ARD says it was made from `hash`
fp_record_as <- function(s, id, hash) {
  r <- .read_ard_status(s)
  r <- r[r$output_id == id, , drop = FALSE]
  r$definition <- hash
  .write_ard_record(s, r)
}

# the study's rounding in options.yml (NULL: no line), the study read again
fp_set_rounding <- function(s, value) {
  f <- file.path(s$path, "spec", "options.yml")
  y <- readLines(f, encoding = "UTF-8")
  y <- y[!startsWith(y, "rounding:")]
  if (!is.null(value)) y <- c(paste("rounding:", value), y)
  writeLines(y, f, useBytes = TRUE)
  suppressMessages(open_study(s$path))
}

test_that("a study with a define.xml and a rounding: the console's ARD is built; an old fingerprint is built too; a new rounding marks only the new", {
  fp_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
  id <- "T-14-1-1"
  expect_equal(tflspec::tfl_study_rounding(s$planner$spec$study), "sas")
  expect_false(is.null(tflspec::.adam_meta_used(s$planner$spec$study)))
  expect_identical(fp_state(s, id), "not built")
  fp_console_build(s, id)
  rec <- .read_ard_status(s)$definition[1L]
  # (tflspec counts the two: the definition alone is another fingerprint)
  expect_false(identical(rec, fp_legacy(s, id)))
  expect_identical(fp_state(s, id), "built")
  expect_identical(.ard_hash_now(s, id), rec)
  # an ARD the app recorded before (the definition alone)
  fp_record_as(s, id, fp_legacy(s, id))
  expect_identical(fp_state(s, id), "built")
  # a fingerprint of nothing like it
  fp_record_as(s, id, "an earlier definition")
  expect_identical(fp_state(s, id), "outdated")
  # the rounding changed: the ARD made with the other one is outdated
  fp_record_as(s, id, .ard_hash_now(s, id))
  expect_identical(fp_state(s, id), "built")
  s <- fp_set_rounding(s, "r")
  expect_identical(fp_state(s, id), "outdated")
  # (and made again, it is built)
  fp_console_build(s, id)
  st <- fp_state(s, id)
  if (!identical(st, "built")) local({
    sink(Sys.getenv("LOOK_FILE", "/tmp/look.txt")); on.exit(sink())
    r <- .read_ard_status(s); r <- r[r$output_id == id, ]; now <- .ard_hash_accepted(s, id); made <- .ard_made_now(s, id, stats::setNames(list(now), id)); prog <- file.path(s$path, study_layout()[["programs_ard"]], .ard_prog_name(id))
    cat("state", st, "| def in now", r$definition %in% now, "|", r$definition, "|", now, "| rec", .ard_recorded_setup(r), "| setup other", .ard_setup_other(id, r, made, s$path), "| work", is.null(.work_ard_made(s, id)), "| own", identical(.code_file_md5(prog), made$program(id, own = TRUE)), "run", identical(made$program(id), made$program(id, own = TRUE)), "\n")
    l <- unlist(strsplit(.ard_code_lines(s$planner, s$path, id, .ard_code_rows(s$planner)(id)), "\n")); d <- readLines(prog); cat("ON DISK ONLY", setdiff(d, l), "MADE ONLY", setdiff(l, d), sep = "\n")
    cat("fresh md5s", .ard_code_made(s$planner, s$path, id), .code_md5(d), "kept", made$program(id, own = TRUE), "file kept", .code_file_md5(prog), "\n")
    o <- options(); str(o[grepl("tflspec|tflplanner|rtfreporter|cards", names(o))]); print(loadedNamespaces()); print(search()); print(.code_context$opts)
    e <- .ard_fp_spec(s); str(unclass(e)[c("rounding", "options")]); print(.ard_hash_now(open_study(s$path), id))
    for (k in ls(.rv_kept)) assign(k, list(), envir = .rv_kept); cat("rows forgotten:", fp_state(s, id), "\n"); rm(list = ls(.ard_made_cache), envir = .ard_made_cache); cat("made forgotten:", fp_state(s, id), "\n")
    rm(list = ls(.code_file_cache), envir = .code_file_cache); rm(list = ls(.md5_kept_cache), envir = .md5_kept_cache); cat("files forgotten:", fp_state(s, id), "\n")
  })
  expect_identical(st, "built")
})

test_that("an ARD of an official run is read as built under the same fingerprints", {
  fp_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
  id <- "T-14-1-1"
  fp_console_build(s, id)
  now <- .ard_hash_accepted(s, id)
  expect_gte(length(now), 2L)
  expect_identical(now[1L], .ard_hash_now(s, id))
  expect_true(fp_legacy(s, id) %in% now)
})
