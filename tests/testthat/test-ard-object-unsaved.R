# The ARD side reads the study object as the planner holds it (.ard_hand_over()): an
# edit not saved is in the ARD program, the fingerprint and the check; the
# spec files on disk stay as they were.

test_that("an unsaved edit of a report's data reaches the ARD program and its fingerprint, the files do not change", {
  skip_on_cran()
  local_home()
  home <- getOption("tflplanner.home")
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  p <- s$planner
  rows_of <- function(i) {
    o <- .spec_output(p, i)
    if (length(o$data) && is.list(o$data[[1L]])) "data" else if (length(o$ard$analysis_data)) "ard" else NA_character_
  }
  ids <- .ard_report_ids(p)
  where <- vapply(ids, rows_of, "")
  expect_true(any(!is.na(where)))
  id <- ids[!is.na(where)][1L]
  files <- function() {
    f <- list.files(file.path(s$path, "spec"), recursive = TRUE, full.names = TRUE)
    unname(tools::md5sum(f[!dir.exists(f)]))
  }
  before <- files()
  prog <- function(p) paste(ard_program_code(.ard_hand_over(p), id, dir = s$path,
                                              codelists = .study_codelists(p)), collapse = "\n")
  hash <- function(p) { s$planner <- p; .ard_hash_variants(s, id)[[id]][[1L]] }
  base_prog <- prog(p)
  base_hash <- hash(p)
  o <- .spec_output(p, id)
  if (identical(where[[id]], "data")) o$data[[1L]]$where <- "SEX == 'F'" else o$ard$analysis_data[[1L]]$where <- "SEX == 'F'"
  q <- .spec_set_output(p, id, o)
  # (nothing written)
  expect_identical(files(), before)
  expect_match(prog(q), "SEX == ", fixed = TRUE)
  expect_false(grepl("SEX == 'F'", base_prog, fixed = TRUE))
  expect_false(identical(hash(q), base_hash))
  # (the edit undone: the first program and fingerprint again)
  expect_identical(hash(p), base_hash)
})

test_that("a report whose definition does not hold gets no ARD program and is named; the others are written", {
  skip_on_cran()
  local_home()
  home <- getOption("tflplanner.home")
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  p <- s$planner
  id <- Filter(function(i) !is.null(.tpl_of(p, i)), .ard_report_ids(p))[[1L]]
  q <- p
  q$spec$outputs[[id]]$page$rtf_header <- list(no_such_key = 1)
  out <- suppressMessages(.save_ard(q, s$path))
  problem <- attr(out, "problem")
  expect_match(problem, id, fixed = TRUE)
  # (one report named, not the others)
  lines <- strsplit(problem, "\n", fixed = TRUE)[[1L]]
  expect_identical(sum(vapply(setdiff(.ard_report_ids(p), id), function(i) any(startsWith(lines, paste0(i, ": "))), NA)), 0L)
  expect_gt(nrow(out), 1L)
  # (its old program stays as it is: not written, not removed)
  expect_false(any(grepl(.ard_prog_name(id), out$file[out$status != "unchanged"], fixed = TRUE)))
})
