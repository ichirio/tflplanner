# The one sample study: the finished answer of the AI sample's study
# (inst/sample/DMY-001-SAMPLE).  Its reports are read from the SPEC: no list of
# ids is kept here.  (`create_sample_study()` alone is the tests' fixture,
# SAMPLE-01, see helper-sample01.R.)

one_sample <- function() system.file("sample", "DMY-001-SAMPLE", package = "tflplanner")

# the ids of the shipped SPEC's table of contents
one_sample_ids <- function() {
  toc <- yaml::read_yaml(file.path(one_sample(), "spec", "toc.yml"))$outputs
  vapply(toc, function(o) as.character(o$id), "")
}

# a made sample study in a home of its own
one_sample_made <- function(env = parent.frame(), run = TRUE, ...) {
  home <- withr_tempdir()
  old <- options(tflplanner.home = home)
  withr::defer(options(old), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(tflplanner::create_sample_study(run = run, ...))
}

test_that("the sample is the finished study: SPEC and data, its reports the TOC's", {
  skip_on_cran()
  s <- one_sample_made(run = FALSE)
  expect_identical(s$meta$study_id, "DMY-001-SAMPLE")
  ids <- one_sample_ids()
  expect_gt(length(ids), 0L)
  expect_setequal(s$planner$outputs$output_id, ids)
  expect_setequal(sub("[.]yml$", "", list.files(file.path(s$path, "spec", "outputs"))), ids)
  expect_true(file.exists(file.path(s$path, "DMY-001-SAMPLE.Rproj")))
  # the data: the AI sample's, written when the study is made
  adam <- list.files(file.path(s$path, "data", "adam"))
  expect_setequal(sub("[.].*$", "", adam), names(.ai_sample_labels))
  # its programs are written, and no report is made yet
  expect_setequal(study_status(s)$program_state, "current")
  expect_setequal(study_status(s)$status, "not run")
  # once only
  expect_error(tflplanner::create_sample_study(run = FALSE), "already registered")
})

test_that("with its results the reports are made and current, and the study opens as made", {
  skip_on_cran()
  s <- one_sample_made()
  st <- study_status(s)
  expect_setequal(st$output_id, one_sample_ids())
  expect_setequal(st$status, "ok")
  expect_setequal(ard_status(s, "run")$state, "built")
  expect_identical(nrow(list_batches(s)), 1L)
  # every report has its RTF in the run, a table its ARD
  expect_true(all(file.exists(st$rtf_path)))
  # opened again, in another session's way, nothing is to be made again
  s2 <- open_study(s$path)
  expect_setequal(study_status(s2)$status, "ok")
  expect_identical(reload_from_spec(s$meta$study_id)$spec$status, "same")
})

test_that("a changed SPEC marks that report, and no other, to be made again", {
  skip_on_cran()
  s <- one_sample_made()
  ids <- s$planner$outputs$output_id
  id <- ids[1L]
  f <- file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
  txt <- readLines(f, warn = FALSE, encoding = "UTF-8")
  at <- grep("^  description:|^description:|^  title:", txt)[1L]
  skip_if(is.na(at), "no text line to change in the report's SPEC")
  txt[at] <- paste0(txt[at], " (changed)")
  writeLines(txt, f)
  s <- open_study(s$path)
  s <- suppressMessages(save_study(s))
  st <- study_status(s)
  expect_identical(st$status[st$output_id == id], "outdated")
  expect_setequal(st$status[st$output_id != id], "ok")
})

test_that("the sample's data are written once: the AI sample's, not shipped twice", {
  skip_on_cran()
  # nothing of the data in the shipped study ...
  shipped <- list.files(one_sample(), recursive = TRUE)
  expect_false(any(grepl("(^|/)data/|[.](xpt|rds|sas7bdat)$", shipped) &
                     !grepl("^results/ard/report/", shipped)))
  # ... and the finished study's files are the AI sample's, byte for byte
  s <- one_sample_made(run = FALSE)
  kit <- file.path(withr_tempdir(), "kit")
  tfl_ai_sample_study(kit)
  have <- list.files(file.path(s$path, "data", "adam"))
  expect_identical(
    unname(tools::md5sum(file.path(s$path, "data", "adam", have))),
    unname(tools::md5sum(file.path(kit, "adam", have))))
})

test_that("nothing shipped holds a path of this PC, a log or a build's own time", {
  skip_on_cran()
  files <- list.files(one_sample(), recursive = TRUE, full.names = TRUE)
  expect_false(any(grepl("(^|/)(logs|runs)/|[.]log$", files)))
  for (f in files) {
    x <- readBin(f, "raw", file.size(f))
    for (pat in c("/home/", "/tmp/", "/Users/", "C:/Users", "C:\\Users")) {
      expect_length(grepRaw(pat, x, fixed = TRUE), 0L)
    }
  }
  # the footer of a result names the program as a study has it
  rtf <- list.files(file.path(one_sample(), "results", "tfl"), "[.]rtf$", full.names = TRUE)
  expect_gt(length(rtf), 0L)
  txt <- paste(readLines(rtf[1L], warn = FALSE), collapse = "\n")
  expect_match(txt, "programs/tfl/", fixed = TRUE)
})

test_that("the sample's size stays small enough to grow with its reports", {
  skip_on_cran()
  sz <- sum(file.size(list.files(one_sample(), recursive = TRUE, full.names = TRUE)))
  n <- length(one_sample_ids())
  # about 5 MB for 25 reports (8 reports: under 2 MB, and not more a report)
  expect_lt(sz, 0.25e6 * max(n, 8L))
})

test_that("no finished answer reaches the AI sample's kit or the folders the AI reads", {
  skip_on_cran()
  home <- withr_tempdir()
  old <- options(tflplanner.home = home)
  on.exit(options(old), add = TRUE)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  made <- suppressMessages(create_ai_sample_study(series = "tflspec_v1"))
  # what the AI reads: the study folder of the AI sample, and the kit it was made from
  kit_dir <- file.path(home, "samples", "ai-sample")
  dirs <- c(made$study$path, kit_dir)
  seen <- unlist(lapply(dirs, list.files, recursive = TRUE, all.files = TRUE, full.names = TRUE))
  answers <- list.files(one_sample(), recursive = TRUE, full.names = TRUE)
  answers <- answers[!grepl("[.]Rproj$", answers)]
  # (a file of the answer by its content)
  md5_seen <- unname(tools::md5sum(seen))
  md5_ans <- unname(tools::md5sum(answers))
  expect_length(intersect(md5_seen, md5_ans), 0L)
  # (a report's SPEC or result by its place and name)
  expect_false(any(grepl("(^|/)results/(ard|tfl)/", seen)))
  expect_false(any(grepl("(^|/)spec/outputs/[0-9][^/]*[.]yml$", seen)))
  expect_false(any(grepl("[.]rtf$", seen)))
  # the answers' own text is not in any text file there
  spec_lines <- unlist(lapply(
    list.files(file.path(one_sample(), "spec", "outputs"), full.names = TRUE), readLines, warn = FALSE))
  spec_lines <- unique(spec_lines[nchar(trimws(spec_lines)) > 40L])
  txt <- seen[grepl("[.](yml|md|csv|txt|R)$", seen)]
  hits <- vapply(txt, function(f) any(spec_lines %in% readLines(f, warn = FALSE)), NA)
  expect_false(any(hits), info = paste(txt[hits], collapse = ", "))
})
