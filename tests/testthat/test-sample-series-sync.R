# The sample study's copy of tflspec_v1 (inst/sample/SAMPLE-01/spec/series/
# tflspec_v1) is the installed tflspec's series, file for file, but for the
# files listed below.  A study's copy is never touched by tflspec's updates;
# this test is what tells that tflspec's series moved and the sample's copy
# did not.  To re-sync: copy the installed series over the sample's (the
# allow-listed files stay) and rewrite copied.yml.

# the sample's own files and the deliberate differences:
# path in the series folder -> why it is allowed to differ
sample_series_allowed <- c(
  "templates/compact.yml" = "the sample's own page style; tflspec has none",
  "copied.yml" = "tflplanner's record of the copy (versions, times, md5); tflspec has none"
)

test_that("the sample's tflspec_v1 copy is the installed tflspec's series", {
  skip_if_not_installed("tflspec")
  src <- system.file("series/tflspec_v1", package = "tflspec")
  skip_if(!nzchar(src), "tflspec has no series/tflspec_v1")
  mine <- system.file("sample/SAMPLE-01/spec/series/tflspec_v1", package = "tflplanner")
  if (!nzchar(mine)) {
    mine <- testthat::test_path("..", "..", "inst", "sample", "SAMPLE-01", "spec", "series", "tflspec_v1")
  }
  skip_if(!dir.exists(mine), "the sample study is not here")
  files <- function(d) sort(list.files(d, recursive = TRUE, all.files = TRUE))
  f_src <- files(src)
  f_mine <- files(mine)
  allowed <- names(sample_series_allowed)
  all_files <- sort(union(f_src, f_mine))
  all_files <- setdiff(all_files, allowed)
  bad <- vapply(all_files, function(f) {
    in_src <- f %in% f_src
    in_mine <- f %in% f_mine
    if (in_src && !in_mine) return("missing in the sample")
    if (!in_src && in_mine) return("not in tflspec (add it to the allow-list if deliberate)")
    if (!identical(unname(tools::md5sum(file.path(src, f))),
                   unname(tools::md5sum(file.path(mine, f))))) {
      return("differs from tflspec's")
    }
    ""
  }, character(1))
  bad <- bad[nzchar(bad)]
  expect(length(bad) == 0L,
         paste0("the sample's tflspec_v1 series drifted from the installed tflspec's:\n",
                paste0("  ", names(bad), ": ", bad, collapse = "\n")))
  # an allow-listed file that is gone is a stale entry
  expect_true(all(allowed %in% f_mine))
})

# The finished sample (DMY-001-SAMPLE) ships no series copy: its copy is made from
# the installed tflspec's series when the study is made, plus its own edits
# (inst/sample/DMY-001-SAMPLE/series-edits.yml).  So it cannot go stale; what can
# go wrong is an own edit that no longer fits (the copy stops, naming the file),
# and that is what this checks, file by file.
test_that("the finished sample's series copy is the installed tflspec's, plus its own edits", {
  skip_if_not_installed("tflspec")
  src <- system.file("series/tflspec_v1", package = "tflspec")
  skip_if(!nzchar(src), "tflspec has no series/tflspec_v1")
  edits <- tflspec::.yaml_read(system.file("sample/DMY-001-SAMPLE/series-edits.yml", package = "tflplanner"))
  s <- {
    home <- withr::local_tempdir()
    withr::local_options(tflplanner.home = home)
    suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
    suppressMessages(tflplanner::create_sample_study(run = FALSE))
  }
  mine <- file.path(s$path, "spec", "series", "tflspec_v1")
  files <- sort(list.files(src, recursive = TRUE, all.files = TRUE))
  allowed <- c("copied.yml" = "tflplanner's record of the copy")
  # (a README of the series is not copied into a study)
  files <- setdiff(files, "README.md")
  bad <- vapply(setdiff(files, names(allowed)), function(f) {
    if (!file.exists(file.path(mine, f))) return("missing in the sample")
    same <- identical(unname(tools::md5sum(file.path(src, f))), unname(tools::md5sum(file.path(mine, f))))
    if (f %in% names(edits)) {
      txt <- paste(readLines(file.path(mine, f), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
      ok <- !same && all(vapply(edits[[f]], function(e) {
        grepl(sub("\n$", "", e$to), txt, fixed = TRUE)
      }, NA))
      return(if (ok) "" else "an own edit is not in the copy")
    }
    if (same) "" else "differs from tflspec's (an edit missing from series-edits.yml?)"
  }, "")
  bad <- bad[nzchar(bad)]
  expect(length(bad) == 0L,
         paste0("the finished sample's series copy is not the installed tflspec's plus its own edits:\n",
                paste0("  ", names(bad), ": ", bad, collapse = "\n")))
  # no file of the copy that tflspec does not have
  extra <- setdiff(list.files(mine, recursive = TRUE, all.files = TRUE), c(files, names(allowed)))
  expect_length(extra, 0L)
})
