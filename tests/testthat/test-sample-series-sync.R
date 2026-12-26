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
  # (git may write a checkout's text files with CRLF on Windows: line ends
  # do not count)
  text <- function(f) {
    b <- readBin(f, "raw", file.size(f))
    b[b != as.raw(13L)]
  }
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
    if (!identical(text(file.path(src, f)), text(file.path(mine, f)))) {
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
