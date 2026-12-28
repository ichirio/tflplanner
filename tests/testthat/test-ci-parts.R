# The macOS check runs in parts (R-CMD-check.yaml, .github/test-parts.R): together
# they are every test file, each once.  In the repository only: the built
# package has no .github.

ci_dir <- function() {
  d <- normalizePath(testthat::test_path("..", "..", ".github"), mustWork = FALSE)
  skip_if_not(file.exists(file.path(d, "test-parts.R")), "the repository's .github")
  d
}

test_that("every test file is in exactly one part of the macOS check, a new file too", {
  d <- ci_dir()
  e <- new.env()
  sys.source(file.path(d, "test-parts.R"), e)
  map <- file.path(d, "test-shards.csv")
  files <- list.files(testthat::test_path(), pattern = "^test-.*[.][Rr]$")
  new <- c(files, "test-zz-new.file.R", "test-a.R", "test-a-b.R")
  for (n in 2:4) for (f in list(files, new, rev(new))) {
    part <- e$test_parts(f, map, n)
    expect_setequal(names(part), f)
    expect_false(anyDuplicated(names(part)) > 0L)
    expect_setequal(part, seq_len(n))
    # what each job runs: testthat's own choice by the job's filter
    runs <- unlist(lapply(seq_len(n), function(k) {
      f[grepl(e$test_parts_filter(names(part)[part == k]), sub("^test-(.*)[.][Rr]$", "\\1", f))]
    }))
    expect_identical(sort(runs), sort(f))
  }
  # (the order the files are found in does not matter: every job says the same)
  expect_identical(e$test_parts(new, map, 3L), e$test_parts(rev(new), map, 3L))
})

test_that("the macOS check's parts are all there, and its required job needs them all", {
  skip_if_not_installed("yaml")
  jobs <- yaml::read_yaml(file.path(ci_dir(), "workflows", "R-CMD-check.yaml"))$jobs
  mac <- Filter(function(x) x$os == "macos-latest", jobs$`R-CMD-check`$strategy$matrix$config)
  part <- vapply(mac, function(x) x$part, "")
  expect_setequal(part, sprintf("%d/%d", seq_along(part), length(part)))
  expect_identical(jobs$macos$name, "macos-latest (release)")
  expect_identical(jobs$macos$needs, "R-CMD-check")
  expect_identical(jobs$macos$`if`, "always()")
  expect_identical(jobs$macos$steps[[1L]]$run, 'test "${{ needs.R-CMD-check.result }}" = success')
})
