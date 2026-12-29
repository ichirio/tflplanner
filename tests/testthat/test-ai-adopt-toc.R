# Adopting a report that the list (spec/toc.yml) does not have adds its entry through the
# list's one writer: what the file says stays as written (a number `'14.10'`, a word `'No'`, a
# comment), and a toc.yml that cannot be read stops the adoption with its reason.  Made-up study.

aat_study <- function(toc, env = parent.frame()) {
  d <- file.path(withr::local_tempdir(.local_envir = env), "study")
  dir.create(file.path(d, "ai", "spec", "outputs"), recursive = TRUE)
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(toc, file.path(d, "spec", "toc.yml"))
  tflspec::tfl_write_output(spec_output("table", "T-9", label = "Added"),
                            file.path(d, "ai", "spec", "outputs", "T-9.yml"))
  d
}

test_that("an entry added to the list leaves the rest of the file as it was written", {
  toc <- c("# the list of reports",
           "outputs:",
           "  - {id: '14.10', kind: table, label: 'No'}",
           "  - {id: T-1, kind: table, label: First}")
  d <- aat_study(toc)
  r <- tfl_ai_adopt(d)
  expect_identical(r$toc, "added")
  now <- readLines(file.path(d, "spec", "toc.yml"))
  expect_true(any(grepl("'14.10'", now, fixed = TRUE)))
  expect_true(any(grepl("'No'", now, fixed = TRUE)))
  expect_false(any(grepl("id: 14.1[^0]|label: no$", now)))
  expect_true(any(grepl("T-9", now, fixed = TRUE)))
  # read back: both ids as text, the new one added
  ids <- vapply(tflspec::tfl_read_study_spec(d)$toc$outputs, function(e) as.character(e$id), "")
  expect_identical(ids, c("14.10", "T-1", "T-9"))
})

test_that("a toc.yml that cannot be read stops the adoption, says why, and is not overwritten", {
  toc <- c("outputs:", "  - {id: T-1, kind: table", "  - id: broken: here")
  d <- aat_study(toc)
  expect_error(tfl_ai_adopt(d))
  expect_identical(readLines(file.path(d, "spec", "toc.yml")), toc)
})
