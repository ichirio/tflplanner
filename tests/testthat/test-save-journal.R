# A save that does not finish (#1125): the state is written whole or not at
# all, and the study folder is put back from the save's journal.
skip_on_cran()

test_that("a rename refused leaves the old file whole, names it and takes the tmp away", {
  d <- withr_tempdir()
  f <- file.path(d, "state.json")
  writeLines("old", f)
  tmp <- paste0(f, ".tmp-", Sys.getpid())
  # (the rename refused: what is to be renamed is gone when it is tried)
  local_mocked_bindings(.save_step = function(name) unlink(tmp))
  expect_error(.write_lines_atomic("new", f), "Could not write .*state[.]json")
  expect_identical(readLines(f), "old")
  expect_false(file.exists(tmp))
})
