# The record tflspec writes beside an ARD is judged "same" for the ARD a
# program of the app writes (its definition is the app's own fingerprint)
test_that("each report of the sample study: a record made with its program's definition is the same", {
  skip_if_not("tfl_ard_check" %in% getNamespaceExports("tflspec"))
  s <- suppressMessages(open_study(suppressMessages(sample_study_copy())$meta$study_id))
  suppressMessages(save_study(s))
  root <- s$path
  fs <- list.files(file.path(root, "programs", "ard"), "^[A-Z]-.*[.]R$", full.names = TRUE)
  expect_gte(length(fs), 10L)
  for (f in fs) {
    id <- sub("[.]R$", "", basename(f))
    x <- readLines(f, warn = FALSE)
    m <- regmatches(x, regexpr("definition = \"[0-9a-f]{32}\"", x))
    expect_length(m, 1L)
    def <- substring(m, 15L, 46L)
    suppressMessages(utils::capture.output(
      tflspec::tfl_ard_save(data.frame(x = 1), id, definition = def, dir = root, how = "run")))
    chk <- tflspec::tfl_ard_check(id, root)
    expect_identical(chk$status, "same", label = id)
  }
})
