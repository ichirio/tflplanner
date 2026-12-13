# No listed word may appear in the package's source tree

test_that("no word from deny-words.txt appears in R/, man/, vignettes/, inst/, tests/", {
  deny_file <- file.path(testthat::test_path(), "deny-words.txt")
  skip_if_not(file.exists(deny_file), "deny-words.txt not here")
  # the package root: go up from the tests until DESCRIPTION and R/ are found
  root <- normalizePath(testthat::test_path(), mustWork = FALSE)
  for (i in 1:5) {
    if (file.exists(file.path(root, "DESCRIPTION")) && dir.exists(file.path(root, "R"))) break
    root <- dirname(root)
  }
  skip_if_not(file.exists(file.path(root, "DESCRIPTION")) && dir.exists(file.path(root, "R")),
              "source tree not here")
  pats <- trimws(sub("\r$", "", readLines(deny_file, warn = FALSE)))
  pats <- pats[nzchar(pats) & !startsWith(pats, "#")]
  files <- unlist(lapply(c("R", "man", "vignettes", "inst", "tests"), function(d) {
    p <- file.path(root, d)
    if (dir.exists(p)) list.files(p, recursive = TRUE, full.names = TRUE, all.files = TRUE) else character()
  }))
  files <- files[normalizePath(files) != normalizePath(deny_file)]
  hits <- character()
  for (f in files) {
    bytes <- readBin(f, "raw", n = min(8192L, file.size(f)))
    if (any(bytes == as.raw(0L))) next  # true binary (NUL byte), not by extension
    lines <- suppressWarnings(readLines(f, warn = FALSE, encoding = "UTF-8"))
    for (p in pats) {
      n <- which(grepl(p, lines, perl = TRUE, useBytes = TRUE, ignore.case = TRUE))
      if (length(n)) {
        hits <- c(hits, paste0(sub(paste0("^", root, "/?"), "", f), ":", n, "  [", p, "]"))
      }
    }
  }
  expect_identical(hits, character(),
                   info = paste(c("deny-listed words found:", hits), collapse = "\n"))
})
