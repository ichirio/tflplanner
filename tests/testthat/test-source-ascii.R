# The package's R code must be ASCII: R CMD check warns ("checking R files
# for non-ASCII characters") on any other byte, and PR checks do not run it.
# Write such a character as an escape, e.g. "⚠".

# Lines of a file holding a byte above 127, as "file:line".
non_ascii_lines <- function(file) {
  lines <- readLines(file, warn = FALSE, encoding = "bytes")
  bad <- vapply(lines, function(l) any(charToRaw(l) > as.raw(127L)),
                logical(1), USE.NAMES = FALSE)
  if (any(bad)) paste0(basename(file), ":", which(bad)) else character()
}

test_that("every file in R/ is ASCII", {
  r_dir <- testthat::test_path("..", "..", "R")
  skip_if_not(dir.exists(r_dir))  # not there in an installed check
  files <- list.files(r_dir, pattern = "\\.[Rr]$", full.names = TRUE)
  # (an installed package's R/ holds no sources, as under covr: nothing to check)
  skip_if(length(files) == 0L, "no R sources here")
  bad <- unlist(lapply(files, non_ascii_lines))
  expect_true(length(bad) == 0L,
              info = paste("non-ASCII at", paste(bad, collapse = ", ")))
})

test_that("the non-ASCII check finds a warning sign", {
  f <- tempfile(fileext = ".R")
  on.exit(unlink(f))
  writeBin(c(charToRaw("x <- \""), as.raw(c(0xe2, 0x9a, 0xa0)),
             charToRaw("\"\ny <- 1\n")), f)
  expect_identical(non_ascii_lines(f), paste0(basename(f), ":1"))
})

# Two definitions of one name: the file read last takes the name, and what
# called the other one gets it.  Gives "name: the files" of each such name.
defined_twice <- function(files) {
  at <- unlist(lapply(files, function(f) {
    x <- as.list(parse(f, keep.source = FALSE, encoding = "UTF-8"))
    x <- Filter(function(e) is.call(e) && identical(e[[1L]], quote(`<-`)) && is.name(e[[2L]]), x)
    stats::setNames(rep(basename(f), length(x)), vapply(x, function(e) as.character(e[[2L]]), ""))
  }))
  twice <- unique(names(at)[duplicated(names(at))])
  vapply(twice, function(n) paste0(n, ": ", paste(at[names(at) == n], collapse = ", ")), "", USE.NAMES = FALSE)
}

test_that("no name is defined twice in R/", {
  r_dir <- testthat::test_path("..", "..", "R")
  skip_if_not(dir.exists(r_dir))  # not there in an installed check
  files <- list.files(r_dir, pattern = "\\.[Rr]$", full.names = TRUE)
  skip_if(length(files) == 0L, "no R sources here")
  expect_identical(defined_twice(files), character())
})

test_that("the check of names finds one in two files", {
  f <- c(tempfile("a", fileext = ".R"), tempfile("b", fileext = ".R"))
  on.exit(unlink(f))
  writeLines("words <- function(x) x", f[1L])
  writeLines(c("words <- 'a text'", "other <- 1"), f[2L])
  expect_identical(defined_twice(f), paste0("words: ", paste(basename(f), collapse = ", ")))
})

# A block's `on.exit()` without `add = TRUE` takes back what the helpers it
# called before (local_home(), withr_tempdir() ...) had put there: their
# folder and options stay for every test after it in the same process.
# Gives "file: the call" of each such call of a test file.
wiping_on_exit <- function(file) {
  helper <- "^local_|^withr_|_tempdir$|_series_dir$"
  bad <- character()
  look <- function(x, seen) {
    if (!is.call(x)) return(seen)
    fn <- if (is.symbol(x[[1L]])) as.character(x[[1L]]) else ""
    if (fn == "function") return(seen)
    if (fn == "on.exit") {
      add <- as.list(x)$add %||% if (length(x) > 2L && is.null(names(x))) x[[3L]]
      if (seen && !isTRUE(add)) bad <<- c(bad, paste0(basename(file), ": ", deparse(x)[1L]))
      return(TRUE)
    }
    for (e in as.list(x)) if (!missing(e)) seen <- look(e, seen)
    seen || grepl(helper, fn)
  }
  for (e in parse(file, keep.source = FALSE)) {
    if (is.call(e) && identical(e[[1L]], quote(test_that))) look(e[[3L]], FALSE)
  }
  bad
}

test_that("no test's on.exit() takes the clean-up of a helper away", {
  files <- list.files(testthat::test_path("."), "^test-.*[.]R$", full.names = TRUE)
  expect_identical(as.character(unlist(lapply(files, wiping_on_exit))), character())
  f <- tempfile(fileext = ".R")
  on.exit(unlink(f))
  writeLines(c("test_that('a', {", "  local_home()", "  on.exit(unlink(x))", "})",
               "test_that('b', {", "  local_home()", "  on.exit(unlink(x), add = TRUE)", "})",
               "test_that('c', {", "  on.exit(unlink(x))", "})"), f)
  expect_identical(wiping_on_exit(f), paste0(basename(f), ": on.exit(unlink(x))"))
})
