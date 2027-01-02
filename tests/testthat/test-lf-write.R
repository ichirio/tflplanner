# The text files the app writes get "\n" ends of line on every system, and a
# study made with "\r\n" ones (on Windows, before) opens as it was

has_cr <- function(f) any(readBin(f, "raw", file.size(f)) == as.raw(13L))

test_that("the writers end every line with \\n", {
  d <- withr_tempdir()
  f <- file.path(d, "a.yml")
  .write_lf(c("a: 1", "b: é"), f)
  expect_identical(readBin(f, "raw", file.size(f)),
                   c(charToRaw("a: 1\n"), charToRaw("b: "), as.raw(c(0xc3, 0xa9, 0x0a))))
  .write_lf("c", f, append = TRUE)
  expect_identical(rawToChar(readBin(f, "raw", file.size(f))), "a: 1\nb: é\nc\n")
  g <- file.path(d, "a.csv")
  .write_csv_lf(data.frame(x = 1:2, y = c("a", "b")), g)
  expect_false(has_cr(g))
  expect_identical(utils::read.csv(g)$y, c("a", "b"))
  h <- file.path(d, "atomic.txt")
  .write_lines_atomic(c("one", "two"), h)
  expect_identical(rawToChar(readBin(h, "raw", file.size(h))), "one\ntwo\n")
  # the lines may be read from the file written (a promise, read when it is opened empty)
  .write_lf(c(readLines(f), "more"), f)
  expect_identical(readLines(f), c("a: 1", "b: \u00e9", "c", "more"))
  # (and so may its line end)
  k <- file.path(d, "crlf.yml")
  writeBin(charToRaw("a: 1\r\n"), k)
  .write_lf(c(readLines(k), "b: 2"), k, eol = .spec_line_end(k))
  expect_identical(rawToChar(readBin(k, "raw", 100L)), "a: 1\r\nb: 2\r\n")
  unlink(k)
  expect_identical(list.files(d, all.files = TRUE, no.. = TRUE), c("a.csv", "a.yml", "atomic.txt"))
})

test_that("a record matches a text file by its bytes or by its text with either line end", {
  d <- withr_tempdir()
  f <- file.path(d, "t.yml")
  lf <- charToRaw("a: 1\nb: 2\n")
  crlf <- charToRaw("a: 1\r\nb: 2\r\n")
  md5 <- function(b) .md5_raw(b)
  writeBin(lf, f)
  expect_true(.md5_matches(f, md5(lf)))
  expect_true(.md5_matches(f, md5(crlf)))      # the record of a file made on Windows
  expect_false(.md5_matches(f, md5(charToRaw("a: 1\nb: 3\n"))))
  writeBin(crlf, f)
  expect_true(.md5_matches(f, md5(lf)))
  expect_true(.md5_matches(f, md5(crlf)))
  expect_identical(.md5_text(f), md5(lf))      # a new record holds the text's
  # a lone "\r" and a file with no line end are the bytes they are
  writeBin(charToRaw("a\rb"), f)
  expect_true(.md5_matches(f, md5(charToRaw("a\rb"))))
  expect_false(.md5_matches(f, md5(charToRaw("a\nb"))))
  writeBin(raw(0), f)
  expect_true(.md5_matches(f, md5(raw(0))))
  expect_false(.md5_matches(file.path(d, "none"), md5(lf)))
  # .spec_diff(): same in both directions, a changed text is changed
  root <- file.path(d, "st")
  dir.create(root)
  writeBin(crlf, file.path(root, "study.yml"))
  rec <- list("study.yml" = list(md5 = md5(crlf), size = length(crlf)))
  fp <- function() list("study.yml" = list(md5 = .md5_text(file.path(root, "study.yml")),
                                           size = file.size(file.path(root, "study.yml"))))
  now <- fp()
  attr(now, "root") <- root
  expect_identical(.spec_diff(rec, now)$status, "same")
  writeBin(lf, file.path(root, "study.yml"))
  now <- fp()
  attr(now, "root") <- root
  expect_identical(.spec_diff(rec, now)$status, "same")
  writeBin(charToRaw("a: 1\nb: 9\n"), file.path(root, "study.yml"))
  now <- fp()
  attr(now, "root") <- root
  expect_identical(.spec_diff(rec, now)$status, "changed")
})

test_that("a study made with CRLF files opens and saves unchanged; a change keeps each spec file's own line end", {
  skip_on_cran()
  skip_if_quick()
  local_home()
  home <- getOption("tflplanner.home")
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  real_write_lf <- .write_lf
  # the app as it was on Windows: every line ended "\r\n"
  windows_lf <- function(lines, f, append = FALSE, eol = "\n") {
    con <- file(f, open = if (append) "ab" else "wb")
    on.exit(close(con))
    writeLines(enc2utf8(as.character(lines)), con, sep = "\r\n", useBytes = TRUE)
    invisible(f)
  }
  testthat::local_mocked_bindings(.write_lf = windows_lf)
  # (made here: sample_study_copy()'s may have been written by an earlier file)
  s <- suppressMessages(create_sample_study(run = FALSE, home = home))
  s <- suppressMessages(open_study(s$meta$study_id, home = home))
  root <- s$path
  texts <- function() {
    f <- list.files(root, recursive = TRUE, all.files = TRUE)
    f[grepl("^(spec|programs)/", f) & grepl("[.](yml|R)$", f) & !grepl("(^|/)[.]edited/|^spec/[.]rejected/|^spec/series/", f)]
  }
  expect_true(has_cr(file.path(root, "study.yml")))
  expect_true(any(vapply(file.path(root, texts()), has_cr, NA)))
  md5s <- function() {
    f <- c("study.yml", texts())
    stats::setNames(unname(tools::md5sum(file.path(root, f))), f)
  }
  # opened by the app that writes LF
  testthat::local_mocked_bindings(.write_lf = real_write_lf)
  before <- md5s()
  status0 <- study_status(s)$status
  s2 <- suppressMessages(open_study(s$meta$study_id, home = home))
  expect_identical(s2$spec$status, "same")
  expect_false(any(s2$spec$files$status != "same"))
  expect_identical(study_status(s2)$status, status0)
  s2 <- suppressMessages(save_study(s2, home = home))
  expect_identical(md5s(), before)
  expect_identical(study_status(s2)$status, status0)
  # one report changed: its files are written, those of the spec with the line end each had,
  # never two kinds in one file, the others in LF; the files not changed stay as they were
  cr0 <- vapply(file.path(root, names(before)), has_cr, NA)
  names(cr0) <- names(before)
  ids <- s2$planner$outputs$output_id
  st <- s2
  st$planner <- .set_report_label(st$planner, st$planner$outputs$output_id[1L], "An edited description")
  s3 <- suppressMessages(save_study(st, base = s2, home = home))
  after <- md5s()
  changed <- names(after)[is.na(match(names(after), names(before))) | after != before[names(after)]]
  expect_true(length(changed) >= 1L)
  expect_true(all(grepl(ids[1L], changed, fixed = TRUE) | changed %in% c("study.yml", "spec/toc.yml") |
                    grepl("^programs/tfl/[.]definitions", changed)))
  one_end <- function(f) {
    b <- readBin(f, "raw", file.size(f))
    !any(b == as.raw(13L)) || sum(b == as.raw(13L)) == sum(b == as.raw(10L))
  }
  for (f in changed) if (grepl("[.](yml|R)$", f)) {
    expect_identical(has_cr(file.path(root, f)), startsWith(f, "spec/") && isTRUE(cr0[[f]]), info = f)
    expect_true(one_end(file.path(root, f)), info = f)
  }
  kept <- setdiff(names(before), changed)
  expect_true(length(kept) > 5L)
  expect_true(any(vapply(file.path(root, kept), has_cr, NA)))
  # and opened again: nothing changed outside
  s4 <- suppressMessages(open_study(s$meta$study_id, home = home))
  expect_false(any(s4$spec$files$status != "same"))
})

test_that("a file held for a moment is written with \\n ends once it is let go", {
  d <- withr_tempdir()
  real_rename <- base::file.rename
  held <- 3L  # the renames refused (a virus scanner holds the file), then it is let go
  testthat::local_mocked_bindings(
    file.rename = function(from, to) {
      if (held > 0L) { held <<- held - 1L; return(FALSE) }
      real_rename(from, to)
    },
    Sys.sleep = function(time) invisible(NULL),
    .package = "base")
  f <- file.path(d, "kept.txt")
  .write_lines_atomic(c("one", "two"), f)
  expect_identical(rawToChar(readBin(f, "raw", file.size(f))), "one\ntwo\n")
  expect_identical(held, 0L)
  # a csv put in place the same way (the ARD record writer)
  study <- list(path = d)
  held <- 2L
  .write_imports(study, data.frame(a = 1:2, b = c("x", "y")))
  g <- .import_log(study)
  expect_false(has_cr(g))
  expect_identical(utils::read.csv(g)$b, c("x", "y"))
  expect_identical(held, 0L)
  expect_identical(grep("\\.tmp", list.files(d, recursive = TRUE, all.files = TRUE), value = TRUE), character())
})
