# A new study's setup code (programs/company_setup.R) is setup_code.yml of
# the series it is made with, always: not the shipped series' and not the
# home's standards.  Fictional data only.

sset_series <- function(line = "acme_label <- \"{STUDY_ID}\"", drop = FALSE) {
  root <- .home_series_dir()
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  file.copy(tflspec::tfl_series_dir("tflspec_v1"), root, recursive = TRUE)
  d <- file.path(root, "acme_v1")
  file.rename(file.path(root, "tflspec_v1"), d)
  f <- file.path(d, "series.yml")
  writeLines(sub("^name: tflspec_v1", "name: acme_v1", readLines(f, encoding = "UTF-8")), f, useBytes = TRUE)
  g <- file.path(d, "setup_code.yml")
  x <- tflspec::tfl_read_setup_code(g)
  tflspec::tfl_write_setup_code(rbind(x, data.frame(code = line, note = NA_character_)), g)
  if (drop) unlink(g)
  d
}
sset_company <- function(s) file.path(s$path, .company_setup_path())
sset_msgs <- function(expr) {
  m <- character()
  v <- withCallingHandlers(expr, message = function(e) {
    m <<- c(m, conditionMessage(e))
    invokeRestart("muffleMessage")
  })
  list(value = v, msgs = grep("setup_code", m, value = TRUE))
}
sset_home <- function(code, template = NULL) {
  s <- .builtin_standards()
  if (!is.null(template)) s$code_templates <- rbind(
    s$code_templates[s$code_templates$name != "setup", ], data.frame(name = "setup", code = template, note = NA_character_))
  s$setup_code <- data.frame(code = code, note = NA_character_)
  f <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(s, f)
  suppressMessages(setup_tflplanner(standards = f))
}

test_that("a new study runs its series' setup code, with its ID in", {
  local_home()
  sset_series()
  r <- sset_msgs(create_study("ACME-1", series = "acme_v1"))
  x <- readLines(sset_company(r$value))
  expect_true("acme_label <- \"ACME-1\"" %in% x)
  expect_true(any(grepl("series acme_v1", x[startsWith(x, "#")], fixed = TRUE)))
  expect_length(r$msgs, 0L)
  # another study, of the shipped series: its own
  y <- readLines(sset_company(suppressMessages(create_study("SHIP-1", series = "tflspec_v1"))))
  expect_false(any(grepl("acme", y)))
  # ... which the study's own file does not say once more
  for (id in c("ACME-1", "SHIP-1")) {
    expect_length(parse(file.path(dirname(r$value$path), id, .study_user_path())), 0L)
  }
  # what the two functions give
  expect_true("acme_label <- \"X\"" %in% setup_code("X", series = "acme_v1"))
  expect_true("acme_label <- \"X\"" %in% setup_code("X", study = r$value$path))
  expect_false(any(grepl("acme", setup_code("X"))))
  expect_true("acme_label <- \"X\"" %in% company_setup_code(list(study_id = "X"), series = "acme_v1"))
  expect_true("acme_label <- \"X\"" %in% company_setup_code(list(study_id = "X"), study = r$value$path))
  expect_false(any(grepl("acme", company_setup_code(list(study_id = "X")))))
})

test_that("a study made before keeps its setup program, whatever its series says", {
  local_home()
  d <- sset_series()
  s <- suppressMessages(create_study("ACME-1", series = "acme_v1"))
  was <- readBin(sset_company(s), "raw", 1e5)
  for (f in c(file.path(d, "setup_code.yml"), .study_part_file(s$path, "setup_code"))) {
    x <- tflspec::tfl_read_setup_code(f)
    x$code <- sub("acme_label", "acme_other", x$code, fixed = TRUE)
    tflspec::tfl_write_setup_code(x, f)
  }
  s <- suppressMessages(save_study(suppressMessages(open_study(s$path))))
  expect_identical(readBin(sset_company(s), "raw", 1e5), was)
  # one that has lost it: its copy of its series' again
  unlink(sset_company(s))
  s <- suppressMessages(save_study(suppressMessages(open_study(s$path))))
  expect_true("acme_other <- \"ACME-1\"" %in% readLines(sset_company(s)))
})

test_that("the home's setup code is no second source: a changed one is said once, when a study is made", {
  local_home()
  sset_series()
  # as it is shipped: nothing to say
  sset_home(.builtin_standards()$setup_code$code)
  expect_length(sset_msgs(create_study("A-1", series = "acme_v1"))$msgs, 0L)
  sset_home(c("library(cards)", "home_line <- 1"))
  r <- sset_msgs(create_study("A-2", series = "acme_v1"))
  expect_length(r$msgs, 1L)
  expect_match(r$msgs, "is not used: .* setup_code.yml of the series acme_v1")
  expect_false(any(grepl("home_line", readLines(sset_company(r$value)))))
  # ... nor is the code template `setup` of a standards workbook
  sset_home(.builtin_standards()$setup_code$code, template = "home_line <- 2")
  r <- sset_msgs(create_study("A-9", series = "acme_v1"))
  expect_match(r$msgs, "code_templates: setup.* is not used")
  expect_false(any(grepl("home_line", unlist(lapply(list.files(r$value$path, "[.](R|yml)$", recursive = TRUE, full.names = TRUE), readLines, warn = FALSE)))))
  # not again at a save or an opening
  expect_length(sset_msgs(save_study(open_study(r$value$path)))$msgs, 0L)
  # the workbook tflplanner wrote itself (a TOC's columns remembered), by a
  # version that shipped other lines than today's: nobody changed them
  shipped <- .builtin_standards()$setup_code$code
  expect_true(.md5_lines(trimws(shipped, "right")) %in% .setup_code_shipped)
  unlink(.standards_file())
  remember_toc_map(list(title = "Report title"))
  now <- .builtin_standards()
  now$setup_code <- data.frame(code = c(shipped, "new_line <- 1"), note = NA_character_)
  local({
    local_mocked_bindings(.builtin_standards = function(...) now)
    expect_length(sset_msgs(create_study("A-4", series = "acme_v1"))$msgs, 0L)
  })
  # the series has the same lines: nothing is left out
  sset_home(setup_code(series = "acme_v1"))
  expect_length(sset_msgs(create_study("A-3", series = "acme_v1"))$msgs, 0L)
})

test_that("a series with no setup code: said before a folder is made", {
  local_home()
  sset_series(drop = TRUE)
  expect_error(create_study("ACME-1", series = "acme_v1"), "acme_v1 has no setup code.*setup_code.yml")
  expect_false(dir.exists(file.path(studies_root(), "ACME-1")))
})

test_that("a study copied from another keeps that one's setup code", {
  local_home()
  sset_series()
  a <- suppressMessages(create_study("ACME-1", series = "acme_v1"))
  cat("own_line <- 2\n", file = sset_company(a), append = TRUE)
  a <- suppressMessages(open_study(a$path))
  b <- suppressMessages(create_study("ACME-2", series = "acme_v1", planner = a$planner))
  expect_true("own_line <- 2" %in% readLines(sset_company(b)))
})

test_that("the company's defaults are added to a study with no series set for the session", {
  local_home()
  withr::local_options(tflplanner.series = NULL)
  s <- suppressMessages(create_study("SHIP-2", series = "tflspec_v1"))
  x <- add_standard_defaults(s$planner, "SHIP-2")
  expect_type(attr(x, "added"), "character")
  expect_identical(output_ids(x), output_ids(s$planner))
})
