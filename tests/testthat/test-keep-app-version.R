# "Keep the app's version" when a study is opened whose files were changed
# outside: a report made from a template keeps its template and arguments
# (one report, quick; every template: test-whole-write-templates.R)

test_that("keeping the app's version keeps a template report's file, and takes the change from outside back", {
  home <- withr_tempdir(environment())
  old <- options(tflplanner.home = home)
  on.exit(options(old), add = TRUE)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))
  root <- open_study("SAMPLE-01", home = home)$path
  z <- file.path(root, "spec", "outputs", "Z-1.yml")
  o <- file.path(root, "spec", "outputs", "T-14-1-1.yml")
  writeLines(c("id: Z-1", "kind: table", "label: Baseline", "template:", "  name: tflspec_v1/t_dm_baseline",
               "  continuous: [AGE]", "  categorical: [SEX]", "  by: [TRT01A]", "  total: true"), z)
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  suppressMessages(save_study(s, home = home))
  saved <- readLines(z, encoding = "UTF-8")
  expect_true(any(grepl("tflspec_v1/t_dm_baseline", saved, fixed = TRUE)))
  lists <- tflspec::tfl_read_study_spec(root)$codelists
  # another report's label, changed outside: in its TOC entry and in its file
  # (the TOC's is the definition's; its file's alone is no change of it)
  toc <- file.path(root, "spec", "toc.yml")
  was_toc <- readLines(toc, encoding = "UTF-8")
  was <- grep("^label:", readLines(o, encoding = "UTF-8"), value = TRUE)
  writeLines(sub("^label:.*", "label: Changed outside", readLines(o, encoding = "UTF-8")), o)
  at <- which(was_toc == "  - id: T-14-1-1")
  i <- at + which(startsWith(was_toc[-seq_len(at)], "    label:"))[1L]
  writeLines(replace(was_toc, i, "    label: Changed outside"), toc)
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  expect_identical(s$spec$status, "adopted")
  suppressMessages(.apply_adoption(s, take = character(), home = home))
  expect_identical(readLines(z, encoding = "UTF-8"), saved)
  expect_identical(grep("^label:", readLines(o, encoding = "UTF-8"), value = TRUE), was)
  # (every TOC line it had is back; the report it did not list is added at its end)
  lines <- function(x) x[nzchar(x)]
  expect_identical(lines(readLines(toc, encoding = "UTF-8"))[seq_along(lines(was_toc))], lines(was_toc))
  # (the study's code lists are the same)
  expect_equal(tflspec::tfl_read_study_spec(root)$codelists, lists, ignore_attr = TRUE)
})
