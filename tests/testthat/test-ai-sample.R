test_that("the AI sample: its materials written, and where each is for step 1", {
  d <- tempfile("aisample")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  k <- .ai_sample_kit(d)
  expect_named(k, c("toc", "shells", "adam", "adam_spec", "docs"))
  expect_true(all(file.exists(unlist(k))))
  expect_length(list.files(k$adam), 5L)
  # written again over what is there
  expect_identical(.ai_sample_kit(d), k)
  expect_true(.ai_sample_ok() || isFALSE(getOption("tflplanner.ai_drafts", TRUE)))
})

test_that("the AI sample as a study: made at once, its materials where the study reads them", {
  local_home()
  d <- tempfile("aisample")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  k <- .ai_sample_kit(d)
  m <- .ai_sample_study("aitest-02", k, series = test_series)
  dir <- normalizePath(file.path(studies_root(), "aitest-02"), "/")
  expect_identical(normalizePath(m$study$path, "/"), dir)
  expect_identical(list_studies()$study_id, "aitest-02")
  expect_true(all(file.exists(file.path(dir, c("study.yml", "spec/data.yml", "spec/defaults.yml")))))
  expect_identical(m$kit$toc, file.path(dir, "docs", "toc.xlsx"))
  expect_identical(m$kit$shells, file.path(dir, "docs", "shells.xlsx"))
  expect_identical(m$kit$adam_spec, file.path(dir, "docs", "adam_spec.xlsx"))
  expect_identical(m$kit$docs, file.path(dir, "docs", "sap.docx"))
  expect_identical(m$kit$adam, file.path(dir, "data", "adam"))
  expect_setequal(list.files(m$kit$adam), list.files(k$adam))
  expect_true(all(file.exists(unlist(m$kit))))
  # the define.xml is in docs/, as it is in the materials; step 1's ADaM spec stays the workbook
  expect_true(file.exists(file.path(dir, "docs", "define.xml")))
  expect_identical(unname(tools::md5sum(file.path(dir, "docs", "define.xml"))),
                   unname(tools::md5sum(file.path(d, "inputs", "define.xml"))))
  expect_false(any(grepl("define[.]xml$", unlist(m$kit))))
  # the ID taken: refused, and what was there kept
  expect_error(.ai_sample_study("aitest-02", k, series = test_series), "already there")
  expect_true(file.exists(file.path(dir, "study.yml")))
  # a failure leaves nothing behind
  bad <- k
  bad$adam <- file.path(d, "no-adam")
  expect_error(.ai_sample_study("aitest-03", bad, series = test_series))
  expect_false(dir.exists(file.path(studies_root(), "aitest-03")))
})

test_that("create_ai_sample_study() makes the AI sample study without the app", {
  home <- tempfile("aihome")
  root <- tempfile("airoot")
  on.exit(unlink(c(home, root), recursive = TRUE), add = TRUE)
  made <- create_ai_sample_study(series = test_series, root = root, home = home)
  dir <- normalizePath(file.path(root, "DMY-001"), "/")
  expect_named(made, c("study", "kit"))
  expect_true(dir.exists(dir))
  expect_true(dir.exists(file.path(dir, "data", "adam")))
  expect_true(file.exists(file.path(dir, "docs", "toc.xlsx")))
  # (the SAP stands in docs/ with the rest; ai/docs/ comes with the text made of it)
  expect_true(file.exists(file.path(dir, "docs", "sap.docx")))
  expect_false(dir.exists(file.path(dir, "ai", "docs")))
  expect_true(all(file.exists(unlist(made$kit))))
  expect_named(made$kit, c("toc", "shells", "adam", "adam_spec", "docs"))
  expect_error(create_ai_sample_study(series = test_series, root = root, home = home), "already there")
})

test_that("a fresh R makes the AI sample study: no series is set there before", {
  local_home()
  withr::local_options(tflplanner.series = NULL)
  made <- suppressMessages(create_ai_sample_study(series = "tflspec_v1"))
  options_yml <- readLines(file.path(made$study$path, "spec", "options.yml"))
  expect_length(grep("^rounding: (sas|r)$", options_yml), 1L)
})
