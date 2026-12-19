# The AI's template catalog and the answer check read the study's series
# (its copy, else the package's default series), and only it (6-3-3-4)

series_study <- function(rename = NULL) {
  d <- tempfile("series-study-")
  dir.create(file.path(d, "spec", "series"), recursive = TRUE)
  file.copy(tflspec::tfl_series_dir("tflspec_v1"), file.path(d, "spec", "series"), recursive = TRUE)
  if (!is.null(rename)) {
    f <- file.path(d, "spec", "series", "tflspec_v1", "templates")
    y <- readLines(file.path(f, paste0(rename[1L], ".yml")), warn = FALSE)
    y <- sub(paste0("^name: ", rename[1L], "$"), paste0("name: ", rename[2L]), y)
    writeLines(y, file.path(f, paste0(rename[2L], ".yml")))
    file.remove(file.path(f, paste0(rename[1L], ".yml")))
  }
  d
}

cols <- list(list(vars = "AETERM", label = "Term"))

test_that("the catalog lists a series template with its required argument", {
  txt <- .ai_templates_list(c("table", "listing"))
  at <- grep("^- `tflspec_v1/l_records`", txt)
  expect_length(at, 1L)
  expect_match(txt[at], "series tflspec_v1", fixed = TRUE)
  expect_match(txt[at], "Listing of records", fixed = TRUE)
  expect_true(any(grepl("^  - `from`\\*", txt)))
  # (only the series' templates: no registered one, 6-3-3-4)
  expect_false(any(grepl("^- `listing`", txt)))
  short <- .ai_templates_list("listing", short = TRUE)
  expect_true(any(grepl("`from`*", short, fixed = TRUE)))
})

test_that("a series template's answer is checked against its definition", {
  ok <- function(tp) .ai_check_template(tp, "T-1", kinds = c("table", "listing"))
  # (the arguments beside `name:`, as a draft writes them, or under `args`)
  flat <- list(name = "tflspec_v1/l_records", from = "ADAE", columns = cols)
  expect_false(any(ok(flat)$severity == "error"))
  expect_false(any(ok(list(name = flat$name, args = list(from = "ADAE", columns = cols)))$severity == "error"))
  bad <- ok(list(name = "tflspec_v1/nope", from = "ADAE"))
  expect_true(any(bad$severity == "error"))
  expect_match(bad$problem[1L], "tflspec_v1/l_records", fixed = TRUE)
  expect_match(bad$problem[1L], "not a template of the study's series tflspec_v1", fixed = TRUE)
  # (a registered template's name: not a template of the series, 6-3-3-4)
  reg <- ok(list(name = "listing", from = "ADAE", columns = cols))
  expect_match(reg$problem[1L], "'listing' is not a template of the study's series tflspec_v1", fixed = TRUE)
  # (an unknown argument, flat or under args)
  expect_match(ok(c(flat, list(zzz = 1)))$problem, "zzz is not an argument", fixed = TRUE)
  expect_match(ok(list(name = flat$name, args = list(from = "ADAE", columns = cols, zzz = 1)))$problem,
               "zzz is not an argument", fixed = TRUE)
  # (a required one missing; a value of the wrong type or choice)
  expect_match(ok(list(name = flat$name, columns = cols))$problem, "is required by template", fixed = TRUE)
  expect_match(ok(c(flat, list(by_break = "sideways")))$problem, "one of page, block", fixed = TRUE)
  expect_match(ok(c(flat, list(subject_vars = "AGE", by_break = 3)))$problem, "is choice", fixed = TRUE)
  # (a series template is not of a kind the request does not list)
  expect_true(any(.ai_check_template(flat, "F-1", kinds = "figure")$severity == "error"))
})

test_that("a study's copy of its series is what the catalog and the check read", {
  d <- series_study(c("l_records", "renamed_listing"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  shown <- .ai_templates_shown(c("table", "listing"), d)
  expect_true("tflspec_v1/renamed_listing" %in% shown$name)
  expect_false("tflspec_v1/l_records" %in% shown$name)
  expect_identical(shown$source[shown$name == "tflspec_v1/renamed_listing"], "series")
  expect_false("ae_pt_freq" %in% shown$name)
  txt <- .ai_templates_list(c("table", "listing"), study_dir = d)
  expect_true(any(grepl("^- `tflspec_v1/renamed_listing`", txt)))
  expect_false(any(grepl("^- `tflspec_v1/l_records`", txt)))
  expect_true("tflspec_v1/renamed_listing" %in% .ai_templates_likely("Listing of records", "table", study_dir = d))
  chk <- function(nm) .ai_check_template(list(name = nm, from = "ADAE", columns = cols), "T-1",
                                                   kinds = "listing", study_dir = d)
  expect_false(any(chk("tflspec_v1/renamed_listing")$severity == "error"))
  expect_true(any(chk("tflspec_v1/l_records")$severity == "error"))
  # (no study: the package's series)
  expect_true("tflspec_v1/l_records" %in% .ai_templates_shown("listing")$name)
  # (templates.md of the study)
  expect_match(.ai_templates_file_text(d), "`tflspec_v1/renamed_listing`", fixed = TRUE)
})

test_that("a series template marked ai: false (a sample) is not in the catalog, and a draft that names it is warned (tflspec#1354)", {
  txt <- .ai_templates_list(c("table", "figure"))
  # (the samples of the function route: not offered; their card versions are)
  expect_false(any(grepl("^- `tflspec_v1/sample_", txt)))
  expect_true(any(grepl("^- `tflspec_v1/f_km`", txt)))
  expect_true(any(grepl("^- `tflspec_v1/t_summary`", txt)))
  # (still a template of the series: a warning, not an error, naming the card version)
  p <- .ai_check_template(list(name = "tflspec_v1/sample_km_fn", population = "ITT", param = "OS", by = "TRT01P"),
                          "F-1", kinds = "figure")
  w <- p$problem[p$severity == "warning"]
  expect_true(any(grepl("is a sample of the series, not for a draft: use 'tflspec_v1/f_km'", w, fixed = TRUE)))
  expect_false(any(grepl("is not a template of the study's series", p$problem, fixed = TRUE)))
})
