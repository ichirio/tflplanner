test_that("a layout with the former column names is refused, not emptied", {
  old <- data.frame(output_id = "T1", stub_into = "row_label",
                    group_show = "FALSE", stringsAsFactors = FALSE)
  expect_error(.normalize_sheet(old, "layout"),
               "stub_into \\(now stub_name\\), group_show \\(now group_keep\\)")
  new <- data.frame(output_id = "T1", stub_name = "row_label",
                    stringsAsFactors = FALSE)
  expect_identical(.normalize_sheet(new, "layout")$stub_name, "row_label")
})

test_that("code saved with tflspec's former engine names is read with rtfreporter's", {
  skip_on_cran()
  expect_equal(
    .renamed_calls(c("data <- tfl_ard_normalize(ard)",
                     "d <- tflspec::tfl_ard_normalize(a, hierarchy = h)",
                     "my_tfl_ard_normalize(x)", NA)),
    c("data <- normalize_ard(ard)",
      "d <- rtfreporter::normalize_ard(a, hierarchy = h)",
      "my_tfl_ard_normalize(x)", NA))
  p <- books_planner()
  p$outputs$process_code[1] <- "data <- tfl_ard_normalize(ard)"
  p$setup <- "x <- tflspec::tfl_ard_normalize(y)"
  q <- .renamed_outputs(p)
  expect_equal(q$outputs$process_code[1], "data <- normalize_ard(ard)")
  expect_equal(q$setup, "x <- rtfreporter::normalize_ard(y)")
})

test_that("copy, rename and remove act on all a report has", {
  skip_on_cran()
  local_home()
  p <- .spec_in_step(suppressMessages(.create_sample01(run = FALSE))$planner)
  id <- p$ard$analyses$output_id[1L]
  p <- .set_toc_key(p, "section", stats::setNames(list("14.1 Demographics"), id))
  rows <- function(q, i) c(vapply(q$sheets, function(d) sum(d$output_id %in% i), 1L),
                           vapply(q$ard[c("analyses", "analysis_data")], function(d) sum(d$output_id %in% i), 1L))
  q <- copy_output(p, id, "T-COPY")
  expect_identical(rows(q, "T-COPY"), rows(p, id))
  expect_error(copy_output(q, id, "T-COPY"), "already on the list")
  expect_identical(q$outputs$section[q$outputs$output_id == "T-COPY"], "14.1 Demographics")
  q <- rename_output(q, "T-COPY", "T-NEW")
  expect_false("T-COPY" %in% output_ids(q))
  expect_identical(rows(q, "T-NEW"), rows(p, id))
  q <- remove_output(q, "T-NEW")
  expect_identical(q$sheets, p$sheets)
  expect_identical(q$ard, p$ard)
  expect_identical(q$spec$text, p$spec$text)
  expect_error(add_output(p, "a/b"), "file name")
})

test_that("a filtered edit puts the rows back where they were", {
  p <- books_planner()
  before <- p$sheets$variables
  ae <- sheet_rows(p, "variables", "AE")
  ae$output_id <- NULL
  ae$label[1] <- "Arm"
  new <- ae[1L, , drop = FALSE]
  new[1L, ] <- NA
  new$variable <- "NEW"
  ae <- rbind(ae, new)
  q <- set_sheet_rows(p, "variables", "AE", ae)
  v <- q$sheets$variables
  expect_equal(nrow(v), nrow(before) + 1)
  # (the sample is tflspec's: read its AE rows, not a fixed list)
  expect_equal(v$variable[v$output_id == "AE"], c(before$variable[before$output_id == "AE"], "NEW"))
  expect_equal(v[v$output_id != "AE", ], before[before$output_id != "AE", ],
               ignore_attr = TRUE)
  at <- which(before$output_id == "AE")
  expect_equal(which(v$output_id == "AE"), c(at, max(at) + 1L))
  # a default-row filter writes blank ids; blank rows are dropped
  d <- sheet_rows(p, "cells", NA)
  d <- rbind(d, NA)
  q <- set_sheet_rows(p, "cells", NA, d)
  expect_identical(q$sheets$cells, p$sheets$cells)
})

test_that("a grid's empty rows never become rows of an output_id", {
  p <- books_planner()
  v <- sheet_rows(p, "variables", "AE")
  v$output_id <- NULL
  spare <- v[1, ]
  spare[] <- NA
  q <- set_sheet_rows(p, "variables", "AE", rbind(v, spare, ""))
  expect_identical(q$sheets, p$sheets)
  a <- add_output(new_planner(), "T1")
  a$ard$analyses <- .normalize_ard_sheet(data.frame(
    output_id = "T1", analysis_id = "A", method = "categorical"), "analyses")
  r <- ard_rows(a, "analyses", "T1")
  r$output_id <- NULL
  r[2, ] <- NA
  expect_identical(set_ard_rows(a, "analyses", "T1", r)$ard, a$ard)
})

test_that("a code list file is read into a report's code lists", {
  expect_true("codelists" %in% table_sheets())
  f <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("Variable,Value,Label,Order", "SEX,F,Female,2", "SEX,M,Male,1",
               "AGEGR1,<65,Under 65,"), f)
  cl <- read_codelist(f)
  expect_identical(names(cl), c("variable", "value", "label", "order", "under"))
  expect_identical(nrow(cl), 3L)
  p <- add_output(new_planner(), "T1")
  p <- set_codelist(p, "T1", cl)
  d <- sheet_rows(p, "codelists", "T1")
  # (a list is held in its `order`: Male 1, Female 2 as the file says; a variable's rows stay together)
  expect_identical(d$label, c("Male", "Female", "Under 65"))
  # read again: the same values replaced, others kept
  p <- set_codelist(p, "T1", data.frame(variable = "SEX", value = "F", label = "Women",
                                  order = "2", stringsAsFactors = FALSE))
  d <- sheet_rows(p, "codelists", "T1")
  expect_identical(sort(d$label), sort(c("Women", "Male", "Under 65")))
  bad <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("name,label", "SEX,Sex"), bad)
  expect_error(read_codelist(bad), "variable and value")
})

test_that("a sheet's columns are tflspec's, made once a session", {
  sp <- tflspec::tfl_table_spec()
  for (s in names(sp)) {
    expect_identical(sheet_columns(s), c(names(sp[[s]]), "note"), info = s)
  }
  # opening a study builds no table spec of tflspec's again
  n <- 0L
  local_mocked_bindings(tfl_table_spec = function(...) {
    n <<- n + 1L
    stop("built again")
  }, .package = "tflspec")
  expect_identical(sheet_columns("titles"), c(names(sp$titles), "note"))
  expect_identical(n, 0L)
})

test_that("check_planner() reads each report back as the programs read it", {
  skip_on_cran()
  home <- withr_tempdir()
  withr::local_options(tflplanner.home = home)
  suppressMessages(setup_tflplanner(home = home))
  x <- add_output(add_output(new_planner(), "F-1", type = "figure"), "F-2", type = "figure")
  r <- check_planner(x)
  expect_named(r, c("output_id", "ok", "message"))
  expect_setequal(r$output_id, c("F-1", "F-2"))
  expect_true(all(r$ok), info = paste(r$message[!r$ok], collapse = "; "))
  # what the resolution refuses is a row a report, with what it said
  local_mocked_bindings(tfl_resolve_output = function(output, study, ...) stop("resolve says no"),
                        .package = "tflspec")
  r <- check_planner(x)
  expect_false(any(r$ok))
  expect_true(all(grepl("resolve says no", r$message, fixed = TRUE)))
  # a spec that cannot be written: one row that says so
  local_mocked_bindings(.spec_text_folder = function(...) stop("cannot write"))
  r <- check_planner(x)
  expect_identical(r$output_id, "(spec)")
  expect_false(r$ok)
  expect_match(r$message, "cannot write", fixed = TRUE)
})

test_that("a report added to a planner without a series: one sentence says what to give and how", {
  withr::local_options(tflplanner.series = NULL)
  p <- new_planner()
  for (type in c("table", "figure", "listing")) {
    e <- expect_error(add_output(p, "X-1", type = type))
    expect_identical(conditionMessage(e), paste0(
      "The planner's study has no series: make it with new_planner(series = ), ",
      "or the study with create_study(series = )."))
  }
  expect_identical(add_output(new_planner(series = "tflspec_v1"), "X-1")$outputs$output_id, "X-1")
})
