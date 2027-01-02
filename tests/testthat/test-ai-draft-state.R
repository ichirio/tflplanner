# 6-5-1-8: a draft's state is one thing for step 3 and the copy.  ERROR: the
# draft does not read (or is not allowed): not copied.  WARNING: it reads, no
# program can be made yet: copied.  The findings' own level stays (an unknown
# template or variable is an error finding: it goes into the repair, and the
# report is not built).  Made-up drafts of the example study.

ds_apply <- function(f, fn) writeLines(fn(readLines(f, warn = FALSE)), f)

test_that("6-5-1-8 step 3 says ERROR only for a draft that does not read; the copy obeys it", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- outs_study(withr::local_tempdir())
  suppressMessages(tfl_ai_collect_answers(d))
  area <- file.path(d, "ai", "spec", "outputs")
  ids <- sub("[.]yml$", "", list.files(area, "[.]yml$"))
  expect_gte(length(ids), 5L)
  var_id <- "T-14-1-1"
  rest <- setdiff(ids, var_id)
  who <- c(badvar = var_id, badtemplate = rest[1], nolabel = rest[2],
           brokenyaml = rest[3], badkind = rest[4])
  fault <- list(
    badvar = function(x) gsub("\\bAGE\\b", "NOSUCHVAR", x),
    badtemplate = function(x) sub("name: .*$", "name: tflspec_v1/t_nothing", x),
    nolabel = function(x) x[!grepl("^label:", x)],
    brokenyaml = function(x) c(x, "note: \"never closed"),
    badkind = function(x) sub("^kind: .*", "kind: chart", x))
  for (nm in names(who)) ds_apply(file.path(area, paste0(who[[nm]], ".yml")), fault[[nm]])
  co <- suppressWarnings(suppressMessages(.ai_collect(d)))
  r <- co$reports
  row <- function(nm) r[r$output_id == who[[nm]], , drop = FALSE]
  # the findings' level stays: error for an unknown template and variable, so
  # they are not built and go into the repair request
  for (nm in c("badvar", "badtemplate")) {
    expect_identical(row(nm)$status, "error", info = nm)
    expect_false(row(nm)$status %in% c("ok", "warning"), info = nm)
    expect_identical(row(nm)$state, "warning", info = nm)
    expect_false(is.na(row(nm)$repair), info = nm)
  }
  # no label: WARNING in step 3, with where its title comes from
  expect_identical(row("nolabel")$state, "warning")
  expect_match(row("nolabel")$first, "list of reports")
  # a draft that does not read: ERROR
  for (nm in c("brokenyaml", "badkind")) expect_identical(row(nm)$state, "error", info = nm)
  # the counts and the request status say the state
  n <- .ai_counts(data.frame(outputs = paste(ids, collapse = ","), drafted = paste(ids, collapse = ",")), co)
  expect_identical(unname(n$status[["error"]]), 2L)
  # the copy asks the same: the readable three are copied, the others are not,
  # also when the file is newer than the check's record
  Sys.setFileTime(file.path(d, "ai", "manifest.csv"), Sys.time() - 3600)
  res <- suppressMessages(tfl_ai_adopt(d, unname(who), dry_run = TRUE))
  st <- stats::setNames(res$status, res$output_id)
  for (nm in c("badvar", "badtemplate", "nolabel")) expect_identical(st[[who[[nm]]]], "new", info = nm)
  for (nm in c("brokenyaml", "badkind")) {
    expect_identical(st[[who[[nm]]]], "skipped (error)", info = nm)
    expect_match(res$problem[res$output_id == who[[nm]]], "cannot be read", info = nm)
  }
  res <- suppressMessages(tfl_ai_adopt(d, unname(who)))
  for (nm in c("badvar", "badtemplate", "nolabel")) {
    expect_true(file.exists(file.path(d, "spec", "outputs", paste0(who[[nm]], ".yml"))), info = nm)
  }
  for (nm in c("brokenyaml", "badkind")) {
    expect_false(file.exists(file.path(d, "spec", "outputs", paste0(who[[nm]], ".yml"))), info = nm)
  }
})
