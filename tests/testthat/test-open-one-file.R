# A study some of whose report files changed outside the app opens by reading
# those files: every other report is kept as it was saved, and what opens is
# what reading every file gives.

# (slow: its tests write study folders -- run on CI and locally with
# NOT_CRAN=true, not in CRAN's check)
skip_on_cran()
skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

file_of <- function(s, id) file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
edit_file <- function(f, from, to) {
  x <- readLines(f, encoding = "UTF-8")
  expect_true(any(grepl(from, x, fixed = TRUE)), info = f)
  writeLines(sub(from, to, x, fixed = TRUE), f)
}
new_file <- function(s, id) {
  tflspec::tfl_write_output(tflspec::tfl_output(id, "table", label = "Demographics", template = list(
    name = "tflspec_v1/t_dm_baseline", args = list(continuous = "AGE", categorical = "SEX"))), file_of(s, id))
}

# (the table sheets' rows by report, as they are read: which report's rows come
# first says nothing)
by_report <- function(x) {
  if (is.data.frame(x) || !is.list(x)) return(x)
  x[] <- lapply(x, by_report)
  # (a state's sheets are lists of columns, a missing value NULL)
  if (is.list(x$sheets)) x$sheets[] <- lapply(x$sheets, function(d) {
    if (is.null(d$output_id)) return(d)
    k <- order(vapply(d$output_id, function(i) as.character(i %||% NA), ""), method = "radix")
    lapply(d, `[`, k)
  })
  x
}

# The study opened, and by a read of every file from the same state: the same
# study, the same answer, the same state.  `short`: were the changed files
# alone read?
same_as_whole <- function(s, short, what) {
  home <- tflplanner_home()
  id <- s$meta$study_id
  f <- .state_file(id, home)
  st <- .read_state(id, home)
  kept <- readLines(f, encoding = "UTF-8")
  whole <- 0L
  read <- .read_spec
  local_mocked_bindings(.read_spec = function(...) {
    whole <<- whole + 1L
    read(...)
  })
  state <- function() {
    x <- .read_state(id, home)
    x$saved <- NULL
    # (its file's md5: the time it was saved is in it)
    attr(x, "md5") <- NULL
    by_report(x)
  }
  a <- suppressMessages(.adopt_spec(st, home))
  expect_identical(whole, if (short) 0L else 1L, info = what)
  sa <- state()
  writeLines(kept, f, useBytes = TRUE)
  b <- suppressMessages(.adopt_spec(st, home, full = TRUE))
  pa <- by_report(a$planner)
  pb <- by_report(b$planner)
  for (k in names(pb)) expect_identical(pa[[k]], pb[[k]], info = paste(what, k))
  expect_identical(pa, pb, info = what)
  expect_identical(a[c("meta", "spec", "path")], b[c("meta", "spec", "path")], info = what)
  expect_identical(sa, state(), info = what)
  invisible(b)
}

test_that("report files added, changed, removed, renamed, and two at once: as a read of every file", {
  local_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
  ids <- s$planner$outputs$output_id
  one <- ids[1L]
  new_file(s, "T-99-1")
  b <- same_as_whole(s, TRUE, "added")
  expect_identical(b$spec$status, "adopted")
  expect_true("T-99-1" %in% b$planner$outputs$output_id)
  edit_file(file_of(s, "T-99-1"), "Demographics", "Another label")
  b <- same_as_whole(s, TRUE, "changed")
  expect_identical(b$planner$spec$outputs[["T-99-1"]]$label, "Another label")
  # (another id, another file: gone and added)
  file.rename(file_of(s, "T-99-1"), file_of(s, "A-1"))
  edit_file(file_of(s, "A-1"), "T-99-1", "A-1")
  same_as_whole(s, TRUE, "renamed")
  # (a report the list names too, and one of each kind)
  for (id in vapply(split(ids, vapply(ids, function(i) report_info(s$planner, i)$type, "")), `[[`, "", 1L)) {
    o <- tflspec::tfl_read_output(file_of(s, id))
    o$label <- "Changed outside"
    tflspec::tfl_write_output(o, file_of(s, id))
    b <- same_as_whole(s, TRUE, paste("changed", id))
    # (its title in the report list is as it was, so the view's sheets say no
    # change: its definition is another, and that is said)
    expect_identical(b$spec$status, "adopted", info = id)
    expect_identical(b$spec$outputs, id, info = id)
    expect_identical(b$planner$spec$outputs[[id]]$label, "Changed outside", info = id)
    expect_false("Changed outside" %in% b$planner$outputs$description, info = id)
  }
  # a comment alone: touched, by the short way too
  cat("# a note\n", file = file_of(s, one), append = TRUE)
  expect_identical(same_as_whole(s, TRUE, "a comment")$spec$status, "touched")
  new_file(s, "T-99-2")
  unlink(file_of(s, "A-1"))
  same_as_whole(s, TRUE, "two at once")
  unlink(file_of(s, one))
  same_as_whole(s, TRUE, "a listed report's file removed")
})

test_that("the report list's entry of a changed report is that report's; any other change of a shared file reads all", {
  local_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
  toc <- file.path(s$path, "spec", "toc.yml")
  new_file(s, "T-99-1")
  expect_identical(.ai_toc_add(s$path, "T-99-1"), "T-99-1")
  same_as_whole(s, TRUE, "a report and its entry")
  # a key the list does not take, with a report's file: said, as a full read says it
  was <- readLines(toc, encoding = "UTF-8")
  writeLines(c(was, "no_such_key: 1"), toc)
  cat("# a note\n", file = file_of(s, "T-99-1"), append = TRUE)
  b <- same_as_whole(s, FALSE, "a key the list does not take")
  expect_match(paste(unlist(b$planner$spec$key_problems), collapse = " "), "no_such_key")
  writeLines(was, toc)
  # the list alone, or an entry of another report
  y <- readLines(toc, encoding = "UTF-8")
  id <- s$planner$outputs$output_id[2L]
  k <- grep(paste0("id: ['\"]?", id, "['\"]?$"), y)
  expect_length(k, 1L)
  l <- k + grep("label:", y[-seq_len(k)])[1L]
  y[l] <- sub("label: .*$", "label: \"Another title\"", y[l])
  writeLines(y, toc)
  same_as_whole(s, FALSE, "an entry alone")
  edit_file(toc, "Another title", "A third title")
  edit_file(file_of(s, "T-99-1"), "Demographics", "Another label")
  same_as_whole(s, FALSE, "another report's entry")
  # every other shared file, with a report's
  for (f in c("study.yml", "spec/data.yml", "spec/defaults.yml", "spec/options.yml")) {
    f <- file.path(s$path, f)
    if (!file.exists(f)) next
    cat("# a note\n", file = f, append = TRUE)
    cat("# a note\n", file = file_of(s, "T-99-1"), append = TRUE)
    same_as_whole(s, FALSE, f)
  }
})

test_that("a file that does not read, holds two reports or another's id: all are read, and what is wrong is said", {
  local_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
  id <- s$planner$outputs$output_id[1L]
  was <- readLines(file_of(s, id), encoding = "UTF-8")
  edit_file(file_of(s, id), "template:", "templat:")
  b <- same_as_whole(s, FALSE, "a wrong key")
  expect_identical(b$spec$status, "invalid")
  expect_match(b$spec$problems$file[1L], id, fixed = TRUE)
  writeLines(was, file_of(s, id))
  file.copy(file_of(s, id), file_of(s, "T-99-1"))
  b <- same_as_whole(s, FALSE, "one id twice")
  expect_match(b$spec$problems$message[1L], "in two files", fixed = TRUE)
  unlink(file_of(s, "T-99-1"))
  # another build of the packages: every file
  new_file(s, "T-99-1")
  st <- .read_state(s$meta$study_id, tflplanner_home())
  expect_false(.reads_whole(st))
  st$made_by[[1L]] <- "0.0.0"
  expect_true(.reads_whole(st))
  # the app's own reload after an adoption: the short way, from the save this
  # session made (its state is not read into a study again); the person's: all
  a <- suppressMessages(open_study(s$meta$study_id))
  a$planner <- .spec_set_item(a$planner, id, "plan_digits", list(AGE = 1L), below_args = "rounding")
  suppressMessages(save_study(a))
  edit_file(file_of(s, "T-99-1"), "Demographics", "Another label")
  n <- 0L
  read <- .read_spec
  local_mocked_bindings(.read_spec = function(...) {
    n <<- n + 1L
    read(...)
  })
  of_state <- .study_of_state
  made <- 0L
  local_mocked_bindings(.study_of_state = function(...) {
    made <<- made + 1L
    of_state(...)
  })
  a <- .ai_reload_study(s$meta$study_id, unsaved = FALSE)
  expect_identical(made, 0L)
  expect_identical(n, 0L)
  expect_identical(a$planner$spec$outputs[["T-99-1"]]$label, "Another label")
  b <- reload_from_spec(s$meta$study_id)
  expect_identical(n, 1L)
  expect_identical(by_report(a$planner), by_report(b$planner))
})

test_that("what changed is checked: another report's ARD fault stops no report taken in, one of a change of the whole study does", {
  local_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
  id <- s$meta$study_id
  a <- s$planner$ard$analyses
  other <- a$output_id[!is.na(a$output_id)][1L]
  real <- .ard_spec
  local_mocked_bindings(.ard_spec = function(x) {
    if (other %in% x$analyses$output_id) stop("a fault of another report")
    real(x)
  })
  new_file(s, "T-99-1")
  .ai_toc_add(s$path, "T-99-1")
  o <- suppressMessages(open_study(id))
  expect_identical(o$spec$status, "adopted")
  expect_null(o$spec$problems)
  # the reports' definition changed for the whole study, with a report
  edit_file(file_of(s, "T-99-1"), "Demographics", "Another label")
  edit_file(file.path(s$path, "study.yml"), s$meta$title, "Another title")
  o <- suppressMessages(open_study(id))
  expect_identical(o$spec$status, "invalid")
  expect_match(o$spec$problems$message, "a fault of another report", fixed = TRUE, all = FALSE)
})
