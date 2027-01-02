# A report's program is kept by the study's code lists it asked for, and by no
# other (#933): a list changed makes the programs again that are made of it, and
# a program whose text a list changes is never taken for current.

la_change <- function(p, name) {
  v <- study_codelist(p, name)[1:2]
  v$label[1L] <- "Another word"
  suppressMessages(set_study_codelist(p, name, v[rev(seq_len(nrow(v))), ]))
}
# (the truth: made with no code list rows, rows or resolved report kept)
la_body <- function(p, id) {
  .cl_memo$reports <- list()
  .rv_kept$reports <- list()
  .rv_kept$made <- list()
  .resolved_cache$kept <- NULL
  .body_hash(suppressWarnings(suppressMessages(program_code(p, id))))
}

test_that("lists of the study changed in turn: no program whose text changes keeps its key", {
  skip_on_cran()
  skip_if_quick()  # slow: the sample of 37 reports
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  s <- suppressMessages(open_study(s$path))
  p <- s$planner
  ids <- c("14.1.2", "14.1.4", "14.2.2.1", "14.3.4.3", "14.4.1", "16.2.1")
  .with_study_context(s$path, {
    was <- vapply(ids, function(id) .body_hash(suppressWarnings(suppressMessages(.program_code_last(p, id)))), "")
    keys <- lapply(stats::setNames(nm = ids), function(id) .program_key(p, id))
    look <- function(q) {
      # (what the app itself has for it is the same as made with nothing kept)
      app <- vapply(ids, function(id) .body_hash(suppressWarnings(suppressMessages(.program_code_last(q, id)))), "")
      now <- vapply(ids, function(id) la_body(q, id), "")
      expect_identical(app, now)
      text <- now != was
      key <- !vapply(ids, function(id) identical(.program_key(q, id), keys[[id]]), NA)
      expect_identical(ids[text & !key], character())
      c(text = sum(text), key = sum(key))
    }
    lists <- c("SEX", "PARAMCD", "TRT01A", "DCTREAS", "ATPT")
    n <- vapply(lists, function(nm) look(la_change(p, nm)), c(text = 0L, key = 0L))
    expect_gt(min(n["text", ]), 0L)
    # (and not every program for every list)
    expect_lt(max(n["key", c("SEX", "DCTREAS", "ATPT")]), length(ids) / 2)
    # a list the study had not, for a variable a report reads
    new <- suppressMessages(set_study_codelist(p, "REGION1", data.frame(value = c("N", "S"), label = c("North", "South"))))
    expect_gt(look(new)[["text"]], 0L)
  })
})

test_that("resolved first, then its program: the lists the kept answer asked for count for the program", {
  skip_on_cran()
  skip_if_quick()  # slow: the sample of 37 reports
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  s <- suppressMessages(open_study(s$path))
  p <- s$planner
  .with_study_context(s$path, {
    # (the screen reads the report before a save makes its program)
    suppressWarnings(.resolved_last(p$spec$outputs[["14.1.3"]], p$spec$study))
    p$sheets
    was <- .body_hash(.program_code_last(p, "14.1.3"))
    expect_true("TRT01A" %in% .program_lists(p, "14.1.3"))
    q <- la_change(p, "TRT01A")
    expect_false(identical(.body_hash(.program_code_last(q, "14.1.3")), was))
    expect_identical(.body_hash(.program_code_last(q, "14.1.3")), la_body(q, "14.1.3"))
  })
})

test_that("a list that was not there is asked for too: added later, the program is made again", {
  skip_on_cran()
  skip_if_quick()  # slow: the sample of 37 reports
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  s <- suppressMessages(open_study(s$path))
  p <- s$planner
  expect_false("REGION1" %in% study_codelists(p)$name)
  .with_study_context(s$path, {
    was <- .program_code_last(p, "14.1.4")
    expect_true("REGION1" %in% .program_lists(p, "14.1.4"))
    q <- suppressMessages(set_study_codelist(p, "REGION1", data.frame(value = c("N", "S"), label = c("North", "South"))))
    expect_false(identical(.body_hash(.program_code_last(q, "14.1.4")), .body_hash(was)))
  })
})

test_that("a save after one list is changed makes only its reports' programs, in a new session too", {
  skip_on_cran()
  skip_if_quick()  # slow: the sample of 37 reports
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  s <- suppressMessages(save_study(suppressMessages(open_study(s$path))))
  made <- new.env()
  real <- .program_code
  local_mocked_bindings(.program_code = function(x, output_id, date) {
    made$ids <- union(made$ids, output_id)
    real(x, output_id, date)
  })
  save_with <- function(s, name) {
    made$ids <- character()
    s$planner <- la_change(s$planner, name)
    suppressWarnings(suppressMessages(save_study(s)))
  }
  s <- save_with(s, "DCSREAS")
  expect_identical(made$ids, "14.1.2")
  # (nothing kept in the session: the record beside the programs says the lists)
  for (k in c("code", "key", "lists", "hash")) .program_cache[[k]] <- list()
  s <- suppressMessages(open_study(s$path))
  save_with(s, "EOSSTT")
  expect_identical(made$ids, "14.1.2")
})

test_that("a list's key holds all a program reads of it: codes, labels, looks, whose it is, which labels are missing", {
  cl <- list(A = c(x = "x"), B = c(y = "y"))
  key <- function(..., names = "A") .lists_of_key(structure(cl, ...), names)
  plain <- key()
  expect_false(identical(key(unlabelled = list(A = "x")), plain))
  expect_false(identical(key(display = list(A = list(x = list(color = "red")))), plain))
  expect_false(identical(key(from = c(A = "study")), plain))
  # (another list's are not in it; all of them when the names are not known)
  expect_identical(key(unlabelled = list(B = "y")), plain)
  expect_identical(.lists_of_key(cl, NULL), cl)
  expect_identical(.lists_of_key(cl, c("A", "*")), cl)
  # one that is not there, and then is
  expect_false(identical(.lists_of_key(cl["B"], "A"), plain))
})
