# A report's program is kept by the study's code lists it asked for, and by no
# other (#933): a list changed makes the programs again that are made of it, and
# a program whose text a list changes is never taken for current.

la_change <- function(p, name) {
  v <- study_codelist(p, name)[1:2]
  v$label[1L] <- "Another word"
  suppressMessages(set_study_codelist(p, name, v[rev(seq_len(nrow(v))), ]))
}
la_body <- function(p, id) .body_hash(suppressWarnings(suppressMessages(program_code(p, id))))

test_that("every list of the study changed in turn: no program whose text changes keeps its key", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
  s <- suppressMessages(open_study(s$path))
  p <- s$planner
  ids <- c("14.1.1", "14.1.2", "14.1.3", "14.2.2.1", "14.3.4.3", "14.3.6.1", "14.4.1", "16.2.1", "16.2.7")
  .with_study_context(s$path, {
    was <- vapply(ids, function(id) .body_hash(suppressWarnings(suppressMessages(.program_code_last(p, id)))), "")
    keys <- lapply(stats::setNames(nm = ids), function(id) .program_key(p, id))
    look <- function(q) {
      text <- vapply(ids, function(id) la_body(q, id), "") != was
      key <- !vapply(ids, function(id) identical(.program_key(q, id), keys[[id]]), NA)
      expect_identical(ids[text & !key], character())
      c(text = sum(text), key = sum(key))
    }
    n <- vapply(study_codelists(p)$name, function(nm) look(la_change(p, nm)), c(text = 0L, key = 0L))
    expect_gt(sum(n["text", ]), 0L)
    # (and not every program for every list)
    expect_lt(max(n["key", c("DCSREAS", "SEX", "RACE")]), length(ids))
    # a list the study had not, for a variable a report reads
    new <- suppressMessages(set_study_codelist(p, "REGION1", data.frame(value = c("N", "S"), label = c("North", "South"))))
    expect_false("REGION1" %in% names(n["key", ]))
    look(new)
  })
})

test_that("resolved first, then its program: the lists the kept answer asked for count for the program", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
  s <- suppressMessages(open_study(s$path))
  p <- s$planner
  .with_study_context(s$path, {
    # (the screen reads the report before a save makes its program)
    suppressWarnings(.resolved_last(p$spec$outputs[["14.1.3"]], p$spec$study))
    p$sheets
    was <- .body_hash(.program_code_last(p, "14.1.3"))
    expect_true("SEX" %in% .program_lists(p, "14.1.3"))
    q <- la_change(p, "SEX")
    expect_false(identical(.body_hash(.program_code_last(q, "14.1.3")), was))
    expect_identical(.body_hash(.program_code_last(q, "14.1.3")), la_body(q, "14.1.3"))
  })
})

test_that("a list that was not there is asked for too: added later, the program is made again", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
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
  local_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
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
