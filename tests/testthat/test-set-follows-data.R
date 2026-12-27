# The report's analysis set follows the data that carries it: what is chosen
# for the data -- another set, none -- is what the saved file says, read anew.

sf_study <- function(env = parent.frame()) {
  local_home(env = env)
  suppressMessages(.create_sample01(run = FALSE))
  open_study("SAMPLE-01")
}
sf_own <- function(p, id) p$outputs$population[match(id, p$outputs$output_id)]
sf_sets <- function(p, id) {
  d <- .adata_rows(p, id)
  stats::setNames(d$population_id, d$data_id)
}
sf_change <- function(p, id, pop, data_id = NULL) {
  d <- .adata_rows(p, id)
  d <- d[if (is.null(data_id)) which(!is.na(d$population_id))[1L] else match(data_id, d$data_id), ]
  set_analysis_data(p, id, d$data_id, from = d$from, population_id = pop, where = d$where, add = d$add,
                    derive = d$derive, distinct = d$distinct, subjects_in = d$subjects_in, keep = d$keep,
                    old = d$data_id)
}
# the study saved and read from its files alone
sf_again <- function(s, p) {
  s$planner <- p
  suppressMessages(save_study(s))
  .planner_from_yaml(s$path)
}

test_that("2-3-5: the data that carries the report's set changed to none or another: the file, read anew, says the same", {
  s <- sf_study()
  for (id in c("T-14-1-1", "T-14-1-2", "F-14-2-4")) {
    if (!is.null(.tpl_of(s$planner, id))) next
    for (pop in c(NA, "SCRF", "SAF")) {
      p <- sf_change(open_study("SAMPLE-01")$planner, id, pop, .adata_rows(s$planner, id)$data_id[1L])
      expect_identical(sf_own(p, id), as.character(pop), label = paste(id, pop))
      q <- sf_again(open_study("SAMPLE-01"), p)
      expect_identical(sf_sets(q, id), sf_sets(p, id), label = paste(id, pop, "rows"))
      expect_identical(report_population(q, id), report_population(p, id), label = paste(id, pop, "set"))
      f <- readLines(file.path(s$path, "spec", "outputs", paste0(id, ".yml")))
      expect_identical(any(grepl("population:", f)), !is.na(pop), label = paste(id, pop, "file"))
    }
  }
})

test_that("2-3-5: a second data with a set of its own keeps it, and the report's set is what the rows say", {
  s <- sf_study()
  id <- "T-14-1-1"
  p <- set_analysis_data(s$planner, id, "adsl_den", from = "ADSL", population_id = "SCRF")
  # (BIGN's data still says the report's set; an added data is no change of it)
  expect_identical(sf_own(p, id), "SAF")
  p <- sf_change(p, id, NA, "adsl_saf")
  expect_identical(sf_sets(p, id), c(adsl_saf = NA, adsl_den = "SCRF"))
  expect_identical(sf_own(p, id), "SCRF")
  q <- sf_again(s, p)
  expect_identical(sf_sets(q, id), sf_sets(p, id))
  expect_identical(sf_own(q, id), sf_own(p, id))
  # the sheet edited, and a data removed, go the same way
  d <- .adata_rows(s$planner, id)
  d$population_id <- NA
  expect_identical(sf_own(set_ard_rows(s$planner, "analysis_data", id, d), id), NA_character_)
  p <- set_analysis_data(s$planner, id, "adsl_den", from = "ADSL", population_id = "SAF")
  expect_identical(sf_own(remove_analysis_data(p, id, "adsl_den"), id), "SAF")
})

test_that("2-3-5: the report's set chosen on the report still moves its data, and a template's report keeps its own", {
  s <- sf_study()
  p <- set_report_population(s$planner, "T-14-1-1", "SCRF")
  expect_identical(sf_own(p, "T-14-1-1"), "SCRF")
  tpl <- Filter(function(id) !is.null(.tpl_of(s$planner, id)), s$planner$outputs$output_id)
  for (id in utils::head(tpl, 2L)) {
    x <- s$planner
    x$ard$analysis_data$population_id[x$ard$analysis_data$output_id == id] <- NA
    expect_identical(.set_follows_data(s$planner, x, id), x)
  }
})

test_that("2-3-5: Undo puts the report's set back with its data's, a report renamed keeps it, and the header says no set", {
  s <- sf_study()
  id <- "T-14-1-1"
  # (the sample writes its header's text of the set itself: here the set's own)
  tk <- s$planner$sheets$tokens
  s$planner$sheets$tokens <- tk[!(tk$output_id %in% id & tk$name %in% "OUTPUT_POPULATION"), ]
  tk <- .with_population_tokens(s$planner)$sheets$tokens
  expect_identical(tk$value[tk$output_id %in% id & tk$name %in% "OUTPUT_POPULATION"], "Safety Analysis Set")
  p <- sf_change(s$planner, id, NA)
  back <- .form_restore(p, s$planner, p)
  expect_identical(sf_own(back, id), "SAF")
  expect_identical(sf_sets(back, id), sf_sets(s$planner, id))
  # the header's text of the set: none, not the letters NA
  tk <- .with_population_tokens(p)$sheets$tokens
  expect_false(any(tk$output_id %in% id & tk$name %in% "OUTPUT_POPULATION"))
  s$planner <- p
  suppressMessages(save_study(s))
  code <- paste(readLines(file.path(s$path, "programs", "tfl", paste0(id, ".R"))), collapse = "\n")
  expect_no_match(code, "Safety", fixed = TRUE)
  expect_no_match(code, "OUTPUT_POPULATION *= *\"?NA")
})

test_that("2-3-5: a report of no set copied or renamed has none, in its file as well", {
  s <- sf_study()
  p <- sf_change(s$planner, "T-14-1-1", NA)
  p <- copy_output(p, "T-14-1-1", "T-14-1-9")
  p <- rename_output(p, "T-14-1-1", "T-14-1-0")
  q <- sf_again(s, p)
  for (id in c("T-14-1-9", "T-14-1-0")) {
    expect_identical(sf_own(p, id), NA_character_, label = id)
    expect_identical(report_population(q, id), NA_character_, label = id)
    expect_identical(sf_sets(q, id), c(adsl_saf = NA_character_), label = id)
  }
})
