# A change of the study's settings and its save do the work of the study,
# not of each report again (#738): a title, the ADaM levels.

# The ADaM levels applied from tflspec's example define.xml, saved
speed_define <- function(s) {
  f <- system.file("extdata", "define", "define.xml", package = "tflspec")
  testthat::skip_if_not(nzchar(f), "tflspec's example define.xml is not installed")
  testthat::skip_if_not_installed("xml2")
  dir.create(file.path(s$path, study_layout()[["adam"]]), recursive = TRUE, showWarnings = FALSE)
  file.copy(f, file.path(s$path, study_layout()[["adam"]], "define.xml"), overwrite = TRUE)
  invisible()
}

# The caches of the spec and the programs emptied: a run starts as a new
# R session would
speed_fresh_caches <- function() {
  .ard_spec_cache$kept <- NULL
  rm(list = ls(.program_cache, all.names = TRUE), envir = .program_cache)
  invisible()
}

# The four actions of #738 on a study in the app's server: the short title
# changed, saved; the ADaM levels (applied and saved first) cleared, saved.
# `count()` gives what was counted so far.  Gives the counts of each action.
speed_actions <- function(id, count, reset) {
  out <- list()
  suppressWarnings(shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    # (no report open: the test's page shows every tab, so the open one's
    # program too, which a person sees in its own tab alone)
    session$setInputs(target = .default_rows)
    session$setInputs(nav = "study_data", data_nav = "adam_levels")
    if (.study_adam_levels(rv$p) == "none") session$setInputs(adp_levels_press = 1)
    session$setInputs(save = 1L)
    expect_identical(.study_adam_levels(rv$p), "define_xml")
    step <- function(name, ...) {
      reset()
      session$setInputs(...)
      out[[name]] <<- count()
    }
    step("title", m_short_title = "Another short title")
    step("title_save", save = 2L)
    step("levels", adp_levels_press = 2)
    step("levels_save", save = 3L)
    session$setInputs(adp_add = "ADSL")
    step("then", adp_edit = list(dataset = "ADSL", text = "dplyr::mutate(NEWGRP = 1)"))
    step("then_save", save = 4L)
    expect_identical(.study_adam_levels(rv$p), "none")
    expect_false(session$userData$dirty())
  }))
  out
}

test_that("a settings change and its save count the same for any number of reports", {
  skip_on_cran()
  skip_if_quick()
  skip_if_no_define_levels()
  local_home()
  n <- new.env()
  ard <- .ard_spec
  prog <- program_code
  local_mocked_bindings(
    .ard_spec = function(...) {
      n$ard <- (n$ard %||% 0L) + 1L
      ard(...)
    },
    program_code = function(...) {
      n$prog <- (n$prog %||% 0L) + 1L
      prog(...)
    },
    .env = environment())
  count <- function() c(ard = n$ard %||% 0L, prog = n$prog %||% 0L)
  reset <- function() rm(list = ls(n), envir = n)
  # the sample (19 reports) and a study of two
  big <- suppressMessages(sample_study_copy())
  speed_define(big)
  p2 <- add_output(add_output(new_planner(), "T1", description = "one"), "T2", description = "two")
  small <- suppressMessages(new_study("SPEED2", planner = p2))
  speed_define(small)
  expect_gt(nrow(big$planner$outputs), 10L)
  res <- lapply(c(big = big$meta$study_id, small = "SPEED2"), function(id) {
    speed_fresh_caches()
    speed_actions(id, count, reset)
  })
  for (a in c("title", "title_save", "levels", "levels_save")) {
    # the ARD definition read once at most, for 2 reports as for 19 (none
    # when it is one of the last read)
    expect_lte(res$big[[a]][["ard"]], 1L, label = paste(a, "ARD reads"))
    expect_lte(res$small[[a]][["ard"]], 1L, label = paste(a, "ARD reads, two reports"))
  }
  # the R of a dataset: each report's program once at most
  expect_lte(res$big$then[["ard"]] + res$big$then_save[["ard"]], 2L)
  # the title is not in any report's program: none written again
  expect_identical(res$big$title[["prog"]], 0L)
  expect_identical(res$big$title_save[["prog"]], 0L)
})
