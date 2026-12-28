# What a new user does first (tflplanner#1531): a new study with no report,
# the first one put in by the Add dialog, an edit, a save, the study opened
# again.  In the quick check too.

# (in the app: `edit(session, rv)` changes the report made)
first_report <- function(study, type, tpl, id, edit) {
  shown <- watch_add()
  shiny::testServer(server_for(study), {
    rv <- session$userData$rv
    expect_identical(nrow(rv$p$outputs), 0L)
    do.call(session$setInputs, c(list(add = 1, modal_type = type, modal_id = id, modal_desc = "First report",
                                      modal_section = "14.1 First"),
                                 stats::setNames(list(tpl), paste0("modal_tpl_", type))))
    session$setInputs(add_ok = 1)
    expect_identical(rv$p$outputs$output_id, id)
    open_report(session, id)
    edit(session, rv)
    session$setInputs(save = 1)
    expect_identical(add_notes(shown)[vapply(shown$notes, function(n) identical(n$type, "error"), NA)], character())
  })
  open_study(study)$planner
}

test_that("the first report of a new study, a table: added, an analysis given, saved, and there when opened again", {
  skip_on_cran()
  local_home()
  suppressMessages(new_study("FIRST-1"))
  p <- first_report("FIRST-1", "table", "tflspec_v1/page_standard", "14.1.1", function(session, rv) {
    rv$p <- set_ard_rows(rv$p, "analyses", "14.1.1", data.frame(
      analysis_id = "A1", method = "categorical", variables = "SEX", by = "TRT01A"))
  })
  expect_identical(p$outputs$output_id, "14.1.1")
  expect_identical(p$outputs$description, "First report")
  expect_identical(p$outputs$section, "14.1 First")
  expect_identical(p$ard$analyses$variables, "SEX")
  expect_identical(.toc_ids(p$spec$study$toc$outputs), "14.1.1")
})

# (a folder the AI kit made, taken in: its spec/toc.yml names no `outputs`)
test_that("the first report of a study the AI kit made: by the dialog and by a call, its analysis is written", {
  skip_on_cran()
  home <- local_home()
  an <- data.frame(analysis_id = "A1", method = "categorical", variables = "SEX", by = "TRT01A")
  e2e_study("KIT-1", "adsl", home)
  expect_null(open_study("KIT-1")$planner$spec$study$toc$outputs)
  p <- first_report("KIT-1", "table", "tflspec_v1/page_standard", "14.1.1", function(session, rv) {
    rv$p <- set_ard_rows(rv$p, "analyses", "14.1.1", an)
  })
  expect_identical(p$outputs$output_id, "14.1.1")
  expect_identical(p$ard$analyses$variables, "SEX")
  e2e_study("KIT-2", "adsl", home)
  s <- open_study("KIT-2")
  s$planner <- set_ard_rows(add_output(s$planner, "T-1", "First"), "analyses", "T-1", an)
  suppressMessages(save_study(s))
  p <- open_study("KIT-2")$planner
  expect_identical(p$outputs$output_id, "T-1")
  expect_identical(p$ard$analyses$variables, "SEX")
})

test_that("the first report of a new study, a listing and a figure: added, its title changed, saved, and there when opened again", {
  skip_on_cran()
  local_home()
  for (k in list(c("listing", "tflspec_v1/page_standard"), c("figure", "tflspec_v1/style_figure"))) {
    study <- paste0("FIRST-", k[1L])
    suppressMessages(new_study(study))
    p <- first_report(study, k[1L], k[2L], "16.2.1", function(session, rv) {
      session$setInputs(description = "Another title")
    })
    expect_identical(p$outputs$output_id, "16.2.1", info = k[1L])
    expect_identical(p$outputs$description, "Another title", info = k[1L])
  }
})
