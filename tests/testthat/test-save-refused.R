# A save that stops says that nothing was saved, and where it stopped

test_that("a refused save names the report and the field as the screen calls it", {
  skip_on_cran()
  home <- local_home()
  suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  s <- suppressMessages(save_study(s, home = home))
  # (value labels that are no map, as a field once wrote them)
  args <- list(continuous = "AGE", value_labels = list(SEX = "Woman"))
  bad <- tflspec::tfl_output("T-VL", "table", template = list(name = "tflspec_v1/t_dm_baseline", args = args))
  notes <- list()
  local_mocked_bindings(showNotification = function(ui, ...) notes[[length(notes) + 1L]] <<- as.character(ui),
                        .package = "shiny")
  spec <- list.files(file.path(s$path, "spec"), recursive = TRUE, full.names = TRUE)
  before <- tools::md5sum(spec)
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    rv$p <- .spec_add_output(rv$p, bad)
    notes <<- list()
    session$setInputs(save = 1)
    expect_true(session$userData$dirty())
  })
  said <- paste(unlist(notes), collapse = " ")
  expect_match(said, "Nothing was saved. Report T-VL, ", fixed = TRUE)
  expect_match(said, "(value_labels):", fixed = TRUE)
  expect_match(said, "SEX", fixed = TRUE)
  expect_identical(tools::md5sum(spec), before)
  # an error of no report's: that nothing was saved, and the error
  p <- s$planner
  e <- simpleError("Could not write x.")
  expect_identical(.save_refused_text(e, p, p), "Nothing was saved. Could not write x.")
  expect_null(.save_refused_at("Could not write x.", p, p))
})
