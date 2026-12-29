# A study uses one template series: a folder with several (copied in by hand)
# is not opened, whatever the way in, and the app goes on (#1556); the New
# study dialog shows a series that is not chosen as such (#1553).

os_study <- function(id = "ONE-1") suppressMessages(create_study(id, series = test_series))
# another series copied into the study by hand
os_add <- function(path, name = "acme_v1") {
  to <- file.path(.series_copy_root(path), name)
  dir.create(to)
  file.copy(list.files(file.path(.series_copy_root(path), test_series), full.names = TRUE), to, recursive = TRUE)
  invisible(to)
}
os_said <- "several template series: acme_v1, tflspec_v1. A study uses one"

test_that("a folder with two series is not opened, from R by ID and by folder, nor registered", {
  local_home()
  s <- os_study()
  more <- os_add(s$path)
  before <- tools::md5sum(list.files(s$path, recursive = TRUE, full.names = TRUE, all.files = TRUE))
  for (from in c("ONE-1", s$path)) {
    e <- expect_error(suppressMessages(open_study(from)), os_said, fixed = TRUE)
    expect_s3_class(e, "tflplanner_several_series")
  }
  unregister_study("ONE-1")
  expect_error(suppressMessages(register_study(s$path)), os_said, fixed = TRUE)
  expect_error(suppressMessages(open_study(s$path)), os_said, fixed = TRUE)
  after <- tools::md5sum(list.files(s$path, recursive = TRUE, full.names = TRUE, all.files = TRUE))
  expect_identical(after[basename(names(after)) != ".Rproj.user"][names(before)], before)
  # one left: the study opens
  unlink(more, recursive = TRUE)
  expect_identical(suppressMessages(open_study(s$path))$path, s$path)
})

test_that("the message is said in the app's language", {
  local_home()
  s <- os_study()
  os_add(s$path)
  e <- tryCatch(suppressMessages(open_study("ONE-1")), error = identity)
  st <- .strings()
  ja <- .error_text(e, function(en) st$ja[match(en, st$en)])
  expect_match(ja, "acme_v1, tflspec_v1", fixed = TRUE)
  expect_false(grepl("A study uses one", ja, fixed = TRUE))
})

test_that("the app goes on: the last study, one opened from the list, another after it", {
  skip_on_cran()
  local_home()
  os_study("TWO-1")
  os_study("ONE-1")
  bad <- os_study("BAD-1")
  os_add(bad$path)
  said <- character()
  local_mocked_bindings(showNotification = function(ui, ...) said <<- c(said, as.character(ui)), .package = "shiny")
  # the last study, and the one the app is started with
  expect_true(.opens_at_start("BAD-1"))
  expect_s3_class(.session_study(bad$path), "tflplanner_several_series")
  for (start in list(NULL, .session_study(bad$path))) {
    said <- character()
    .set_config("last_study", "BAD-1")
    shiny::testServer(function(input, output, session) app_server(input, output, session, start), {
      session$flushReact()
      expect_match(paste(said, collapse = " "), os_said, fixed = TRUE)
      expect_null(.code_context$root)
      said <<- character()
      session$setInputs(reg_path = bad$path, reg_ok = 1L)
      session$setInputs(studies_rows_current = 1:3, studies_dbl = match("BAD-1", list_studies()$study_id))
      session$setInputs(studies_dbl = match("TWO-1", list_studies()$study_id))
      expect_false(session$isClosed())
      expect_match(paste(said, collapse = " "), "TWO-1", fixed = TRUE)
      expect_identical(basename(.code_context$root), "TWO-1")
    })
  }
})

test_that("New study: the sample's and a copied study's series are shown, not chosen", {
  local_home()
  ui <- as.character(.new_study_series_ui())
  sel <- function(h, id) regmatches(h, regexpr(sprintf("<select[^>]*id=\"%s\"[^>]*>", id), h))
  expect_match(sel(ui, "ns_series_sample"), "disabled", fixed = TRUE)
  expect_false(grepl("disabled", sel(ui, "ns_series"), fixed = TRUE))
  expect_match(ui, "The sample study is made with this series.", fixed = TRUE)
  # the choice for an empty study is an input of its own: showing the
  # sample's does not change it
  expect_match(ui, "input.ns_from == &#39;empty&#39;|input.ns_from == 'empty'")
  s <- os_study()
  kept <- as.character(.series_copied_input(s$path))
  expect_match(sel(kept, "ns_series_kept"), "disabled", fixed = TRUE)
  expect_match(kept, test_series, fixed = TRUE)
  # (a study with no copy: chosen)
  unlink(.series_copy_root(s$path), recursive = TRUE)
  none <- as.character(.series_copied_input(s$path))
  expect_length(sel(none, "ns_series_src"), 1L)
  expect_false(grepl("disabled", none, fixed = TRUE))
})
