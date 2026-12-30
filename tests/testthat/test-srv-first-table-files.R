# The Data tab's datasets list: only the datasets whose file is there
# (spec 1-10-1-2, 1-10-1-3), the rows with no file kept in data.yml as they are.

# a study whose catalog has ADA (file), ADB (no file) and ADC (file, in the
# form `adc_ext`)
files_study <- function(adc_ext = "rds", id = "DF") {
  p <- add_output(new_planner(), "T-1", at = "end")
  p <- set_ard_rows(p, "datasets", "",
                    data.frame(dataset = c("ADA", "ADB", "ADC"), level = "ADaM",
                               path = c("data/adam/ada.rds", "data/adam/adb.rds",
                                        "data/adam/adc.rds"),
                               derive = NA_character_, stringsAsFactors = FALSE))
  s <- new_study(id, planner = p)
  dir.create(file.path(s$path, "data", "adam"), recursive = TRUE, showWarnings = FALSE)
  saveRDS(data.frame(USUBJID = "S-1"), file.path(s$path, "data", "adam", "ada.rds"))
  saveRDS(data.frame(USUBJID = "S-1"), file.path(s$path, "data", "adam", paste0("adc.", adc_ext)))
  s
}

grid_of <- function(output) {
  jsonlite::fromJSON(output[["hot_ard_datasets"]], simplifyVector = FALSE)$x
}

grid_col <- function(w, col) {
  vapply(w$data, function(r) r[[match(col, unlist(w$colHeaders))]], "")
}

test_that("the list shows only the datasets with a file; another extension counts (1-10-1-2)", {
  local_home()
  files_study(adc_ext = "xpt")
  shiny::testServer(server_for("DF"), {
    rv <- session$userData$rv
    session$setInputs(nav = "study_data", data_pill = "adam")
    expect_identical(grid_col(grid_of(output), "dataset"), c("ADA", "ADC"))
    expect_null(output$data_empty$html)
    # the row with no file stays in the catalog
    expect_true("ADB" %in% ard_rows(rv$p, "datasets", "")$dataset)
  })
})

test_that("an edit in the list, saved, keeps the rows not shown as they were, where they were", {
  local_home()
  s <- files_study()
  shiny::testServer(server_for("DF"), {
    session$setInputs(nav = "study_data", data_pill = "adam")
    w <- grid_of(output)
    hdr <- unlist(w$colHeaders)
    data <- w$data
    data[[1L]][[match("derive", hdr)]] <- "edited"
    session$setInputs(hot_ard_datasets = list(
      data = data,
      changes = list(event = "afterChange",
                     changes = list(list(0L, "derive", "", "edited"))),
      params = list(planner_key = w$planner_key, rClass = "data.frame",
                    rColHeaders = as.list(hdr), rColClasses = w$rColClasses,
                    rDataDim = list(length(data), length(hdr)))))
    session$setInputs(save = 1L)
  })
  ds <- yaml::read_yaml(file.path(s$path, "spec", "data.yml"))$datasets
  expect_identical(vapply(ds, function(r) r$dataset, ""), c("ADA", "ADB", "ADC"))
  expect_identical(ds[[1L]]$derive, "edited")
  expect_identical(ds[[2L]]$path, "data/adam/adb.rds")
  expect_identical(ds[[2L]]$level, "ADaM")
  expect_null(ds[[2L]]$derive)
})

test_that("no dataset with a file: the tab asks to add files instead of a grid (1-10-1-3)", {
  local_home()
  p <- set_ard_rows(add_output(new_planner(), "T-1", at = "end"), "datasets", "",
                    data.frame(dataset = "ADSL", level = "ADaM", path = "data/adam/adsl.rds",
                               derive = NA_character_, stringsAsFactors = FALSE))
  new_study("DE", planner = p)
  shiny::testServer(server_for("DE"), {
    session$setInputs(nav = "study_data", data_pill = "adam")
    expect_match(output$data_empty$html, "No dataset with a file in data/adam/ yet.", fixed = TRUE)
    expect_error(output[["hot_ard_datasets"]])
  })
})

test_that("a row typed whose file is not there is kept, and the user is told", {
  local_home()
  files_study()
  notes <- character()
  local_mocked_bindings(showNotification = function(ui, ...) {
    notes <<- c(notes, paste(as.character(ui), collapse = " "))
    invisible("id")
  }, .package = "shiny")
  shiny::testServer(server_for("DF"), {
    rv <- session$userData$rv
    session$setInputs(nav = "study_data", data_pill = "adam")
    w <- grid_of(output)
    hdr <- unlist(w$colHeaders)
    data <- w$data
    new <- as.list(rep("", length(hdr)))
    new[[match("dataset", hdr)]] <- "ADX"
    new[[match("path", hdr)]] <- "data/adam/adx.rds"
    data[[length(data) + 1L]] <- new
    session$setInputs(hot_ard_datasets = list(
      data = data,
      changes = list(event = "afterChange",
                     changes = list(list(length(data) - 1L, "path", "", "data/adam/adx.rds"))),
      params = list(planner_key = w$planner_key, rClass = "data.frame",
                    rColHeaders = as.list(hdr), rColClasses = w$rColClasses,
                    rDataDim = list(length(data), length(hdr)))))
    expect_identical(ard_rows(rv$p, "datasets", "")$dataset, c("ADA", "ADB", "ADC", "ADX"))
    expect_true(any(grepl("ADX: kept in the data catalog, and listed here once its file is there.",
                          notes, fixed = TRUE)))
  })
})
