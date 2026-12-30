test_that("a template card reads the study's data through spec/data.yml: an .xpt too (#518)", {
  skip_if_not_installed("haven")
  home <- local_home()
  d <- file.path(studies_root(home), "XPT-1")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  df <- tflspec::adsl
  for (v in names(df)) if (is.factor(df[[v]])) df[[v]] <- as.character(df[[v]])
  haven::write_xpt(df, file.path(d, "adam", "adsl.xpt"))
  invisible(tfl_ai_study_init(d, adam = "adam", study_id = "XPT-1", overwrite = TRUE))
  invisible(tfl_copy_templates(d, series = test_series))
  s <- suppressMessages(open_study(d, home = home))
  got <- .tpl_data_cols(s$path, s$planner)
  expect_true("ADSL" %in% names(got))
  expect_true(all(c("USUBJID", "SAFFL") %in% names(got$ADSL)))
  # (no planner: the .rds files under data/, as before -- none here)
  expect_identical(.tpl_data_cols(s$path), list())
})

test_that("a template card shows the .xpt's columns once data.yml points at it (none read was not kept)", {
  skip_if_not_installed("haven")
  home <- local_home()
  d <- file.path(studies_root(home), "XPT-2")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  df <- data.frame(USUBJID = c("X-1", "X-2"), SEX = c("F", "M"), AGE = c(40, 50))
  haven::write_xpt(df, file.path(d, "adam", "adsl.xpt"))
  invisible(tfl_ai_study_init(d, adam = "adam", study_id = "XPT-2", overwrite = TRUE))
  invisible(tfl_copy_templates(d, series = test_series))
  s <- suppressMessages(open_study(d, home = home))
  # data.yml at an .rds not given: nothing to read
  p <- s$planner
  i <- toupper(p$ard$datasets$dataset) == "ADSL"
  xpt <- p$ard$datasets$path[i]
  p$ard$datasets$path[i] <- sub("[.]xpt$", ".rds", xpt)
  expect_null(.tpl_data_cols(s$path, p)$ADSL)
  # pointed at the .xpt: its columns
  p$ard$datasets$path[i] <- xpt
  expect_true(all(c("USUBJID", "SEX", "AGE") %in% names(.tpl_data_cols(s$path, p)$ADSL)))
})

test_that("a study opened: its page reads ADSL alone, the other data are read once, behind the first screen", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  all <- toupper(stats::na.omit(s$planner$ard$datasets$dataset))
  expect_gt(length(all), 2L)
  rm(list = ls(.tpl_cols_cache), envir = .tpl_cols_cache)
  asked <- list()
  read <- .study_data
  local_mocked_bindings(.study_data = function(study, datasets) {
    asked[[length(asked) + 1L]] <<- datasets
    read(study, datasets)
  }, .runs_state_bg_running = function(...) TRUE, .runs_state_saved = function(...) FALSE)
  # one alone, before the others are kept and after
  one <- .tpl_data_cols(s$path, s$planner, only = "ADSL")
  expect_identical(names(one), "ADSL")
  expect_identical(asked, list("ADSL"))
  expect_identical(.tpl_data_cols(s$path, s$planner)["ADSL"], one)
  expect_identical(.tpl_data_cols(s$path, s$planner, only = "ADSL"), one)
  expect_length(asked, 2L)
  # (the .rds files under data/, no planner given)
  expect_identical(names(.tpl_data_cols(s$path, only = "ADSL")), intersect("ADSL", names(.tpl_data_cols(s$path))))

  rm(list = ls(.tpl_cols_cache), envir = .tpl_cols_cache)
  asked <- list()
  shiny::testServer(server_for(s$meta$study_id), {
    session$setInputs(nav = "study")
    html <- paste(as.character(output$study_detail$html), collapse = "")
    expect_match(html, "study_treatment", fixed = TRUE)
    expect_match(html, "USUBJID", fixed = TRUE)
    expect_true("ADSL" %in% unlist(asked[lengths(asked) == 1L]))
    for (i in 1:40) {
      later::run_now(0.06)
      session$flushReact()
    }
    expect_identical(sum(lengths(asked) == length(all)), 1L)
  })
})
