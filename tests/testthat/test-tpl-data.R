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
  path_of <- function(p, v) {
    d <- ard_rows(p, "datasets", "")
    d$path[i] <- v
    set_ard_rows(p, "datasets", "", d)
  }
  p <- path_of(p, sub("[.]xpt$", ".rds", xpt))
  expect_null(.tpl_data_cols(s$path, p)$ADSL)
  # pointed at the .xpt: its columns
  p <- path_of(p, xpt)
  expect_true(all(c("USUBJID", "SEX", "AGE") %in% names(.tpl_data_cols(s$path, p)$ADSL)))
})
