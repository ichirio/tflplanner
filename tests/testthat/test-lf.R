lf_home <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "ws")))
  home
}

lf_planner <- function() {
  p <- add_output(program_planner(), "L1", type = "listing")
  p <- add_output(p, "F1", type = "figure")
  p <- set_ard_rows(p, "datasets", "", data.frame(
    dataset = c("ADAE", "ADSL", "AE"), level = c("ADaM", "ADaM", "SDTM"),
    path = c("data/adam/adae.rds", "data/adam/adsl.rds", "data/sdtm/ae.rds")))
  p <- set_lf_rows(p, "listings", "L1", data.frame(
    type = "multiline", dataset = "ADAE", where = "AESEV == \"SEVERE\"",
    sort = "TRTA | -ASTDT", max_rows = "20"))
  p <- set_lf_rows(p, "listing_cols", "L1", data.frame(
    vars = c("TRTA", "USUBJID", "AEBODSYS | AEDECOD"),
    label = c("Treatment", "Subject", "SOC/\\nPT"),
    width = c("20", "14", "40"), collapse_repeats = c(NA, "TRUE", NA)))
  p <- set_report_datasets(p, "F1", "ADSL")
  p
}

test_that("a listing in rows becomes its program", {
  p <- lf_planner()
  code <- unlist(strsplit(data_lines(p, "L1"), "\n", fixed = TRUE))
  expect_true("adae <- readRDS(\"data/adam/adae.rds\")" %in% code)
  expect_true("data <- adae |>" %in% code)
  expect_true("  dplyr::filter(AESEV == \"SEVERE\") |>" %in% code)
  expect_true("  dplyr::arrange(TRTA, dplyr::desc(ASTDT)) |>" %in% code)
  expect_true(any(grepl("collapse_repeats = TRUE", code, fixed = TRUE)))
  expect_true(any(grepl("\"SOC/\\nPT\"", code, fixed = TRUE)))
  expect_true(any(grepl("max_rows = 20", code, fixed = TRUE)))
  expect_silent(parse(text = program_code(p, "L1")))
  # R added to its data (the row's `then`): one more step, after the order
  p <- .set_listing_then(p, "L1", "dplyr::mutate(X = 1)")
  code <- unlist(strsplit(program_code(p, "L1"), "\n", fixed = TRUE))
  order <- grep("dplyr::arrange(", code, fixed = TRUE)
  expect_gt(length(order), 0L)
  expect_gt(grep("dplyr::mutate(X = 1)", code, fixed = TRUE), max(order))
  # (a listing has no rework)
  expect_error(set_report_process_code(p, "L1", "data$X <- 1"), "a listing has no rework", fixed = TRUE)
})

test_that("a figure with no design reads its data; its content its code", {
  p <- lf_planner()
  code <- data_lines(p, "F1")
  expect_true("adsl <- readRDS(\"data/adam/adsl.rds\")" %in% code)
  expect_true(any(grepl("still to be written", code)))
  # the figure style of the company standards, and the checks
  expect_true('source("programs/tfl/fig_setup.R")' %in% code)
  # its content step its own code: what it leaves goes to the report
  p <- set_step_code(p, "F1", "content", "content <- list(1)")
  code <- data_lines(p, "F1")
  expect_true("adsl <- readRDS(\"data/adam/adsl.rds\")" %in% code)
  expect_true("content <- report_content(content)" %in% code)
  expect_true("  rtf_figures(content)" %in% program_code(p, "F1"))
  expect_true(any(startsWith(data_lines(p, "F1"), "content <- fig_sized(content, ")))
})

test_that("listing and figure rows follow the report and are saved", {
  lf_home()
  p <- lf_planner()
  q <- copy_output(p, "L1", "L2")
  expect_equal(nrow(lf_rows(q, "listing_cols", "L2")), 3)
  q <- rename_output(q, "L2", "L3")
  expect_equal(nrow(lf_rows(q, "listings", "L3")), 1)
  expect_identical(remove_output(q, "L3")$lf, p$lf)

  s <- new_study("LF1", planner = p)
  expect_true(file.exists(file.path(s$path, "spec", "outputs", "L1.yml")))
  expect_identical(open_study("LF1")$planner$lf, s$planner$lf)
  unregister_study("LF1")
  expect_identical(register_study(s$path)$planner$lf, s$planner$lf)

  saveRDS(cards::ADAE, file.path(s$path, "data", "adam", "adae.rds"))
  pages <- preview_listing(open_study("LF1"), "L1")
  expect_s3_class(pages[[1]], "rtftable")
  expect_match(as.character(preview_html(pages, align = "left")),
               "rp-pv-left")
})
