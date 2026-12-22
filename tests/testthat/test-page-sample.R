# Step 4's page sample: the lines the report will print, and an outdated
# ARD said as step 3 says it

test_that("the sample's header lines are those the program's spec gives, as step 4's form reads them", {
  skip_on_cran()
  home <- local_home()
  p <- suppressMessages(sample_study_copy(home))$planner
  # (the sheets hold reports only: the header comes from the study's page)
  d <- .page_sample_lines(p, "header", "T-14-1-1")
  expect_identical(d$left, .pgs_lines(.pgs_spec(p), "T-14-1-1", "header")$left)
  expect_true("{COMPANY}" %in% d$left)
  # (a report with no preview yet: the lines are there round "(the table)")
  h <- as.character(.page_sample_html(p, "T-14-1-1", "SAMPLE-01", htmltools::div("(the table)")))
  expect_match(h, "rp-page-line head", fixed = TRUE)
  expect_match(h, "(the table)", fixed = TRUE)
  # (the study's tokens filled, as the program fills them)
  expect_false(grepl("{COMPANY}", h, fixed = TRUE))
})

test_that("an outdated ARD's last table is shown dimmed under one line; with none, the line alone", {
  t <- identity
  h <- as.character(.stale_ui(htmltools::tags$table("T"), t))
  expect_match(h, "ARD outdated: Update preview", fixed = TRUE)
  expect_match(h, "opacity: .4", fixed = TRUE)
  h <- as.character(.stale_ui(NULL, t))
  expect_match(h, "ARD outdated: Update preview", fixed = TRUE)
  expect_false(grepl("opacity", h, fixed = TRUE))
})

test_that("step 4's page sample says an outdated ARD as step 3 does", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  o <- tflspec::tfl_output("T-DM1", "table", template = list(
    name = "tflspec_v1/t_dm_baseline", population = "SAF", by = "TRT01A",
    continuous = "AGE", categorical = "SEX"))
  s$planner <- suppressMessages(.spec_add_template(s$planner, o, population = "SAF"))
  s <- suppressMessages(save_study(s, home = home))
  testthat::local_mocked_bindings(ard_preview_state = function(...) "outdated")
  shiny::testServer(server_for(s$meta$study_id), {
    session$setInputs(target = "T-DM1", nav = "make", step = "page")
    session$elapse(1000)
    expect_match(output$page_sample$html, "ARD outdated: Update preview", fixed = TRUE)
    expect_match(output$builder_preview$html, "ARD outdated: Update preview", fixed = TRUE)
  })
})

test_that("a count of the review reads as words with its number", {
  ja <- function(x) tr(x, "ja")
  expect_identical(.review_count(2L, "hand", ja), "\u624b\u3067\u8a2d\u5b9a 2")
  expect_identical(.review_count(2L, "hand", identity), "2 to set by hand")
})
