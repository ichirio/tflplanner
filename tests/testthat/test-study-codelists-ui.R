# 1-7-1, 1-7-1-1: the Data tab's code lists: where each comes from, a list's
# values at a click, shown only.  Fictional data (SAMPLE-01).

skip_on_cran()

test_that("the table and a list's card say what study_codelists() says", {
  same <- function(x) x
  d <- data.frame(name = c("SEX", "RACE", "TRT01A", "CL.SEX"), variables = c("SEX", "RACE", "ADSL.TRT01A | ADAE.TRT01A", NA),
                  n = c(2L, 3L, 2L, 2L), from = c("series", "changed", "added", "define"),
                  used_by = NA, own_list = c(NA, "T-1 | T-2", NA, NA), stringsAsFactors = FALSE)
  v <- .scl_table(d, same)
  expect_identical(v$From, c("As the series has it", "The series', changed in this study", "Added in this study", "define.xml"))
  expect_identical(v$Variables[3:4], c("ADSL.TRT01A, ADAE.TRT01A", "-"))
  expect_identical(v[["Reports with their own list"]][1:2], c("-", "T-1, T-2"))
  # a value the series has not: said in a changed list alone
  val <- data.frame(value = c("ASIAN", "OTHER"), label = c("Asian", "Other"), in_series = c(TRUE, FALSE))
  h <- as.character(.scl_card("RACE", "changed", val, same))
  expect_identical(lengths(regmatches(h, gregexpr("not in the series' list", h, fixed = TRUE))), 1L)
  val$in_series <- NA
  expect_false(grepl("not in the series", as.character(.scl_card("TRT01A", "added", val, same)), fixed = TRUE))
})

test_that("the page follows the study: a list clicked shows its values, a changed one its new ones", {
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    before <- rv$p
    session$setInputs(nav = "study_data", data_nav = "codelists")
    d <- study_codelists(rv$p)
    expect_match(output$scl_values$html, "Click a list to see its values", fixed = TRUE)
    for (nm in d$name) {
      session$setInputs(scl_list_rows_selected = match(nm, d$name))
      expect_match(output$scl_values$html, htmltools::htmlEscape(study_codelist(rv$p, nm)$value[1L]), fixed = TRUE, info = nm)
    }
    # nothing here edits the study
    expect_identical(rv$p, before)
    session$setInputs(scl_list_rows_selected = match("SEX", d$name))
    rv$p <- set_study_codelist(rv$p, "SEX", data.frame(value = c("M", "F"), label = c("Men", "Women")))
    session$flushReact()
    expect_match(output$scl_values$html, "Women", fixed = TRUE)
    # a click taken back: no list
    session$setInputs(scl_list_rows_selected = NULL)
  })
})
