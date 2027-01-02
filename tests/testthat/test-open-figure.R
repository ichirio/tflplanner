# Opening a report: a card's field is made once for all it is made from, and
# what the page does not show yet is made after the card

test_that("a field is made once; another value, name, file or language makes another", {
  rm(list = ls(.html_kept), envir = .html_kept)
  n <- 0L
  real <- .field_frame
  local_mocked_bindings(.field_frame = function(...) {
    n <<- n + 1L
    real(...)
  })
  f <- function(value = "AGE", help = "which", lang = "en", choices = c("AGE", "SEX"), from = "own", tips = NULL) {
    as.character(.with_badge_files(tips, arg_field("tpl_c1", "var", type = "column", value = value, help = help,
                                                   choices = choices, from = from, lang = lang)))
  }
  first <- f()
  expect_identical(f(), first)
  expect_identical(n, 1L)
  others <- c(f("SEX"), f(help = "another"), f(lang = "ja"), f(choices = c("AGE", "RACE")), f(from = "template:x"),
              f(from = "template:x", tips = c(template = "the file a.yml")),
              f(from = "template:x", tips = c(template = "the file b.yml")))
  expect_identical(n, 8L)
  expect_identical(anyDuplicated(c(first, others)), 0L)
  # the text is the one a field made anew has
  kept <- f("SEX")
  rm(list = ls(.html_kept), envir = .html_kept)
  expect_identical(f("SEX"), kept)
  expect_match(kept, "<option value=\"SEX\" selected>", fixed = TRUE)
  # a card adds its own line to one: the kept one stays as it was
  x <- arg_field("tpl_c1", "var", type = "column", value = "AGE", help = "which", choices = c("AGE", "SEX"))
  more <- as.character(htmltools::tagAppendChild(x, shiny::div("a line of the card")))
  expect_match(more, "a line of the card", fixed = TRUE)
  expect_identical(f(), first)
  # (an id of one drawing only: nothing is kept)
  k <- length(.html_kept)
  arg_field("g12_card_x", "var", type = "column", choices = c("AGE", "SEX"))
  expect_identical(length(.html_kept), k)
})

test_that("a figure opened: its card goes to the page before the data step's program is run", {
  skip_on_cran()
  fc <- fc_study()
  log <- character()
  # (NULL: nothing runs)
  local_mocked_bindings(.report_data_glance_start = function(...) {
    log <<- c(log, "data")
    NULL
  })
  shiny::testServer(server_for(fc$study$meta$study_id), {
    session$setInputs(nav = "make", step = "data", fig_right = "result", target = fc$FOREST)
    later::run_now(0.1)
    session$flushReact()
    log <<- character()
    session$sendCustomMessage <- function(type, message) if (identical(type, "rp-report-ready")) log <<- c(log, "card")
    session$setInputs(target = fc$KM)
    later::run_now(0.1)
    session$flushReact()
    expect_identical(log, c("card", "data"))
  })
})
