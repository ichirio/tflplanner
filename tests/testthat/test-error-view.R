# The common errors get a lead in the app's language; the message stays.

test_that("a common error gets a Japanese lead, the message kept after it", {
  ja <- function(x) tr(x, "ja")
  m <- "There is an ARD function ard_cv already."
  out <- .error_view(m, ja)
  expect_true(endsWith(out, m))
  expect_false(identical(out, m))
  expect_identical(out, paste0(ja("An ARD function of that name is already there"), "\uff1a", m))
  m2 <- "Report 'T-1' is already on the list."
  expect_true(endsWith(.error_view(m2, ja), m2))
})

test_that("an unknown error, and the English app, show the message alone", {
  ja <- function(x) tr(x, "ja")
  expect_identical(.error_view("something odd", ja), "something odd")
  m <- "Study 'S1' is already registered."
  expect_identical(.error_view(m, identity), m)
  expect_identical(.error_view(m, function(x) tr(x, "en")), m)
})

test_that("every lead has its Japanese", {
  ja <- function(x) tr(x, "ja")
  leads <- vapply(.error_leads, `[[`, "", 2L)
  expect_true(all(vapply(leads, function(l) !identical(ja(l), l), TRUE)))
})

test_that("an error notification has its text and a copy button", {
  ja <- function(x) tr(x, "ja")
  m <- "Study 'S1' is already registered.\nSecond line"
  h <- as.character(.error_note_ui(m, ja))
  expect_match(h, "tp-error-text", fixed = TRUE)
  expect_match(h, "Study 'S1' is already registered.", fixed = TRUE)
  expect_match(h, "tp-copy-error", fixed = TRUE)
  expect_match(h, ja("Copy the message"), fixed = TRUE)
  expect_match(h, paste0('data-copied="', ja("Copied"), '"'), fixed = TRUE)
  expect_false(identical(ja("Copied"), "Copied"))
  expect_match(.error_note_js, "tp-copy-error", fixed = TRUE)
})

test_that("tflspec's no-`ard` error is said whole in Japanese, the ids kept (tflspec#1037)", {
  ja <- function(x) tr(x, "ja")
  e <- tryCatch(tflspec:::.no_report_ard_stop("T-1", c("FIT", "COX")), error = function(e) e)
  skip_if(!inherits(e, "tflspec_no_report_ard"), "tflspec before #1037")
  m <- conditionMessage(e)
  tp <- .error_templates[grepl("no object named `ard`", .error_templates, fixed = TRUE)]
  expect_length(tp, 1L)
  # (the template is tflspec's message, word for word)
  expect_identical(sprintf(tp, "T-1", "FIT, COX"), m)
  out <- .error_view(m, ja)
  expect_identical(out, sprintf(ja(tp), "T-1", "FIT, COX"))
  expect_false(identical(ja(tp), tp))
  expect_match(out, "`ard <- bind_rows(ard_1, ard_2) |> tidy_ard_column_order()`", fixed = TRUE)
  expect_identical(.error_view(m, identity), m)
})

test_that("an error is shown without the functions that said it (#1390)", {
  ja <- function(x) tr(x, "ja")
  expect_identical(.error_view("tfl_x(): something odd", ja), "something odd")
  expect_identical(.error_view("tflspec::tfl_x(): .plan_y2(): f(): odd", identity), "odd")
  # (a function in the sentence stays)
  expect_identical(.error_view("use plan_cells(): it has them", identity), "use plan_cells(): it has them")
  # a message known by its words is known behind a function too
  m <- "Study 'S1' is already registered."
  expect_identical(.error_view(paste("open_it():", m), ja), .error_view(m, ja))
  # a template's rule: its own words
  e <- structure(class = c("tflspec_template_refused", "simpleError", "error", "condition"),
                 list(message = "tfl_resolve_output(): tflspec_v1/t_x: compare needs ref_group.", call = NULL,
                      template = "tflspec_v1/t_x", args = "compare", text = "compare needs ref_group."))
  expect_identical(.error_text(e, identity), "compare needs ref_group.")
})
