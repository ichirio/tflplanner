# The AI's check knows the names a data row's `then:` makes, so an analysis
# of such a variable is not "not a variable of the dataset"

test_that("the names a `then:` makes with mutate() are the variables an analysis may use", {
  expect_identical(.ai_then_names(" |> dplyr::mutate(tfl_status = factor(AVALC), n2 = 1)"),
                   c("tfl_status", "n2"))
  expect_identical(.ai_then_names("dplyr::transmute(x = AVAL * 2)"), "x")
  expect_identical(.ai_then_names(NULL), character())
  expect_identical(.ai_then_names("|> dplyr::filter(AVAL > 0)"), character())
  expect_identical(.ai_then_names("this is not R ("), character())
})

test_that("a study helper that makes variables is known by name, one that keeps the data's is not", {
  expect_identical(.ai_then_names('lab_grade_shift("high", param = "ALT", keep = TRUE)'), c("BTOXGR_GP", "ATOXGR_GP"))
  expect_identical(.ai_then_names('|> missing_level(SEX, "Missing")'), character())
})
