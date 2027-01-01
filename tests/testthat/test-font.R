# The reports' font and size: the page of the study's copy of its series'
# page_standard, set once (the study tab; the sheets hold reports only,
# tflspec#1078), written once in study_setup.R's page section

# (slow: its tests write study folders or start the app -- run on CI
# and locally with NOT_CRAN=true, not in CRAN's check)
skip_on_cran()

test_that("the study's font and size are its series' standard page, no page sheet row", {
  # (the sheets hold reports only, tflspec#1078: the Page tab's study edit)
  # (the series' page_standard writes its font)
  p <- new_planner()
  expect_identical(study_page_value(p, "font"), "Courier New")
  p <- set_study_page_value(p, "font", "Courier New")
  p <- set_study_page_value(p, "font_size_half_points", "20")
  expect_identical(nrow(p$sheets$page), 0L)
  expect_identical(study_page_value(p, "font"), "Courier New")
  expect_identical(study_page_value(p, "font_size_half_points"), "20")
  # blank: none
  p <- set_study_page_value(p, "font", "")
  p <- set_study_page_value(p, "font_size_half_points", NA)
  expect_true(is.na(study_page_value(p, "font")))
  expect_true(is.na(study_page_value(p, "font_size_half_points")))
  expect_identical(set_study_page_value(new_planner(), "font", NA)$sheets$page,
                   new_planner()$sheets$page)
})

test_that("a size is said in points and kept in half-points", {
  expect_identical(.half_points("9"), "18")
  expect_identical(.half_points(" 10.5 "), "21")
  expect_true(is.na(.half_points("nine")))
  expect_true(is.na(.half_points("0")))
  expect_true(is.na(.half_points(NA)))
  expect_identical(.points("18"), "9")
  expect_identical(.points("21"), "10.5")
  expect_identical(.points(NA), "")
})

test_that("a new study's font is its series' page style's: Courier New, written once", {
  local_home()
  p <- new_study("NEW-0")$planner
  expect_identical(study_page_value(p, "font"), "Courier New")
  expect_identical(sum(grepl("rtfreporter.font = \"Courier New\"", setup_code_of(p), fixed = TRUE)), 1L)
})

test_that("the study tab sets the font and size, the size in points", {
  local_home()
  new_study("S-F")
  suppressWarnings(shiny::testServer(server_for("S-F"), {
    rv <- session$userData$rv
    # the fields as drawn (blank), then typed in
    session$setInputs(pg_font = "", pg_font_size = "")
    session$setInputs(pg_font = "Courier New", pg_font_size = "10")
    expect_identical(study_page_value(rv$p, "font"), "Courier New")
    expect_identical(study_page_value(rv$p, "font_size_half_points"), "20")
    # not a size: said, nothing changed
    session$setInputs(pg_font_size = "big")
    expect_identical(study_page_value(rv$p, "font_size_half_points"), "20")
    session$setInputs(pg_font = "", pg_font_size = "")
    expect_true(is.na(study_page_value(rv$p, "font")))
    expect_true(is.na(study_page_value(rv$p, "font_size_half_points")))
  }))
})
