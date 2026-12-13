test_that("the program states share their texts; each screen words the rest", {
  own <- list(missing = "No file yet. Saving writes it.", generated = "Changed.")
  say <- function(st) do.call(.program_state_text, c(list(st), own))
  expect_identical(say("current"), "The saved program is the one below.")
  expect_match(say("edited"), "kept in programs/.edited/", fixed = TRUE)
  expect_identical(say("missing"), own$missing)
  expect_identical(say("generated"), own$generated)
  expect_error(say("todo"), "No text for the program state todo")
})
