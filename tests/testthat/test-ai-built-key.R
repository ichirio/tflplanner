# The key of a kept build (ai/built.csv) counts the contents of every file a report is built from:
# the study's own ARD functions (programs/ard/functions) and the setup files too, so an RTF
# made before they changed is not "current".  Made-up files.

abk_study <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  withr::local_dir(d, .local_envir = env)
  dir.create("programs/ard/functions", recursive = TRUE)
  writeLines("ard_own <- function() 1", "programs/ard/functions/ard_own.R")
  writeLines("path_adam <- 'data/adam'", "programs/study_setup.R")
  writeLines("x <- 1", "programs/company_setup.R")
  writeLines("fig <- 1", "programs/tfl/fig_setup.R" |> (\(f) { dir.create(dirname(f), showWarnings = FALSE); f })())
  d
}
key <- function() .ai_built_key("T-1", .ai_built_common(list()))

test_that("a changed ARD function of the study makes the kept build old", {
  abk_study()
  k0 <- key()
  expect_identical(key(), k0)
  writeLines("ard_own <- function() 2", "programs/ard/functions/ard_own.R")
  expect_false(identical(key(), k0))
})

test_that("a changed setup file makes the kept build old", {
  abk_study()
  for (f in c("programs/study_setup.R", "programs/company_setup.R", "programs/tfl/fig_setup.R")) {
    k0 <- key()
    writeLines(c(readLines(f), "# changed"), f)
    expect_false(identical(key(), k0), info = f)
  }
})
