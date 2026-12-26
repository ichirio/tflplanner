# An R process started beside the session has the session's libraries, also
# where the site's profile sets its own (.child_r_env())
skip_on_cran()

child_says <- function(code, env) {
  r <- processx::run(file.path(R.home("bin"), "Rscript"),
                     c("--no-init-file", "--no-environ", "-e", code), env = env)
  strsplit(trimws(r$stdout), "\r?\n")[[1L]]
}
# a site profile that sets a library of its own, as a company's may
site_profile <- function(env = parent.frame()) {
  d <- withr_tempdir(env)
  dir.create(file.path(d, "sitelib"))
  f <- file.path(d, "Rprofile.site")
  writeLines(c(sprintf("options(site.word = \"kept\")"),
               sprintf(".libPaths(\"%s\")", normalizePath(file.path(d, "sitelib"), "/"))), f)
  withr::local_envvar(R_PROFILE = f, .local_envir = env)
  f
}
libs_code <- "writeLines(normalizePath(.libPaths(), '/'))"

test_that("a site profile's own .libPaths() does not take the session's libraries away", {
  site_profile()
  here <- normalizePath(.libPaths(), "/")
  # (R_LIBS alone: the site's library in their place)
  alone <- child_says(libs_code, c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)))
  expect_false(identical(alone, here))
  expect_identical(child_says(libs_code, .child_r_env()), here)
  # what else the site's profile does still holds
  expect_identical(child_says("writeLines(getOption('site.word'))", .child_r_env()), "kept")
})

test_that("a process that one starts has them too, and one started as the session was", {
  f <- site_profile()
  here <- normalizePath(.libPaths(), "/")
  inner <- paste0("system2(file.path(R.home('bin'), 'Rscript'), c('--no-init-file', '--no-environ', '-e', ",
                  "shQuote(\"cat(normalizePath(.libPaths(), '/'), getOption('site.word'), sep = '\\n')\")))")
  expect_identical(child_says(inner, .child_r_env()), c(here, "kept"))
  # (the session itself started by the app: the site's own profile is kept)
  e <- .child_r_env()
  withr::local_envvar(as.list(e[-1L]))
  expect_identical(.child_r_env()[["TFLPLANNER_SITE_PROFILE"]], f)
  expect_identical(child_says("writeLines(getOption('site.word'))", .child_r_env()), "kept")
})

test_that("an official run where the site sets its own libraries: its ARDs are read, not made again", {
  local_home()
  site_profile()
  s <- suppressMessages(create_sample_study(run = FALSE))
  r <- suppressMessages(run_batch(s, "ard", only = "T-14-1-2"))
  expect_true(r$ok, info = paste(r$output, collapse = "\n"))
  s <- open_study(s$meta$study_id)
  root <- .ard_run_current(s, "T-14-1-2")
  expect_identical(attr(.run_packages(root), "libs"), normalizePath(.libPaths(), "/"))
  expect_true(.run_ard_same(s, "T-14-1-2", root))
})
