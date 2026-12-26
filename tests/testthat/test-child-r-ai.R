# The AI's own processes (the check's R, the sending job) have the session's
# libraries too, where the site's profile sets its own; and no key gets into
# their environment through it
skip_on_cran()

child_libs <- function(env) {
  r <- processx::run(file.path(R.home("bin"), "Rscript"),
                     c("--no-init-file", "--no-environ", "-e", "writeLines(normalizePath(.libPaths(), '/'))"), env = env)
  strsplit(trimws(r$stdout), "\r?\n")[[1L]]
}
site_profile_here <- function(env = parent.frame()) {
  d <- withr_tempdir(env)
  dir.create(file.path(d, "sitelib"))
  f <- file.path(d, "Rprofile.site")
  writeLines(sprintf(".libPaths(\"%s\")", normalizePath(file.path(d, "sitelib"), "/")), f)
  withr::local_envvar(R_PROFILE = f, .local_envir = env)
  f
}

test_that("the check's R has the session's libraries under a site profile, and no secret from it", {
  site_profile_here()
  withr::local_envvar(ANTHROPIC_API_KEY = "sk-made-up-0000", AWS_SECRET_ACCESS_KEY = "made-up", TFLPLANNER_KEYRING = "read")
  here <- normalizePath(unique(c(.ai_api_own_lib(), .libPaths())), "/")
  e <- .ai_api_child_env()
  expect_identical(child_libs(e), here)
  # (nothing secret in it; the three variables the site profile needs hold paths only)
  expect_false(any(grepl("^(ANTHROPIC_|AWS_)|KEYRING", names(e))))
  expect_false(any(grepl("made-up", e)))
  expect_true(all(c("R_PROFILE", "TFLPLANNER_SITE_PROFILE", "TFLPLANNER_LIBS") %in% names(e)))
  # (exactly the session's libraries: the site's other ones are not kept behind them)
  expect_identical(unname(e[["TFLPLANNER_SITE_LIBS"]]), "false")
})

test_that("the sending job's process is started with the same variables", {
  src <- test_path("..", "..", "R", "ai_api_job.R")
  skip_if_not(file.exists(src), "source not available (installed package)")
  code <- paste(readLines(src, encoding = "UTF-8"), collapse = "\n")
  expect_match(code, "env = .child_r_env(unique(c(.ai_api_own_lib(), .libPaths())))", fixed = TRUE)
  # (its variables: the libraries it would have been given, and the profile)
  site_profile_here()
  v <- .child_r_env(unique(c(.ai_api_own_lib(), .libPaths())))
  expect_identical(child_libs(v), normalizePath(unique(c(.ai_api_own_lib(), .libPaths())), "/"))
})
