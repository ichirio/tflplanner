# The R a preview runs in, started ahead (R/preview_worker.R, #1203)

test_that("a script runs in the R started ahead, once, in its folder; the next one is started", {
  skip_on_cran()
  withr::local_options(tflplanner.warm_r = TRUE)
  on.exit(.pv_worker_stop(), add = TRUE)
  wd <- tempfile("pvw"); dir.create(wd)
  writeLines("x", file.path(wd, "marker.txt"))
  w <- .pv_worker_start(wd)
  expect_true(w$p$is_alive())
  f <- tempfile(fileext = ".R")
  writeLines(c("cat('dir has marker:', file.exists('marker.txt'), '\\n')",
               "cat('attached:', 'package:rtfreporter' %in% search(), '\\n')",
               "cat('loaded:', 'rtfreporter' %in% loadedNamespaces(), '\\n')"), f)
  r <- .run_rscript(NULL, wd, 60, file = f, warm = TRUE)
  expect_identical(r$status, 0L)
  expect_match(r$stdout, "dir has marker: TRUE", fixed = TRUE)
  # (loaded, not attached: the script attaches in its own order)
  expect_match(r$stdout, "attached: FALSE", fixed = TRUE)
  expect_false(w$p$is_alive())
  # the next one is there, a new process
  w2 <- .pv_workers$w
  expect_false(is.null(w2))
  expect_false(identical(w2$p$get_pid(), w$p$get_pid()))
})

test_that("an error is said as before; another folder runs as before", {
  skip_on_cran()
  withr::local_options(tflplanner.warm_r = TRUE)
  on.exit(.pv_worker_stop(), add = TRUE)
  wd <- tempfile("pvw"); dir.create(wd)
  .pv_worker_start(wd)
  f <- tempfile(fileext = ".R")
  writeLines("stop('boom here')", f)
  r <- .run_rscript(NULL, wd, 60, file = f, warm = TRUE)
  expect_false(identical(r$status, 0L))
  expect_identical(.first_error(r$stdout), "boom here")
  other <- tempfile("pvw"); dir.create(other)
  writeLines("cat(basename(getwd()))", f)
  r2 <- .run_rscript(NULL, other, 60, file = f, warm = TRUE)
  expect_identical(r2$status, 0L)
  expect_match(r2$stdout, basename(other), fixed = TRUE)
})

test_that("off: nothing is started", {
  withr::local_options(tflplanner.warm_r = FALSE)
  .pv_worker_stop()
  expect_null(.pv_worker_start(tempdir()))
  expect_null(.pv_workers$w)
})
