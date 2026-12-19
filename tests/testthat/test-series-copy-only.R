# A study whose copy of a series is gone stops: the series of the home, or of
# the option tflspec.series_dir, is not used instead (1-2-10).  Fictional data.

co_study <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  file.copy(system.file("sample", "SAMPLE-01", package = "tflplanner"), root, recursive = TRUE)
  d <- normalizePath(file.path(root, "SAMPLE-01"), "/")
  home <- file.path(root, "home")
  to <- file.path(home, "standards", "series")
  dir.create(to, recursive = TRUE)
  from <- file.path(d, "spec", "series")
  file.copy(list.files(from, full.names = TRUE), to, recursive = TRUE)
  unlink(from, recursive = TRUE)
  list(dir = d, home = home, series = normalizePath(to, "/"))
}
co_stop <- "is not copied into the study|copies no series|has no copy of a series"

test_that("a study without its copy stops, with the home's series there: by its path and as read", {
  s <- co_study()
  withr::local_options(tflspec.series_dir = s$series, tflplanner.home = s$home)
  expect_true(getOption("tflspec.series_copy_only"))
  st <- tflspec::tfl_read_study_spec(s$dir)
  o <- tflspec::tfl_read_outputs(s$dir)[["T-14-1-2"]]
  expect_error(tflspec::tfl_resolve_output(o, st), co_stop)
  expect_error(tflspec::tfl_template_resolve(o, study = s$dir), co_stop)
  expect_error(tflspec::tfl_report_code(o, study = st), co_stop)
  r <- suppressWarnings(tflspec::tfl_check_spec(s$dir, output_id = "T-14-1-2", adam = FALSE))
  expect_true(any(r$level == "error" & grepl(co_stop, r$message)))
})

test_that("a child R process that uses tflplanner stops too, and one that has tflspec alone does not", {
  skip_on_cran()
  s <- co_study()
  run <- function(first) {
    .run_rscript(c(first,
      sprintf("options(tflspec.series_dir = %s, tflplanner.home = %s)", deparse(s$series), deparse(s$home)),
      sprintf("st <- tflspec::tfl_read_study_spec(%s)", deparse(s$dir)),
      sprintf("o <- tflspec::tfl_read_outputs(%s)[[\"T-14-1-2\"]]", deparse(s$dir)),
      "cat(class(tflspec::tfl_resolve_output(o, st)))"), s$dir, 120)
  }
  px <- run("loadNamespace(\"tflplanner\")")
  expect_false(identical(px$status, 0L))
  expect_match(px$stdout, co_stop)
  px <- run("")
  expect_identical(px$status, 0L)
  expect_match(px$stdout, "tfl_output")
})
