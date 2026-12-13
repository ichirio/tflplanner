# Adding templates to a series from another series (spec 4-4-9, PS-14;
# canon 12-04): only what the series has not is added (templates, the
# !series values and R functions they need), nothing it has is changed;
# the added files are recorded and their sources' changes shown, not
# copied.  A package-form series (tflspec::tfl_series_base()) copied into
# a study keeps its R/.  Fictional series only.

# a home of its own, the series option put back when the test ends
add_home <- function(env = parent.frame()) {
  was <- list(dir = getOption("tflspec.series_dir"), set = .series_opt$set)
  withr::defer({
    options(tflspec.series_dir = was$dir)
    .series_opt$set <- was$set
  }, envir = env)
  home <- withr::local_tempdir(.local_envir = env)
  withr::local_options(tflplanner.home = home, .local_envir = env)
  home
}

# a company series acme_v1 from the series base, without km_1,
# its parents standard_letter and standard_figure_style, its value conf_level and the function sample_km_plot
add_base <- function(env = parent.frame()) {
  skip_if_not(exists("tfl_series_base", asNamespace("tflspec")), "tflspec without tfl_series_base()")
  root <- withr::local_tempdir(.local_envir = env)
  d <- file.path(root, "acme_v1")
  tflspec::tfl_series_base(d, "acme_v1")
  unlink(file.path(d, "inst", "templates", c("km_1.yml", "standard_letter.yml", "standard_figure_style.yml")))
  unlink(file.path(d, "R", "sample_km_plot.R"))
  y <- file.path(d, "inst", "series.yml")
  writeLines(grep("^  conf_level:", readLines(y), value = TRUE, invert = TRUE), y)
  ns <- file.path(d, "NAMESPACE")
  writeLines(setdiff(readLines(ns), "export(sample_km_plot)"), ns)
  d
}

test_that("only the missing are added: templates, their parents, values and functions", {
  add_home()
  d <- add_base()
  r <- tfl_series_add_templates(d, "tflspec_v1", templates = c("sample_km_fn", "km_1"))
  st <- function(kind, name) r$status[r$kind == kind & r$name == name]
  expect_identical(st("template", "sample_km_fn"), "same")
  expect_identical(st("template", "km_1"), "added")
  # (both parents of the list come, each once, named for the first template that extends them)
  expect_identical(st("template", "standard_letter"), "added")
  expect_identical(st("template", "standard_figure_style"), "added")
  expect_identical(r$why[r$name == "standard_letter"], "extended by sample_km_fn")
  expect_identical(r$why[r$name == "standard_figure_style"], "extended by sample_km_fn")
  expect_identical(sum(r$kind == "template"), 4L)
  expect_true(all(file.exists(file.path(d, "inst", "templates",
                                        c("km_1.yml", "standard_letter.yml", "standard_figure_style.yml")))))
  expect_identical(st("value", "conf_level"), "added")
  expect_match(r$why[r$name == "conf_level"], "km_1")
  expect_identical(st("function", "sample_km_plot"), character())  # (km_1 does not call it)
  s <- tflspec::tfl_series_read("acme_v1", dir = dirname(d))
  expect_identical(s$values$conf_level, 0.95)
  expect_identical(s$name, "acme_v1")
  rec <- yaml::read_yaml(file.path(d, "inst", "copied.yml"))
  expect_setequal(names(rec), c("templates/km_1.yml", "templates/standard_letter.yml",
                         "templates/standard_figure_style.yml"))
  expect_identical(rec[["templates/km_1.yml"]]$md5, unname(as.character(tools::md5sum(
    file.path(d, "inst", "templates", "km_1.yml")))))

  # a function a template calls comes with it, and its export()
  unlink(file.path(d, "inst", "templates", "sample_km_fn.yml"))
  r <- tfl_series_add_templates(d, "tflspec_v1", templates = "sample_km_fn")
  expect_identical(r$status[r$kind == "function" & r$name == "sample_km_plot"], "added")
  expect_true(file.exists(file.path(d, "R", "sample_km_plot.R")))
  expect_true("export(sample_km_plot)" %in% readLines(file.path(d, "NAMESPACE")))
  expect_true("tflspec.ext.acme.v1::sample_km_plot" %in%
                names(tflspec::tfl_series_read("acme_v1", dir = dirname(d))$functions))
})

test_that("a template with several parents copies each, and their parents in turn, once", {
  add_home()
  d <- add_base()
  # demog_baseline extends tflspec_summary, which extends [standard_letter, standard_table_style]
  unlink(file.path(d, "inst", "templates",
                   c("tflspec_summary.yml", "standard_letter.yml", "standard_table_style.yml")))
  r <- tfl_series_add_templates(d, "tflspec_v1", templates = c("km_1", "demog_baseline"))
  tp <- r[r$kind == "template", ]
  expect_setequal(tp$name, c("km_1", "demog_baseline", "standard_letter", "standard_figure_style",
                             "tflspec_summary", "standard_table_style"))
  expect_false(anyDuplicated(tp$name) > 0L)
  expect_true(all(tp$status == "added" | tp$name == "demog_baseline"))
  expect_identical(tp$why[tp$name == "standard_table_style"], "extended by tflspec_summary")
  expect_true(all(file.exists(file.path(d, "inst", "templates",
                                        paste0(tp$name[tp$status == "added"], ".yml")))))
})

test_that("what the series has is never changed: the same, or kept with a warning", {
  add_home()
  d <- add_base()
  tfl_series_add_templates(d, "tflspec_v1", templates = "km_1")
  rec <- readLines(file.path(d, "inst", "copied.yml"))
  yml <- readLines(file.path(d, "inst", "series.yml"))
  expect_silent(r <- tfl_series_add_templates(d, "tflspec_v1", templates = "km_1"))
  expect_true(all(r$status[r$kind == "template"] == "same"))
  expect_false("value" %in% r$kind)
  expect_identical(readLines(file.path(d, "inst", "copied.yml")), rec)
  expect_identical(readLines(file.path(d, "inst", "series.yml")), yml)

  f <- file.path(d, "inst", "templates", "km_1.yml")
  cat("# ours\n", file = f, append = TRUE)
  mine <- readLines(f)
  expect_warning(r <- tfl_series_add_templates(d, "tflspec_v1", templates = "km_1"),
                 "not overwritten.*km_1")
  expect_identical(r$status[r$name == "km_1"], "kept_differs")
  expect_identical(readLines(f), mine)
})

test_that("a source changed later is listed and shown, not copied", {
  add_home()
  d <- add_base()
  src <- withr::local_tempdir()
  file.copy(system.file("series", "tflspec_v1", package = "tflspec"), src, recursive = TRUE)
  tfl_series_add_templates(d, "tflspec_v1", templates = "km_1", dir = src)
  s <- tfl_series_template_status(d, dir = src)
  expect_setequal(s$name, c("km_1", "standard_letter", "standard_figure_style"))
  expect_true(all(s$status == "same"))

  sf <- file.path(src, "tflspec_v1", "templates", "km_1.yml")
  cat("# a new line of the source\n", file = sf, append = TRUE)
  s <- tfl_series_template_status(d, dir = src)
  expect_identical(s$status[s$name == "km_1"], "source_changed")
  diff <- tfl_series_template_diff(d, "km_1", dir = src)
  expect_true("+# a new line of the source" %in% diff)
  expect_false(any(grepl("a new line", readLines(file.path(d, "inst", "templates", "km_1.yml")))))

  cat("# ours\n", file = file.path(d, "inst", "templates", "standard_figure_style.yml"), append = TRUE)
  s <- tfl_series_template_status(d, dir = src)
  expect_identical(s$status[s$name == "standard_figure_style"], "edited")
  expect_error(tfl_series_template_diff(d, "standard_table"), "was not added")
})

test_that("tfl_series_add_templates() stops on a bad series, folder or template", {
  add_home()
  d <- add_base()
  expect_error(tfl_series_add_templates(tempfile(), "tflspec_v1"), "folder of a series")
  e <- withr::local_tempdir()
  expect_error(tfl_series_add_templates(e, "tflspec_v1"), "no series.yml")
  expect_error(tfl_series_add_templates(d, "tflspec_v1", templates = "no_such"), "no template no_such")
  expect_error(tfl_series_add_templates(d, "no_series_v9"), "no series \"no_series_v9\"")
})

test_that("a package-form series: its R/ and where it is found, as a flat one's", {
  add_home()
  d <- add_base()
  p <- normalizePath(file.path(d, "inst"), winslash = "/")
  expect_identical(.copy_series_folder(p), list(name = "acme_v1", parent = dirname(d)))
  expect_identical(normalizePath(.copy_r_dir(p), winslash = "/"),
                   normalizePath(file.path(d, "R"), winslash = "/"))
  f <- .copy_find("acme_v1", dir = dirname(d))
  expect_identical(f$source, "dir")
  expect_identical(f$path, p)
})
