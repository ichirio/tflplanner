# A figure template in a study: the study made from XPT data, the report
# written as a template SPEC and read back, its three uses checked against
# each other (the template SPEC's design run, A: the program with the
# template's call, B: the written-out report read back), and the program
# of the design (no call) checked for tflspec functions.

tplfig_png <- function(p) {
  f <- tempfile(fileext = ".png")
  on.exit(unlink(f))
  ggplot2::ggsave(f, p, width = 9, height = 5, dpi = 72)
  unname(tools::md5sum(f))
}

# a study of the package's datasets as XPT files (tfl_ai_study_init()); the
# datasets as the study reads them.  `series`: the series it copies (NULL:
# none yet, the caller copies the one it names)
tplfig_study <- function(d, datasets, id = "FIG-1", series = "tflspec_v1") {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in datasets) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  tfl_ai_study_init(d, adam = "adam", study_id = id)
  if (length(series)) copy_series_templates(d, series = series)
  lapply(stats::setNames(nm = datasets), function(x)
    as.data.frame(haven::read_xpt(file.path(d, "adam", paste0(x, ".xpt")))))
}

# The report `o` (a template SPEC) in the study `d`: the figure of each use,
# expected the same; returns the A program, the resolved report and the PNG.
# (A report with an analysis set: each use makes its subjects from the
# study, as its program does -- canon 11-15)
tplfig_check <- function(o, d, data) {
  f <- file.path(d, "spec", "outputs", paste0(o$id, ".yml"))
  tflspec::tfl_write_output(o, f)
  st <- tflspec::tfl_read_study_spec(d)
  ro <- tflspec::tfl_resolve_output(tflspec::tfl_read_output(f), st)
  png_t <- tplfig_png(suppressMessages(tflspec::tfl_content_run(ro, data, study = st)))
  # A: the data steps written out, the call, the report's own items (the
  # subjects part first, its reads of the study's files: run in the study)
  a <- tflspec::tfl_content_code(ro, study = st)
  call <- a[grepl("<- tflspec::tfl_tpl(", a, fixed = TRUE)]
  testthat::expect_true(any(grepl(sprintf(", \"%s\"", o$template$name), call, fixed = TRUE)))
  env <- new.env(parent = tflspec::.fig_pkg_env(c(attr(a, "libs"), "tflspec")))
  for (n in names(data)) assign(n, data[[n]], envir = env)
  eval(parse(text = tflspec::tfl_fig_setup_code()), env)
  eval(parse(text = tflspec::tfl_helpers_code()), env)
  wd <- setwd(d)
  on.exit(setwd(wd), add = TRUE)
  eval(parse(text = a), env)
  setwd(wd)
  testthat::expect_identical(tplfig_png(env$content), png_t)
  # B: the written-out report, read back
  b <- tflspec::tfl_template_to_spec(tflspec::tfl_read_output(f), st)
  b$id <- paste0(o$id, "-B")
  fb <- file.path(d, "spec", "outputs", paste0(b$id, ".yml"))
  tflspec::tfl_write_output(b, fb)
  rb <- tflspec::tfl_resolve_output(tflspec::tfl_read_output(fb), st)
  testthat::expect_null(attr(rb, "template"))
  testthat::expect_identical(tplfig_png(suppressMessages(tflspec::tfl_content_run(rb, data, study = st))), png_t)
  # the program of the design (no call): no tflspec function in it
  code <- tflspec::tfl_content_code(ro, template = "items")
  testthat::expect_false(any(grepl("tpl_", code, fixed = TRUE)))
  calls <- unique(all.names(parse(text = code), functions = TRUE))
  testthat::expect_length(intersect(calls, getNamespaceExports("tflspec")), 0L)
  list(a = a, ro = ro, png = png_t, b_file = fb)
}
