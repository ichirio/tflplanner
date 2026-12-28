# A company's series in the home's series folder (standards/series): a copy of tflspec_v1 with a name, label and package of its own and
# one template added, t_acme_dm -- as a person makes one.  `look`: another font,
# size and header line too
acme_series <- function(home, name = "acme_v1", look = FALSE) {
  to <- file.path(.home_series_dir(home), name)
  dir.create(to, recursive = TRUE)
  stopifnot(all(file.copy(list.files(tflspec::tfl_series_dir("tflspec_v1"), full.names = TRUE), to, recursive = TRUE)))
  put <- function(f, from, by, ...) {
    y <- readLines(f, encoding = "UTF-8", warn = FALSE)
    stopifnot(any(grepl(from, y, ...)))
    writeLines(sub(from, by, y, ...), f, useBytes = TRUE)
  }
  f <- file.path(to, "series.yml")
  put(f, "^name: .*$", paste0("name: ", name))
  put(f, "^label: .*$", "label: Acme templates")
  put(f, "^package: .*$", "package: acmev1")
  g <- file.path(to, "templates", "t_acme_dm.yml")
  file.copy(file.path(to, "templates", "t_dm_baseline.yml"), g)
  put(g, "^name: .*$", "name: t_acme_dm")
  if (look) {
    p <- file.path(to, "templates", "page_standard.yml")
    put(p, "font: Courier New, font_size_half_points: 18", "font: Arial, font_size_half_points: 16", fixed = TRUE)
    put(p, "left: \"{COMPANY}\"", "left: \"ACME {COMPANY}\"", fixed = TRUE)
  }
  to
}

# A saved study with both series and a report of tflspec_v1, T-1
two_series_study <- function(look = FALSE, env = parent.frame()) {
  acme_series(local_home(env), look = look)
  s <- new_study("TWO")
  suppressMessages(tfl_copy_templates(s$path, series = "acme_v1"))
  s <- open_study("TWO")
  s$planner <- add_output(s$planner, "T-1", "Demographics", template = list(name = "tflspec_v1/t_dm_baseline", continuous = "AGE"))
  suppressMessages(save_study(s))
  open_study("TWO")
}
