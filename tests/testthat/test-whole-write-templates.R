# A write of the spec from the stored state (write_spec(), "keep the app's
# version" of a conflict) keeps each template report as its file has it: its
# template, its arguments, its own cards -- not the items the sheets hold of it

skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

# a study with one report of every template the series has (full arguments,
# a label of the report's own), saved
whole_study <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  p <- s$planner
  tdir <- file.path(s$path, "spec", "series", "tflspec_v1", "templates")
  tn <- sub("[.]yml$", "", list.files(tdir))
  tn <- setdiff(tn, c("page_small", "page_standard", "style_figure", "style_table", "compact"))
  kind_of <- function(t) if (grepl("^(f_|sample_km)", t)) "figure" else
    if (grepl("^(l_|sample_dm_rows)", t)) "listing" else "table"
  for (i in seq_along(tn)) {
    o <- .new_template_output(sprintf("Z-%02d", i), kind_of(tn[i]),
                              list(name = paste0("tflspec_v1/", tn[i])), p$spec$study,
                              label = paste("Own label of", tn[i]), params = "full")
    p <- .spec_add_template(p, o)
  }
  s$planner <- p
  s <- suppressMessages(save_study(s, home = home))
  list(s = s, home = home, templates = tn)
}

spec_text_md5 <- function(root) {
  f <- .spec_files_yaml(root)
  stats::setNames(unname(tools::md5sum(file.path(root, f))), f)
}

test_that("write_spec() puts back every template report of the study as its file had it", {
  skip_on_cran()
  w <- whole_study()
  root <- w$s$path
  before <- spec_text_md5(root)
  expect_gte(sum(grepl("/Z-", names(before))), length(w$templates))
  # the files changed outside: a template report's and a report written as items
  out <- c(file.path(root, "spec", "outputs", "Z-01.yml"), file.path(root, "spec", "outputs", "T-14-1-1.yml"))
  for (f in out) writeLines(c(readLines(f, encoding = "UTF-8"), "# changed outside"), f)
  suppressMessages(write_spec(w$s, home = w$home))
  after <- spec_text_md5(root)
  # every file is what it was: the template, its arguments, the report's own label
  expect_identical(after, before)
  z <- readLines(file.path(root, "spec", "outputs", "Z-01.yml"), encoding = "UTF-8")
  expect_true(any(grepl(paste0("tflspec_v1/", w$templates[1L]), z, fixed = TRUE)))
  expect_false(any(grepl("changed outside", z, fixed = TRUE)))
  # what was written over is kept
  expect_true(file.exists(file.path(root, "spec", ".rejected")) ||
                length(list.files(root, "Z-01.yml", recursive = TRUE, all.files = TRUE)) > 1L)
})

test_that("a template report the view changed is written from the view; the others as they were", {
  skip_on_cran()
  w <- whole_study()
  root <- w$s$path
  before <- spec_text_md5(root)
  st <- .read_state(w$s$meta$study_id, w$home)
  expect_true(all(sprintf("Z-%02d", seq_along(w$templates)) %in% names(st$spec_text)))
  # the study as the state has it, one report's rows changed in the view
  s <- .study_from_state(st)
  s$planner$outputs$description[s$planner$outputs$output_id == "Z-02"] <- "Changed in the app"
  s <- suppressMessages(save_study(s, home = w$home, spec = "overwrite"))
  after <- spec_text_md5(root)
  changed <- names(after)[after != before[names(after)]]
  expect_true(all(grepl("Z-02|toc[.]yml", changed)))
  expect_true(any(grepl("Z-02", changed)))
})
