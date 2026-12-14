# The spec-v3 review of 2026-12-06 (dev-rep docs/review/
# spec-v3-review-2026-12-06-tflplanner.md): findings 3-6.  Finding 1 is in
# test-program-hashes.R.  Fictional data only (the sample study).

rv_rel <- function(style = "standard_table_style") {
  file.path("spec", "series", "tflspec_v1", "templates", paste0(style, ".yml"))
}

test_that("a save drops the planner's texts of the series copy: a later change of the file stays (3)", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  skip_if(is.null(s$planner$spec), "the sample study has no spec")
  rel <- rv_rel()
  f <- file.path(s$path, rel)
  was <- readLines(f, encoding = "UTF-8", warn = FALSE)
  st <- s
  st$planner$spec$text[[rel]] <- c(was, "# the study's edit")
  out <- suppressMessages(save_study(st))
  expect_true("# the study's edit" %in% readLines(f, encoding = "UTF-8", warn = FALSE))
  expect_null(out$planner$spec$text[[rel]])
  # the file changed by another path (a copy again from the source), then a
  # save of another edit: the file is not put back
  writeLines(was, f, useBytes = TRUE)
  st <- out
  st$meta$short_title <- paste0(out$meta$short_title %||% "", "X")
  suppressMessages(save_study(st))
  expect_identical(readLines(f, encoding = "UTF-8", warn = FALSE), was)
  # and the helper drops one file only when asked
  p <- list(spec = list(text = list(a = "x", "spec/series/s/templates/a.yml" = "y",
                                    "spec/series/s/templates/b.yml" = "z")))
  expect_named(.spec_drop_series_text(p, "spec/series/s/templates/a.yml")$spec$text,
               c("a", "spec/series/s/templates/b.yml"))
  expect_named(.spec_drop_series_text(p)$spec$text, "a")
})

test_that("a draft keeps the Page tab's style edits and the series copy's texts (4)", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  skip_if(is.null(s$planner$spec), "the sample study has no spec")
  rel <- rv_rel()
  edited <- c(readLines(file.path(s$path, rel), encoding = "UTF-8", warn = FALSE), "# the study's edit")
  st <- s
  st$planner$spec$text[[rel]] <- edited
  edits <- list(`tflspec_v1/small_letter` = list(settings = list(font_size = 8L),
                                                header = list(first = list(`1` = list(left = "X")))))
  st$planner$style_edits <- edits
  .write_draft(st)
  d <- .read_draft(s$meta$study_id)
  expect_identical(d$planner$style_edits, edits)
  expect_identical(d$planner$spec$text[[rel]], edited)
  # none: none comes back
  st$planner$style_edits <- NULL
  .write_draft(st)
  expect_null(.read_draft(s$meta$study_id)$planner$style_edits)
  expect_null(.draft_style_edits_back("not base64 of an R object"))
})

test_that("the template list reads each template of the study's copy as the study's (5)", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  # (compact: a style of the sample's copy only, no template)
  skip_if_not(file.exists(file.path(s$path, rv_rel("compact"))), "the sample has no compact style")
  all <- .tpl_list(c("table", "listing", "figure"), dir = s$path)
  expect_false("tflspec_v1/compact" %in% all$name)
  # a copy of a figure template under another name is a figure
  suppressWarnings(tfl_copy_templates(s$path, "tflspec_v1/km_1", as = "km_wide"))
  figs <- .tpl_list("figure", dir = s$path)
  expect_true("tflspec_v1/km_wide" %in% figs$name)
  expect_false("tflspec_v1/km_wide" %in% .tpl_list("table", dir = s$path)$name)
})

test_that("step 4 page of a registry template's report reads the style tflspec folds it on (6)", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  sp <- s$planner$spec
  skip_if(is.null(sp), "the sample study has no spec")
  o <- tflspec::tfl_output("T-REG", "table", label = "demog",
                           template = list(name = "demog", args = list(population = "SAF")))
  sp$outputs[["T-REG"]] <- o
  id <- .pgs_def_id(sp, "T-REG")
  expect_false(identical(id, "tflspec_v1/demog"))
  expect_true(startsWith(id, "tflspec_v1/"))
  expect_false(is.null(.pgs_chain(sp$study, id)))
  # the report is one the style's page reaches
  expect_true("T-REG" %in% .pgs_def_reports(sp, id))
})

test_that("a registry template whose own style set is its look has no series style under it (review of #980, M2)", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  sp <- s$planner$spec
  skip_if(is.null(sp), "the sample study has no spec")
  # (stf_t02_demog's style is fixed to its own set stf_t02: tflspec takes
  # the page from that set only)
  o <- tflspec::tfl_output("T-STF", "table", label = "stf",
                           template = list(name = "stf_t02_demog", args = list(population = "SAF")))
  sp$outputs[["T-STF"]] <- o
  expect_true(is.na(.pgs_registry_style(o, "stf_t02_demog")))
  expect_true(is.na(.pgs_def_id(sp, "T-STF")))
  expect_null(.pgs_chain(sp$study, .pgs_def_id(sp, "T-STF")))
  # standard_letter's page does not reach it
  std <- paste0(.pgs_study_series(sp$study), "/standard_letter")
  expect_false("T-STF" %in% .pgs_def_reports(sp, std))
})
