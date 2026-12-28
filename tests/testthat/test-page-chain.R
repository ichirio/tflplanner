# The Page tab's layers with no study page layer (PR-3b): a report's page is
# its own over each definition of its template's chain, the study's copy of
# the series (R/page_spec.R .pgs_chain(), .pgs_layers()); a study-wide edit
# goes to the definition its value comes from, the page style for a key none
# sets
# (decision 12-03, .pgs_def_target()).  On a study made here, read with
# tflspec, not through the sheets.  Fictional names only.

pc_study <- function(root) {
  st <- file.path(root, "STUDY-PC")
  dir.create(st)
  writeLines(c("spec_version: 3", "study_id: STUDY-PC"), file.path(st, "study.yml"))
  invisible(tfl_copy_templates(st, series = "tflspec_v1"))
  st
}
pc_spec <- function(st) {
  study <- tflspec::tfl_read_study_spec(st)
  outputs <- list(
    `T-1` = list(id = "T-1", kind = "table", template = list(name = c("tflspec_v1/page_small", "tflspec_v1/style_table")),
                 page = list(footer = list(list(left = "Own note")))),
    `T-2` = list(id = "T-2", kind = "table",
                 template = list(name = c("tflspec_v1/page_standard", "tflspec_v1/style_table"))),
    `L-1` = list(id = "L-1", kind = "listing", template = list(name = "tflspec_v1/page_standard")))
  list(study = study, outputs = outputs)
}
pc_skip <- function() {
  testthat::skip_if(!is.function(.pgs_tflspec_fn(".tpl_def")) ||
                      !file.exists(system.file("series", "tflspec_v1", "templates", "page_small.yml",
                                               package = "tflspec")),
                    "this tflspec has no definition chain or no page_small style")
}

test_that("a report's layers: its own, then its page style (the first of its templates)", {
  skip_on_cran()
  pc_skip()
  root <- tempfile("pgc")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  sp <- pc_spec(pc_study(root))
  expect_identical(.pgs_def_id(sp, "T-1"), "tflspec_v1/page_small")
  expect_identical(names(.pgs_layers(sp, "T-1")), c("own", "def:page_small"))
  a <- .pgs_arg(sp, "T-1", "rtf_page", "margin_left_in")
  expect_identical(a$from, "def:page_small")
  expect_identical(a$value, 0.5)
  # (every page style writes every value: page_standard's own)
  a <- .pgs_arg(sp, "T-2", "rtf_page", "margin_left_in")
  expect_identical(list(a$from, a$value), list("def:page_standard", 0.75))
  # (the report's body line, then page_small's last block)
  d <- .pgs_lines(sp, "T-1", "footer")
  expect_identical(d$line[1L], "1")
  expect_identical(d$from[1L], "own")
  expect_true(all(d$from[-1L] == "def:page_small"))
  expect_true(all(startsWith(d$line[-1L], "last:")))
  # a definition's target: its own page (a page style extends none); NA,
  # page_standard
  expect_identical(names(.pgs_layers(sp, "@tflspec_v1/page_small")), "own")
  expect_identical(.pgs_arg(sp, "@tflspec_v1/page_small", "rtf_page", "margin_left_in")$from, "own")
  expect_identical(names(.pgs_layers(sp, NA_character_)), "own")
  expect_identical(.pgs_def_id(sp, NA_character_), "tflspec_v1/page_standard")
  # the styles to choose, page_standard first; the reports a page style reaches
  nm <- .pgs_style_names(sp)
  expect_identical(nm[1L], "page_standard")
  expect_true(all(c("page_small") %in% nm))
  expect_false("style_table" %in% nm)
  expect_identical(.pgs_def_reports(sp, "tflspec_v1/page_small"), "T-1")
  expect_identical(sort(.pgs_def_reports(sp, "tflspec_v1/page_standard")), c("L-1", "T-2"))
})

test_that("a study-wide edit's definition: where the value comes from, the page style for none; unsaved edits first", {
  skip_on_cran()
  pc_skip()
  root <- tempfile("pgc")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  sp <- pc_spec(pc_study(root))
  t <- "@tflspec_v1/page_small"
  expect_identical(.pgs_def_target(sp, t, c("rtf_page", "margin_left_in")), t)
  hdr <- .pgs_lines(sp, t, "header")
  expect_identical(.pgs_def_target(sp, t, c("header", hdr$line[1L])), t)
  expect_identical(.pgs_def_target(sp, t, c("rtf_document", "watermark")), t)
  # (a report's edit is its own)
  expect_identical(.pgs_def_target(sp, "T-1", c("rtf_page", "margin_left_in")), "T-1")
  # an unsaved edit (style_edits) is read before the file
  sp$style_edits <- list(`tflspec_v1/page_standard` = list(rtf_document = list(watermark = "DRAFT")))
  a <- .pgs_arg(sp, "T-2", "rtf_document", "watermark")
  expect_identical(list(a$value, a$from), list("DRAFT", "def:page_standard"))
  expect_null(.pgs_arg(sp, "T-1", "rtf_document", "watermark")$value)
  expect_identical(.pgs_def_target(sp, "@tflspec_v1/page_standard", c("rtf_document", "watermark")),
                   "@tflspec_v1/page_standard")
})

test_that("no copy of the series: the installed series' page, read only", {
  skip_on_cran()
  pc_skip()
  root <- tempfile("pgc")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- file.path(root, "STUDY-NC")
  dir.create(st)
  writeLines(c("spec_version: 3", "study_id: STUDY-NC"), file.path(st, "study.yml"))
  sp <- list(study = tflspec::tfl_read_study_spec(st),
             outputs = list(`T-1` = list(id = "T-1", kind = "table",
                                         template = list(name = c("tflspec_v1/page_small",
                                                                  "tflspec_v1/style_table")))))
  ch <- .pgs_chain(sp$study, .pgs_def_id(sp, "T-1"))
  expect_false(ch$copied)
  expect_identical(ch$chain, "page_small")
  expect_identical(.pgs_arg(sp, "T-1", "rtf_page", "margin_left_in")$from, "def:page_small")
  expect_error(.pgs_copy_series(list(study = list(dir = NULL))), "Save the study first")
})

test_that("the page stages only: a parent with no page (several `extends:`, canon 12-07) is left out", {
  skip_on_cran()
  pc_skip()
  root <- tempfile("pgc")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- pc_study(root)
  sp <- list(study = tflspec::tfl_read_study_spec(st),
             outputs = list(`T-1` = list(id = "T-1", kind = "table",
                                         template = list(name = "tflspec_v1/t_summary",
                                                         by = list("TRT01A")))))
  ch <- .pgs_chain(sp$study, .pgs_def_id(sp, "T-1"))
  expect_identical(ch$chain, c("t_summary", "page_standard"))
  expect_identical(names(ch$pages), ch$chain)
  expect_identical(names(.pgs_layers(sp, "T-1")), c("own", "def:t_summary", "def:page_standard"))
  expect_identical(.pgs_arg(sp, "T-1", "rtf_page", "paper_size")$from, "def:page_standard")
})

test_that("a definition's page written back keeps its blocks as sequences", {
  pg <- list(header = list(`first:1` = list(left = "A"), `first:2` = list(left = "B")),
             footer = list(`last:1` = list(left = "C")))
  out <- .pgs_unflat_page(pg, TRUE)
  expect_null(names(out$header$first))
  expect_identical(out$header$first[[2L]]$left, "B")
  expect_null(names(out$footer$last))
  # (a gap in the numbers keeps the map)
  gap <- .pgs_unflat_page(list(footer = list(`last:98` = list(left = "x"))), TRUE)
  expect_identical(names(gap$footer$last), "98")
})

test_that("a study that copies two series: the series is named, never guessed (canon 12-04)", {
  d <- tempfile("pgs-two")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  for (s in c("acme_v1", "tflspec_v1")) {
    dir.create(file.path(d, "spec", "series", s), recursive = TRUE)
    writeLines("name: x", file.path(d, "spec", "series", s, "series.yml"))
  }
  st <- list(dir = d)
  expect_error(.pgs_study_series(st), "several series (acme_v1, tflspec_v1)", fixed = TRUE)
  sp <- list(study = st, outputs = list(`T-1` = list(template = "style_table"),
                                        `T-2` = list(template = "acme_v1/page_standard")))
  # (a bare name and the study-wide target stop; a named one is as written)
  expect_error(.pgs_def_id(sp, "T-1"), "name the template of T-1 with its series", fixed = TRUE)
  expect_error(.pgs_def_id(sp, NA_character_), "none is its main one", fixed = TRUE)
  expect_identical(.pgs_def_id(sp, "T-2"), "acme_v1/page_standard")
})
