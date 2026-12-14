# A step a template puts no items in has no template card: it starts empty
# and the report's function cards define it (canon 12-06; spec 07-cards
# 7-1-19).  The style's cards and the report's own items do not count as
# the template's.

# SAMPLE-01 copied, with a layout template that is tflspec_summary less its
# `content:` (so the content step is the style's cards only)
empty_step_study <- function() {
  src <- system.file("sample", "SAMPLE-01", package = "tflplanner")
  root <- tempfile("emptystep")
  dir.create(root)
  file.copy(src, root, recursive = TRUE)
  dir <- file.path(root, "SAMPLE-01")
  tdir <- file.path(dir, "spec", "series", "tflspec_v1", "templates")
  x <- readLines(file.path(tdir, "tflspec_summary.yml"), warn = FALSE)
  top <- grep("^[A-Za-z_]+:", x)
  at <- grep("^content:", x)
  end <- min(c(top[top > at], length(x) + 1L)) - 1L
  x <- x[-seq(at, end)]
  x <- sub("^name: tflspec_summary$", "name: no_content", x)
  writeLines(x, file.path(tdir, "no_content.yml"))
  list(root = root, dir = dir)
}

test_that("a template with no content items has no content card; one with items keeps it", {
  skip_on_cran()
  s <- empty_step_study()
  on.exit(unlink(s$root, recursive = TRUE), add = TRUE)
  study <- tflspec::tfl_read_study_spec(s$dir)
  o <- tflspec::tfl_read_output(testthat::test_path("fixtures", "twins", "T-14-1-1T.yml"))
  # (tflspec_summary: its own content items)
  expect_true(.tpl_step_has_items(o, study, "content"))
  # (the same less its content: the style's cards alone are not the template's)
  o2 <- o
  o2$template$name <- "tflspec_v1/no_content"
  expect_false(.tpl_step_has_items(o2, study, "content"))
  # (the report's own items do not make the step the template's)
  o2$content <- list(tflspec::tfl_item("plan_labels", list(AGE = "Age")))
  expect_false(.tpl_step_has_items(o2, study, "content"))
  # (its data and analysis steps keep their items: a table's rows go into its analyses)
  expect_true(.tpl_step_has_items(o2, study, "data"))
  expect_true(.tpl_step_has_items(o2, study, "ard"))
  # (a report that does not resolve: not told, the card stays)
  o3 <- o2
  o3$template$name <- "tflspec_v1/no_such_template"
  expect_identical(.tpl_step_has_items(o3, study, "content"), NA)
})

test_that("a step whose only template item its when: left out keeps its card, to say why (Codex M6, spec-v3 review)", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  nm <- "tflspec_v1/tflspec_hierarchy"
  invisible(tryCatch(tfl_copy_templates(s$path, nm), error = function(e) NULL))
  o <- tflspec::tfl_output("T-W-1", "table", label = "T-W-1",
                           template = list(name = nm, args = list(population = "SAF", from = "ADAE", by = "TRT01A",
                                                         hierarchy = c("AEBODSYS", "AEDECOD"),
                                                         total = FALSE)))
  p <- .spec_add_output(s$planner, o, label = "T-W-1")
  d <- .tpl_conditions(p, "T-W-1", "content")
  expect_false(is.null(d))
  # (no items left, but a when: record: the card stays)
  expect_false(.tpl_step_card_gone(FALSE, d))
  # (no items and no when: record: no card; items, or not told: the card stays)
  expect_true(.tpl_step_card_gone(FALSE, NULL))
  expect_false(.tpl_step_card_gone(TRUE, NULL))
  expect_false(.tpl_step_card_gone(NA, NULL))
})
