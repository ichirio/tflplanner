# 6-5-1-7 / 6-5-1-7-1: a draft with no `label:` is copied with the title the
# list of reports (spec/toc.yml) gives it, and the result says for which
# reports; with none there either, it is copied without, and the result says so.
# A draft's own label is never touched.  Made-up study.

alf_study <- function(env = parent.frame()) {
  d <- file.path(withr::local_tempdir(.local_envir = env), "study")
  dir.create(file.path(d, "ai", "spec", "outputs"), recursive = TRUE)
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c("outputs:",
               "  - {id: T-1, kind: table, label: Title from the list}",
               "  - {id: T-2, kind: table}",
               "  - {id: T-3, kind: table, label: List title of three}"), file.path(d, "spec", "toc.yml"))
  for (id in c("T-1", "T-2", "T-3")) {
    tflspec::tfl_write_output(spec_output("table", id, label = if (id == "T-3") "Own title of three"),
                              file.path(d, "ai", "spec", "outputs", paste0(id, ".yml")))
  }
  d
}

test_that("6-5-1-7 the copy fills `label:` from the list of reports, and the result says for which", {
  d <- alf_study()
  r <- tfl_ai_adopt(d, dry_run = TRUE)
  expect_identical(stats::setNames(r$title, r$output_id), c(`T-1` = "filled", `T-2` = "missing", `T-3` = NA))
  expect_identical(r$label[r$output_id == "T-1"], "Title from the list")
  expect_false(file.exists(file.path(d, "spec", "outputs", "T-1.yml")))
  expect_message(r <- tfl_ai_adopt(d), "T-1: \"Title from the list\"")
  expect_identical(stats::setNames(r$title, r$output_id), c(`T-1` = "filled", `T-2` = "missing", `T-3` = NA))
  lab <- function(f) tflspec::tfl_read_output(f)$label
  expect_identical(lab(file.path(d, "spec", "outputs", "T-1.yml")), "Title from the list")
  # (the draft, from which the file was copied, has it too)
  expect_identical(lab(file.path(d, "ai", "spec", "outputs", "T-1.yml")), "Title from the list")
  # a draft's own label is never touched
  expect_identical(lab(file.path(d, "spec", "outputs", "T-3.yml")), "Own title of three")
})

test_that("6-5-1-7-1 no title in the list either: copied without, and the result says so", {
  d <- alf_study()
  expect_message(r <- tfl_ai_adopt(d, "T-2"), "T-2 has no `label:` and the list of reports has no title")
  expect_identical(r$title, "missing")
  expect_true(is.na(r$label))
  expect_true(file.exists(file.path(d, "spec", "outputs", "T-2.yml")))
  expect_true(all(is.na(tflspec::tfl_read_output(file.path(d, "spec", "outputs", "T-2.yml"))$label)))
})

test_that("5-2-12 the sample's reports have titles: no program has the untitled line", {
  home <- local_home()
  s <- suppressMessages(create_sample_study(run = FALSE, home = home))
  s <- suppressMessages(save_study(s, home = home))
  f <- list.files(file.path(s$path, "programs", "tfl"), pattern = "[.]R$", full.names = TRUE)
  expect_gt(length(f), 5L)
  expect_false(any(vapply(f, function(x) any(startsWith(readLines(x, warn = FALSE), "# untitled:")), NA)))
})
