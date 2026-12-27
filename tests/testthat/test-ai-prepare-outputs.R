# tfl_ai_prepare(outputs = ): the requests of some reports only, the study's
# TOC whole (#1150)

po_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE, showWarnings = FALSE)
  for (x in c("adsl", "adae", "adrs", "adlb", "adtte")) {
    df <- getExportedValue("tflspec", x)
    for (v in names(df)) if (is.factor(df[[v]])) df[[v]] <- as.character(df[[v]])
    haven::write_xpt(df, file.path(d, "adam", paste0(x, ".xpt")))
  }
  d
}
po_book <- function() system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner")
po_ids <- function(req) unlist(strsplit(req$outputs, ", ", fixed = TRUE))

test_that("outputs = : only the reports named are asked for; the TOC keeps every report", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- po_study(withr::local_tempdir())
  copy_init_series(d)
  for (u in c("toc", "sheet")) {
    all <- tfl_ai_prepare(unit = u, d, po_book(), dry_run = TRUE, quiet = TRUE, size = 1L)
    ids <- po_ids(all$requests)
    expect_gt(length(ids), 2L)
    pick <- ids[c(1L, length(ids))]
    some <- tfl_ai_prepare(unit = u, d, po_book(), dry_run = TRUE, quiet = TRUE, size = 1L,
                           outputs = pick)
    expect_setequal(po_ids(some$requests), pick)
  }
  # written: the requests of those reports, the study's TOC all of them
  all <- tfl_ai_prepare(unit = "toc", d, po_book(), dry_run = TRUE, quiet = TRUE, size = 1L)
  ids <- po_ids(all$requests)
  pick <- ids[c(1L, length(ids))]
  # (a number as the TOC writes it, or not: 14.1.1 for T-14-1-1)
  given <- sub("^[TFL][.]", "", gsub("-", ".", pick))
  r <- tfl_ai_prepare(unit = "toc", d, po_book(), quiet = TRUE, size = 1L, outputs = given)
  expect_setequal(po_ids(r$requests), pick)
  md <- setdiff(list.files(file.path(d, "ai", "requests"), "[.]md$"), "index.md")
  expect_length(md, length(pick))
  toc <- yaml::read_yaml(file.path(d, "spec", "toc.yml"))
  toc_ids <- vapply(toc$outputs %||% toc, function(o) as.character(o$id %||% NA), "")
  expect_true(all(ids %in% toc_ids))
  # (the call's, not the study's: ai/prepare.yml does not keep it, the next
  # tfl_ai_prepare(dir) asks for every report)
  expect_false("outputs" %in% names(tfl_ai_prepare_settings(d)))
  # a number the TOC does not have stops, naming it
  expect_error(tfl_ai_prepare(unit = "toc", d, po_book(), dry_run = TRUE, quiet = TRUE,
                              outputs = "99.9.9"),
               "the TOC has no report '99.9.9'", fixed = TRUE)
})
