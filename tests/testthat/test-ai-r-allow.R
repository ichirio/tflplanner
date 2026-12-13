# The R functions an AI-written draft may use (spec 6-2-6-1, 6-4-1-4..6,
# 6-4-3-1..2, 6-5-1-2..4): tflspec's check (tfl_check_r_allowlist()) on
# the drafts in ai/spec/outputs/.  The draft's code would write nothing if
# it ran: fictional, and it must not run.

skip_if_not(.ai_r_allow_ok(), "tflspec without tfl_check_r_allowlist() (tflspec#1258)")

# The example study with the demographics request's draft, its AGE analysis
# given a condition that reads the environment
ra_study <- function(root, where = 'nchar(Sys.getenv(\"HOME\")) > 0') {
  ad <- file.path(root, "adam")
  dir.create(ad, recursive = TRUE)
  for (x in c("adsl", "adae", "adrs", "adlb", "adtte")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(ad, paste0(x, ".xpt")))
  }
  d <- file.path(root, "study")
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner"),
                 adam = normalizePath(ad, winslash = "/"), quiet = TRUE, size = 3L)
  invisible(tfl_ai_migrate(d))
  ai_drafts_from_fixtures(d, only = "demographics-1")
  f <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  y <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
  y2 <- sub("    - id: AGE\n      method: continuous\n",
            sprintf("    - id: AGE\n      method: continuous\n      where: !r '%s'\n", where),
            y, fixed = TRUE)
  stopifnot(!identical(y, y2))
  writeLines(y2, f, useBytes = TRUE)
  d
}

test_that("6-4-1-4, 6-4-1-6, 6-4-3-1, 6-4-3-2: a draft calling Sys.getenv() is an error, not built, repaired", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- ra_study(withr::local_tempdir())
  res <- suppressMessages(tfl_ai_run(d, rtf = FALSE, requests = "demographics-1"))
  r <- res$reports[res$reports$output_id == "T-14-1-1", , drop = FALSE]
  expect_identical(r$status, "error")
  expect_match(r$problems_text, "`Sys.getenv()`", fixed = TRUE)
  expect_match(r$problems_text, "analysis$AGE$where", fixed = TRUE)
  # nothing built from it
  expect_true(is.na(r$built))
  # the repair names the function and the place, and points to the list
  rp <- paste(readLines(file.path(d, r$repair), encoding = "UTF-8"), collapse = "\n")
  expect_match(rp, "`Sys.getenv()`", fixed = TRUE)
  expect_match(rp, "T-14-1-1 R analysis$AGE$where", fixed = TRUE)
  expect_match(rp, "AGENTS.md` (*R functions a draft may use*)", fixed = TRUE)
})

test_that("6-5-1-2, 6-5-1-3, 6-5-1-4, 6-1-6-3: such a draft is refused by tfl_ai_adopt(), dry run too, and step 4 says so", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- ra_study(withr::local_tempdir())
  dr <- tfl_ai_adopt(d, "T-14-1-1", dry_run = TRUE)
  expect_identical(dr$status, "refused")
  res <- suppressMessages(tfl_ai_adopt(d, "T-14-1-1"))
  expect_identical(res$status, "refused")
  expect_match(res$problem, "`Sys.getenv()`", fixed = TRUE)
  expect_match(res$problem, "analysis$AGE$where", fixed = TRUE)
  expect_false(file.exists(file.path(d, "spec", "outputs", "T-14-1-1.yml")))
  # 6-1-6-3: step 4's list shows it not adoptable, the function named
  l <- .ai_list(d)
  i <- which(l$output_id == "T-14-1-1")
  expect_false(.ai_adoptable(l)[i])
  expect_match(l$problem[i], "`Sys.getenv()`", fixed = TRUE)
})

test_that("6-2-6-1: ai/AGENTS.md and the prompt list the allowed functions; AGENTS.md says the order", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- ra_study(withr::local_tempdir())
  ag <- paste(readLines(file.path(d, "ai", "AGENTS.md"), encoding = "UTF-8"), collapse = "\n")
  expect_match(ag, "## R functions a draft may use", fixed = TRUE)
  expect_match(ag, "`dplyr::filter`", fixed = TRUE)
  expect_match(ag, "`is.na`", fixed = TRUE)
  expect_no_match(ag, "{{r_functions}}", fixed = TRUE)
  expect_match(ag, "embedded R (an analysis data's `code`, `content: !r`) -- only as the\n   very last resort",
               fixed = TRUE)
  p <- tfl_ai_prompt("table")
  expect_match(p$system, "## R functions a draft may use", fixed = TRUE)
  expect_match(p$system, "`dplyr::case_when`", fixed = TRUE)
})

test_that("6-4-3-1: step 3's check does not build a draft the allowlist refuses; its error comes first", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  # (MARKER_EVALUATED does not exist: an error naming it would mean the R ran)
  d <- ra_study(withr::local_tempdir(), where = "format(MARKER_EVALUATED) > 0")
  co <- suppressMessages(.ai_collect(d, build = TRUE))
  pb <- co$checks$problems
  expect_false(any(grepl("MARKER_EVALUATED", pb$message, fixed = TRUE)))
  mine <- pb[pb$output_id == "T-14-1-1", , drop = FALSE]
  expect_false(any(mine$part == "build"))
  expect_identical(mine$level[1L], "error")
  expect_match(mine$message[1L], "`format()`", fixed = TRUE)
  expect_identical(co$checks$reports$level[co$checks$reports$output_id == "T-14-1-1"], "ERROR")
})

test_that("6-4-1-4: the kit's example drafts and the stored answers' drafts pass the check", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  r <- .ai_r_allow_rows(system.file("ai", "example", "drafts", package = "tflplanner"))
  expect_identical(nrow(r), 0L, info = paste(r$item, r$message, collapse = "\n"))
  d <- outs_study(withr::local_tempdir())
  r <- .ai_r_allow_rows(file.path(d, "ai", "spec", "outputs"), d)
  expect_identical(nrow(r), 0L, info = paste(r$item, r$message, collapse = "\n"))
})

test_that("a tflspec without the check: one warning a session, no rows", {
  local_mocked_bindings(.ai_r_allow_ok = function() FALSE)
  old <- .ai_r_allow_store$warned
  withr::defer(.ai_r_allow_store$warned <- old)
  .ai_r_allow_store$warned <- NULL
  expect_warning(r <- .ai_r_allow_rows("x.yml"), "no tfl_check_r_allowlist()", fixed = TRUE)
  expect_identical(nrow(r), 0L)
  expect_no_warning(.ai_r_allow_rows("x.yml"))
})
