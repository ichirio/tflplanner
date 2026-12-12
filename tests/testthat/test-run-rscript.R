test_that(".run_rscript() brings Japanese text and a Japanese path through unchanged", {
  skip_on_cran()
  label <- "解析対象集団"
  wd <- file.path(tempfile("rs"), "データ")
  dir.create(wd, recursive = TRUE)
  on.exit(unlink(dirname(wd), recursive = TRUE), add = TRUE)
  out <- file.path(wd, "out.rds")
  script <- c(
    sprintf("lab <- \"%s\"", label),
    sprintf("saveRDS(list(label = lab, wd = basename(getwd())), \"%s\")",
            gsub("\\", "/", out, fixed = TRUE)))
  f <- file.path(wd, "run.R")
  px <- .run_rscript(script, wd, 60, file = f)
  expect_identical(px$status, 0L)
  res <- readRDS(out)
  expect_identical(enc2utf8(res$label), label)
  expect_identical(enc2utf8(res$wd), "データ")
})

test_that(".run_rscript() returns an error of the child instead of raising it", {
  skip_on_cran()
  wd <- tempfile("rs")
  dir.create(wd)
  on.exit(unlink(wd, recursive = TRUE), add = TRUE)
  px <- .run_rscript("stop(\"it broke\")", wd, 60)
  expect_false(identical(px$status, 0L))
  expect_identical(.first_error(px$stdout), "it broke")
  # a file that exists is run as it is
  f <- file.path(wd, "p.R")
  writeLines("cat(\"ran\\n\")", f)
  px <- .run_rscript(NULL, wd, 60, file = f)
  expect_identical(px$status, 0L)
  expect_match(px$stdout, "ran")
})
