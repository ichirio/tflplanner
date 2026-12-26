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

test_that("a child's error is said in any language R speaks there (#1299)", {
  skip_on_cran()
  wd <- tempfile("rs")
  dir.create(wd)
  on.exit(unlink(wd, recursive = TRUE), add = TRUE)
  withr::local_envvar(LANGUAGE = "ja")
  # (a long call: R writes the message on the next line; an error the
  # script catches itself is not the one said)
  script <- c("x <- tryCatch(stop(\"caught\"), error = function(e) 1)",
              "try(stop(\"tried\"), silent = TRUE)",
              "check_dummy_population <- function(population, analysis_set, by) stop(\"DUMMY set not found\\nsecond line\")",
              "check_dummy_population(\"DUMMY-SET-001\", analysis_set = \"DUMMY\", by = \"ARM_A\")")
  px <- .run_rscript(script, wd, 60)
  expect_false(identical(px$status, 0L))
  expect_identical(.first_error(px$stdout), "DUMMY set not found second line")
  # a file run as it is (no marker line): R's own Japanese line
  f <- file.path(wd, "p.R")
  writeLines("stop(\"made-up failure\")", f)
  px <- .run_rscript(NULL, wd, 60, file = f)
  expect_identical(.first_error(px$stdout), "made-up failure")
})

test_that("a package not installed gets its install hint in any language (#1299)", {
  skip_on_cran()
  wd <- tempfile("rs")
  dir.create(wd)
  on.exit(unlink(wd, recursive = TRUE), add = TRUE)
  withr::local_envvar(LANGUAGE = "ja")
  px <- .run_rscript("library(dummypkgnotthere)", wd, 60)
  why <- .first_error(px$stdout)
  expect_false(is.na(why))
  # (from the marked line's class and package, not its text)
  expect_identical(.error_marked(px$stdout)$class, "packageNotFoundError")
  expect_match(.problem_hint(why, px$stdout), "install.packages(\"dummypkgnotthere\")", fixed = TRUE)
  # a program run as it is: R's Japanese text
  f <- file.path(wd, "p.R")
  writeLines("library(dummypkgnotthere)", f)
  px <- .run_rscript(NULL, wd, 60, file = f)
  expect_match(.problem_hint(.first_error(px$stdout), px$stdout),
               "install.packages(\"dummypkgnotthere\")", fixed = TRUE)
})
