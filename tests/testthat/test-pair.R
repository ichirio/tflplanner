# tflplanner and tflspec that do not belong together (8-7-1-2, 1-1-2-1,
# 8-9-1-2)

test_that("a tflspec of another SPEC form stops, naming the older package (8-7-1-2)", {
  form <- .planner_spec_version()
  expect_identical(form, as.integer(tflspec::.spec_version))
  local_mocked_bindings(.tflspec_spec_version = function() form + 1L)
  expect_error(.check_pair(lang = "en"), "The older package is tflplanner\\.",
               class = "tflplanner_pair_mismatch")
  local_mocked_bindings(.tflspec_spec_version = function() form - 1L)
  e <- expect_error(.check_pair(lang = "en"), class = "tflplanner_pair_mismatch")
  expect_match(conditionMessage(e), "The older package is tflspec.", fixed = TRUE)
  expect_match(conditionMessage(e), "remotes::install_github(c(", fixed = TRUE)
})

test_that("a sample that does not read says the pair, and leaves nothing (1-1-2-1)", {
  skip_on_cran()
  home <- local_home()
  local_mocked_bindings(.console_language = function() "en")
  local_mocked_bindings(.sample_study_words = function(s) {
    stop("'extends' is no longer read", call. = FALSE)
  })
  e <- expect_error(suppressMessages(create_sample_study(run = FALSE)),
                    class = "tflplanner_pair_mismatch")
  expect_match(conditionMessage(e), "does not read tflplanner's own sample study", fixed = TRUE)
  expect_match(conditionMessage(e), "'extends' is no longer read", fixed = TRUE)
  expect_false(dir.exists(file.path(home, "ws", "SAMPLE-01")))
  expect_identical(nrow(list_studies()), 0L)
})

test_that("a package with no commit shows its version, installed from a file", {
  v <- .running_versions(c("tflplanner", "tflspec"),
                         desc = function(p) list(Version = "1.2.3"),
                         running = function(p) NULL, git = function(p) NULL)$packages
  msg <- conditionMessage(.pair_condition("Why.", lang = "en", versions = v))
  expect_match(msg, "  tflplanner 1.2.3, installed from a file", fixed = TRUE)
  expect_match(msg, "\"ichirio/tflspec\", \"ichirio/tflplanner\")", fixed = TRUE)
})

test_that("update_tflplanner()'s update installs each package, the version unchanged (8-9-1-2)", {
  skip_on_cran()
  skip_if_offline("api.github.com")
  # a remotes that notes what it is asked: the update leaves it to remotes,
  # which installs a package again when its commit differs
  lib <- withr_tempdir()
  src <- file.path(withr_tempdir(), "remotes")
  dir.create(file.path(src, "R"), recursive = TRUE)
  writeLines(c("Package: remotes", "Version: 99.0.0", "Title: Fake", "Description: Fake.",
               "License: MIT", "Author: x", "Maintainer: x <x@example.org>"),
             file.path(src, "DESCRIPTION"))
  writeLines("export(install_github)", file.path(src, "NAMESPACE"))
  log <- file.path(lib, "calls.txt")
  writeLines(sprintf("install_github <- function(repo, ...) cat(repo, '\\n', file = '%s', append = TRUE)",
                     gsub("\\\\", "/", log)), file.path(src, "R", "f.R"))
  rbin <- file.path(R.home("bin"), "R")
  system2(rbin, c("CMD", "INSTALL", "--no-test-load", paste0("--library=", shQuote(lib)), shQuote(src)),
          stdout = FALSE, stderr = FALSE)
  out <- processx::run(file.path(R.home("bin"), "Rscript"),
                       c(system.file("launcher", "update.R", package = "tflplanner"),
                         "--channel=dev", paste0("--lib=", lib)), error_on_status = FALSE)
  expect_identical(out$status, 0L)
  expect_identical(trimws(readLines(log)), paste0("ichirio/", c("rtfreporter", "tflspec", "tflplanner")))
})
