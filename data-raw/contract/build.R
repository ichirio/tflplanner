# Builds the contract fixtures of tflplanner's consumers of tflspec's
# argument dictionary (tflspec#1075, step 0):
# tests/testthat/fixtures/contract/<name>.rds, one file for each item of
# tests/testthat/helper-contract.R, and versions.csv (the versions of R,
# tflspec, rtfreporter, cards, cardx, ggplot2 and survival, as they are
# installed now).
#
# How to run: install THIS branch of tflplanner and the tflspec of the same
# `next` into a work library, set R_USER_CONFIG_DIR / R_USER_DATA_DIR /
# R_USER_CACHE_DIR to a work folder, then from the package's source folder:
#   Rscript data-raw/contract/build.R
#
# When to rebuild: only when a change of the contract is agreed (a new schema
# argument, a field added on purpose ...).  A refactor of tflspec's dictionary
# must not need it: a test that fails after one is a change of behaviour.
# Rebuild after a version change of cards, cardx, ggplot2 or survival only to
# follow it (the tests of an item that reads them are skipped until then).
# Review the diff of versions.csv and say in the PR which items moved and why.

stopifnot(file.exists("DESCRIPTION"), file.exists("tests/testthat/helper-contract.R"))
suppressPackageStartupMessages(library(tflplanner))
# (the items call tflplanner's internal functions: the helper is read in an
# environment whose parent is the package's namespace, as the tests have it)
env <- new.env(parent = asNamespace("tflplanner"))
sys.source("tests/testthat/helper-contract.R", envir = env)

out <- file.path("tests", "testthat", "fixtures", "contract")
dir.create(out, recursive = TRUE, showWarnings = FALSE)

for (nm in names(env$contract_items())) {
  saveRDS(env$contract_value(nm), file.path(out, paste0(nm, ".rds")), version = 2)
  cat("saved", nm, "\n")
}

pk <- env$contract_version_pkgs()
v <- data.frame(package = pk, version = vapply(pk, env$contract_version, ""),
                stringsAsFactors = FALSE)
v <- v[!is.na(v$version), , drop = FALSE]
utils::write.csv(v, file.path(out, "versions.csv"), row.names = FALSE, eol = "\n")
print(v, row.names = FALSE)
