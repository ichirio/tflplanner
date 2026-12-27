library(testthat)
library(tflplanner)

# The CI's R CMD check asks for its number of test workers here: setup-r sets
# options(Ncpus = 1), which testthat reads before TESTTHAT_CPUS, and one
# process needs more than the 6 hours a job may run.
workers <- Sys.getenv("TFLPLANNER_TEST_WORKERS")
if (nzchar(workers)) options(Ncpus = as.integer(workers))

# "k/n" (the CI's macOS check, which takes several jobs): the test files of
# part k alone.  .github/test-parts.R, which the check's package does not hold,
# spreads them; the job names the folder.
part <- as.integer(strsplit(Sys.getenv("TFLPLANNER_TEST_PART"), "/", fixed = TRUE)[[1L]])
if (length(part)) {
  ci <- Sys.getenv("TFLPLANNER_CI_DIR")
  source(file.path(ci, "test-parts.R"))
  parts <- test_parts(list.files("testthat", pattern = "^test-.*[.][Rr]$"), file.path(ci, "test-shards.csv"), part[2L])
  test_check("tflplanner", filter = test_parts_filter(names(parts)[parts == part[1L]]))
} else test_check("tflplanner")
