library(testthat)
library(tflplanner)

# The CI's R CMD check asks for its number of test workers here: setup-r sets
# options(Ncpus = 1), which testthat reads before TESTTHAT_CPUS, and one
# process needs more than the 6 hours a job may run.
workers <- Sys.getenv("TFLPLANNER_TEST_WORKERS")
if (nzchar(workers)) options(Ncpus = as.integer(workers))

# "k/n" (the CI's macOS check, which takes two jobs): every n-th test file
# from the k-th; each file is in one part, a new one too
part <- as.integer(strsplit(Sys.getenv("TFLPLANNER_TEST_PART"), "/", fixed = TRUE)[[1L]])
if (length(part)) {
  files <- sort(sub("^test-(.*)[.][Rr]$", "\\1", list.files("testthat", pattern = "^test-.*[.][Rr]$")), method = "radix")
  mine <- files[(seq_along(files) - 1L) %% part[2L] == part[1L] - 1L]
  test_check("tflplanner", filter = paste0("^(", paste(gsub(".", "[.]", mine, fixed = TRUE), collapse = "|"), ")$"))
} else test_check("tflplanner")
