library(testthat)
library(tflplanner)

# The CI's R CMD check asks for its number of test workers here: setup-r sets
# options(Ncpus = 1), which testthat reads before TESTTHAT_CPUS, and one
# process needs more than the 6 hours a job may run.
workers <- Sys.getenv("TFLPLANNER_TEST_WORKERS")
if (nzchar(workers)) options(Ncpus = as.integer(workers))

test_check("tflplanner")
