# The macOS check's test files in n parts, each a job of its own
# (R-CMD-check.yaml): read by tests/testthat.R there, and by
# tests/testthat/test-ci-parts.R.
#
# test_parts(files, map, n): the part (1 to n) of each test file.  The longest
# file first, to the part with the fewest minutes so far (the rule of
# quick-check.yaml's jobs), by the minutes of .github/test-shards.csv; a file
# that is not in it counts one minute.  The same files give the same parts in
# every job, so each file is in exactly one, a new one too.
test_parts <- function(files, map, n) {
  files <- sort(files, method = "radix")
  map <- utils::read.csv(map, comment.char = "#", colClasses = "character")
  min <- as.numeric(map$minutes)[match(files, map$file)]
  min[is.na(min)] <- 1
  sum_of <- numeric(n)
  part <- stats::setNames(integer(length(files)), files)
  for (i in order(-min, files, method = "radix")) {
    part[i] <- which.min(sum_of)
    sum_of[part[i]] <- sum_of[part[i]] + min[i]
  }
  part
}

# The filter of testthat::test_check() that takes these files alone.
test_parts_filter <- function(files) {
  names <- sub("^test-(.*)[.][Rr]$", "\\1", files)
  paste0("^(", paste(gsub(".", "[.]", names, fixed = TRUE), collapse = "|"), ")$")
}
