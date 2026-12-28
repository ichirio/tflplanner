# A report whose ID changes in its letters' case alone: on a file system that
# ignores case its old and new files are one, which a save must not take away.

# a study of files saved once
sl_study <- function(env = parent.frame()) {
  home <- local_home(env)
  suppressMessages(sample_study_copy(home))
  suppressMessages(save_study(suppressMessages(open_study("SAMPLE-01", home = home)), home = home))
}
sl_ignores_case <- function() {
  d <- withr_tempdir()
  file.create(file.path(d, "a"))
  file.exists(file.path(d, "A"))
}
sl_dirs <- c(spec = "spec/outputs", ard = "programs/ard", tfl = "programs/tfl")
# the files of the report `id`, whatever their letters, as each folder has them
sl_files <- function(root, id) lapply(sl_dirs, function(d) {
  f <- list.files(file.path(root, d))
  f[tolower(tools::file_path_sans_ext(f)) == tolower(id)]
})
# the new letters alone; where case counts, the old report's program stays
sl_expect <- function(root, new, old, ard = TRUE, info = NULL) {
  f <- sl_files(root, new)
  expect_identical(f$spec, paste0(new, ".yml"), info = info)
  expect_identical(f$ard, if (ard) paste0(new, ".R") else character(), info = info)
  expect_setequal(f$tfl, paste0(c(new, if (!sl_ignores_case()) old), ".R"))
}

test_that("a report renamed in its letters' case alone has its files once, in the new letters, after each save", {
  skip_on_cran()
  s <- sl_study()
  old <- "T-14-1-1"
  new <- "t-14-1-1"
  s$planner <- rename_output(s$planner, old, new)
  want <- s$planner$spec$outputs[[new]]
  # (the second save removed what the first had recorded under the old name)
  for (i in 1:2) {
    s <- suppressMessages(save_study(s))
    sl_expect(s$path, new, old, info = i)
  }
  s <- suppressMessages(open_study("SAMPLE-01"))
  expect_true(new %in% s$planner$outputs$output_id)
  expect_false(old %in% s$planner$outputs$output_id)
  expect_identical(s$planner$spec$outputs[[new]], want)
  expect_match(paste(readLines(file.path(s$path, "programs/ard", paste0(new, ".R")), warn = FALSE), collapse = "\n"), new, fixed = TRUE)
})

test_that("a report deleted and one added in other letters of its ID, in one save: the new one's files", {
  skip_on_cran()
  s <- sl_study()
  old <- "T-14-1-1"
  new <- "t-14-1-1"
  p <- copy_output(remove_output(s$planner, old), "T-14-2-2", new)
  s$planner <- p
  for (i in 1:2) {
    s <- suppressMessages(save_study(s))
    sl_expect(s$path, new, old, info = i)
  }
  # (one with no ARD: the old one's program goes)
  s$planner <- add_output(remove_output(s$planner, new), old, description = "New")
  s <- suppressMessages(save_study(s))
  sl_expect(s$path, old, new, ard = FALSE)
  s <- suppressMessages(open_study("SAMPLE-01"))
  expect_identical(s$planner$outputs$description[s$planner$outputs$output_id == old], "New")
})

test_that("a save stopped between the two renames puts the file back in its old letters", {
  skip_on_cran()
  skip_if_not(sl_ignores_case(), "this file system tells letters' case apart")
  s <- sl_study()
  was <- .save_snapshot(s$path)
  s$planner <- rename_output(s$planner, "T-14-1-1", "t-14-1-1")
  local({
    local_mocked_bindings(.save_step = function(name) if (identical(name, "name")) stop("cut"))
    expect_error(suppressMessages(save_study(s)), "cut")
  })
  expect_identical(.save_snapshot(s$path), was)
  s <- suppressMessages(save_study(s))
  sl_expect(s$path, "t-14-1-1", "T-14-1-1")
})
