# A report nobody has defined yet (a row of the TOC and no more) is shown as not
# made, in plain words, and not as an error that names a program that is not
# there (#1634).

test_that("a table with no analyses is not defined yet, also with the program of before", {
  p <- add_output(add_output(program_planner(), "T1", type = "table"), "F1", type = "figure")
  s <- new_study("UNDEF", planner = p)
  expect_identical(study_status(s)$status, c("todo", "todo"))
  f <- file.path(s$path, study_layout()[["programs_tfl"]], "T1.R")
  have <- readLines(f)
  expect_false(any(grepl("programs/ard", have, fixed = TRUE)))

  # a program of before, recorded as written from this definition: it asks for an
  # ARD no program makes, so it is written anew
  at <- grep("is still to be written", have, fixed = TRUE)
  expect_length(at, 1L)
  have[at] <- "stop(\"The study ARD has no rows for T1: run programs/ard/T1.R first.\")"
  body <- .body_hash(have)
  have <- sub("^(#  Checksum   : *).*", paste0("\\1", body), have)
  writeLines(have, f)
  .program_defs_put(dirname(f), list(T1.R = c(.program_checksum(have), .program_def_md5(s$planner, "T1"))))
  expect_identical(as.vector(.program_state(s$planner, "T1", f)), "generated")
  # (not made before the save too, and not "outdated")
  expect_identical(study_status(s)$status, c("todo", "todo"))
  s <- save_study(s)
  expect_identical(study_status(s)$status, c("todo", "todo"))
  expect_true(any(grepl("is still to be written", readLines(f), fixed = TRUE)))
  # a run that failed on it changes nothing; one that made it says its own state
  t0 <- Sys.time() + 600
  fake_run(s$path, "20260101_100000_all", "tfl", c("T1", "F1"), status = "ERROR", finished = t0 - 300)
  expect_identical(study_status(s)$status, c("todo", "todo"))
  fake_run(s$path, "20260102_100000_all", "tfl", "F1", finished = t0 - 200)
  st <- study_status(s)
  expect_identical(st$status[match(c("T1", "F1"), st$output_id)], c("todo", "ok"))
})

test_that("the Run tab's list says that a report is not defined yet, in both languages", {
  d <- data.frame(output_id = c("T1", "F1", "L1"), type = c("table", "figure", "listing"),
                  status = "todo", why = "", error = NA_character_)
  none <- rep("not built", 3L)
  expect_identical(.run_why(d, none, function(x) x),
                   c("Not defined yet (no analyses)", "Not defined yet (no analyses)", "Not defined yet"))
  ja <- .run_why(d, none, function(x) tr(x, "ja"))
  expect_identical(ja[1:2], rep("\u307e\u3060\u5b9a\u7fa9\u3057\u3066\u3044\u307e\u305b\u3093\uff08\u89e3\u6790\u304c\u3042\u308a\u307e\u305b\u3093\uff09", 2L))
})
