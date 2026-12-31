# One direction (tflplanner#1513): a study's definition is its object (`p$spec`);
# the rows (p$sheets, p$ard, p$lf, p$outputs, p$fig_designs, p$study, p$setup) are a
# view made from it.  Nothing turns rows back into the object, a file or the
# study's state.  Fictional data only.

# the package's functions as they are loaded: a name's callers
od_callers <- function(what) {
  ns <- asNamespace("tflplanner")
  fns <- Filter(is.function, mget(ls(ns, all.names = TRUE), envir = ns))
  names(fns)[vapply(fns, function(f) what %in% all.names(body(f)), NA)]
}

# a study of two reports with an ARD, a listing and a figure
od_study <- function(env = parent.frame()) {
  local_home(env = env)
  suppressMessages(.create_sample01(run = FALSE))
  suppressMessages(open_study("SAMPLE-01"))
}

# every kind of row changed by hand
od_by_hand <- function(p) {
  p$outputs$description[1L] <- "BY-HAND label"
  p$sheets$cells$template[1L] <- "BY-HAND cell"
  p$ard$analyses$label[1L] <- "BY-HAND analysis"
  p$ard$populations$label[1L] <- "BY-HAND set"
  p$lf$listing_cols$label[1L] <- "BY-HAND column"
  p$study[["treatment"]] <- "BYHAND"
  p$setup <- "by_hand <- 'BY-HAND setup'"
  p
}

test_that("no function makes the object or a file of the rows", {
  # (tflspec's converter from rows to YAML: the AI kit's example of the format alone)
  expect_identical(od_callers("tfl_yaml_from_sheets"), ".ai_example_study")
  gone <- c(".spec_sync", ".spec_bridge", ".spec_now", ".spec_ensure", ".spec_in_step", ".spec_rebase", ".planner_sheets")
  expect_false(any(gone %in% ls(asNamespace("tflplanner"), all.names = TRUE)))
})

test_that("rows changed by hand reach neither the object nor a draft", {
  skip_on_cran()
  s <- od_study()
  p <- od_by_hand(s$planner)
  expect_identical(p$spec, s$planner$spec)
  # ... nor an edit made after them
  id <- p$outputs$output_id[1L]
  q <- set_page_line(p, id, "footnotes", 1, left = "A note")
  r <- set_page_line(s$planner, id, "footnotes", 1, left = "A note")
  expect_identical(q$spec[c("study", "outputs", "text", "where")], r$spec[c("study", "outputs", "text", "where")])
  expect_false(any(grepl("BY-HAND|BYHAND", unlist(q$spec$text))))
  # the state's text is the object's: what a draft is read back from
  s$planner <- p
  st <- .state_of(s)
  expect_false(any(grepl("BY-HAND|BYHAND", unlist(st$text))))
  expect_false(.unsaved(s, open_study("SAMPLE-01")))
  .write_draft(s)
  expect_false(any(grepl("BY-HAND|BYHAND", unlist(.read_draft("SAMPLE-01")$planner$spec))))
})

test_that("a save says which rows were changed by hand, and writes the object", {
  skip_on_cran()
  s <- od_study()
  files <- function() {
    f <- list.files(s$path, recursive = TRUE, full.names = TRUE)
    f <- f[grepl("[.](yml|R)$", f)]
    stats::setNames(lapply(f, function(x) grep("^updated:", readLines(x, warn = FALSE), value = TRUE, invert = TRUE)), f)
  }
  # (what the package's own functions change is no change by hand: no warning)
  p <- set_page_line(s$planner, "T-14-1-1", "footnotes", 1, left = "A note")
  s$planner <- p
  expect_no_warning(s <- suppressMessages(save_study(s)))
  before <- files()
  hand <- s
  hand$planner <- od_by_hand(s$planner)
  id <- s$planner$outputs$output_id[1L]
  expect_warning(out <- suppressMessages(save_study(hand)), paste0("changed by hand \\(.*", id, ".*study, setup, .*populations\\)"))
  expect_identical(files(), before)
  # the study it gives back, and its state, say what the files say
  expect_length(.rows_that_differ(out$planner, s$planner), 0L)
  expect_false(any(grepl("BY-HAND|BYHAND", unlist(.read_state("SAMPLE-01")))))
  expect_identical(suppressMessages(open_study("SAMPLE-01"))$spec$status, "same")
})

test_that("rows changed by hand are told from an edit of the whole study, a rename and a report taken out", {
  skip_on_cran()
  s <- od_study()
  st <- .read_state("SAMPLE-01")
  ids <- s$planner$outputs$output_id
  p <- .spec_set_rounding(s$planner, setdiff(c("r", "sas"), .forced_rounding(s$planner))[1L])
  p <- set_study_codelist(p, "SEX", data.frame(value = c("M", "F"), label = c("Men", "Women")))
  p <- set_study_token(p, "COMPANY", "Another")
  p <- rename_output(p, ids[2L], "T-RENAMED")
  p <- remove_output(p, ids[3L])
  p <- .set_list_order(p, rev(p$outputs$output_id))
  expect_length(.hand_rows(p, st), 0L)
  expect_length(.rows_that_differ(p, .planner_of_spec(p$spec, p$spec$meta)), 0L)
  # ... with rows by hand on top: those and no others
  p$outputs$description[p$outputs$output_id == "T-RENAMED"] <- "BY-HAND label"
  p$study[["treatment"]] <- "BYHAND"
  p$sheets$tokens$value[1L] <- "BY-HAND token"
  p$sheets$codelists[nrow(p$sheets$codelists) + 1L, c("variable", "value")] <- c("SEX", "BY-HAND value")
  expect_setequal(.hand_rows(p, st), c("T-RENAMED", "study", "tokens", "codelists"))
  # the reports put in another order by hand, one taken out
  p <- s$planner
  p$outputs <- p$outputs[rev(seq_along(ids)), ]
  expect_identical(.hand_rows(p, st), "the order of the reports")
  p <- s$planner
  p$outputs <- p$outputs[-1L, ]
  expect_identical(.hand_rows(p, st), ids[1L])
})

test_that("a folder with a study.yml alone is a study with no report yet, and takes one", {
  skip_on_cran()
  local_home()
  d <- file.path(withr::local_tempdir(), "OD-2")
  dir.create(d)
  y <- c("# ours", "study_id: OD-2", "title: A study", "spec_version: 3")
  writeLines(y, file.path(d, "study.yml"))
  s <- suppressMessages(register_study(d))
  expect_s3_class(s$planner$spec$study, "tfl_study_spec")
  expect_length(s$planner$spec$outputs, 0L)
  # (reading writes nothing)
  expect_identical(readLines(file.path(d, "study.yml")), y)
  # (with no copy of a series it opens; the first report needs one)
  tfl_copy_templates(d, series = "tflspec_v1")
  s <- suppressMessages(open_study("OD-2"))
  s$planner <- add_output(s$planner, "T-1", "One", process_code = "x <- 1")
  expect_true(.unsaved(s, suppressMessages(open_study("OD-2"))))
  suppressMessages(save_study(s))
  expect_true(all(y[1:3] %in% readLines(file.path(d, "study.yml"))))
  expect_identical(output_ids(suppressMessages(open_study("OD-2"))$planner), "T-1")
})

test_that("a study whose files do not read has its rows to show, and no save or draft of them", {
  skip_on_cran()
  s <- od_study()
  st <- .read_state("SAMPLE-01")
  st$text <- NULL
  old <- .study_from_state(st)
  expect_true(old$planner$spec$unread)
  expect_identical(old$planner$outputs, s$planner$outputs)
  expect_null(.code_spec(old$planner))
  expect_null(.state_of(old)$text)
  expect_error(save_study(old), class = "tflplanner_spec_invalid")
})
