# The units of a study (R/study_units.R, tflplanner#1513 step 7): compared,
# merged three ways, and put into another state of the study

skip_on_cran()

.un_study <- function(env = parent.frame()) {
  home <- local_home(env)
  suppressMessages(sample_study_copy(home))
  suppressMessages(open_study("SAMPLE-01", home = home))
}
.un_merge <- function(base, mine, other) {
  m <- .merge_units(.study_units(base), .study_units(mine), .study_units(other))
  if (!length(m$clash)) m$study <- .put_units(mine, m$take, m$ids, m$reorder)
  m
}
.un_out <- function(s, id, ...) {
  o <- .spec_now(s$planner)$outputs[[id]]
  s$planner <- .spec_set_output(s$planner, id, utils::modifyList(o, list(...)))
  s
}
km <- "F-14-2-3"
dm <- "T-14-1-3"

test_that("a study against itself has no changed unit; each change is its own unit", {
  s <- .un_study()
  expect_identical(.changed_units(.study_units(s), .study_units(s)), character())
  # (read again from its files: the same)
  expect_identical(.changed_units(.study_units(s), .study_units(s, .spec_load(s$path))), character())
  a <- .un_out(s, km, note = "Mine")
  a$meta$title <- "Another title"
  a$planner <- .spec_study_edit(a$planner, function(st) {
    st$options$rounding <- "r"
    st
  })
  expect_setequal(.changed_units(.study_units(s), .study_units(a)), c(paste0("report:", km), "meta:title", "options:rounding"))
})

test_that("what the other changed is taken with its own lines; what both changed in different places is both; in one place it is a clash", {
  s <- .un_study()
  mine <- .un_out(s, dm, note = "Mine")
  other <- .un_out(s, km, note = "Other")
  rel <- other$planner$spec$where[[km]]
  other$planner$spec$text[[rel]] <- c("# a comment of the other's", other$planner$spec$text[[rel]])
  m <- .un_merge(s, mine, other)
  expect_identical(m$clash, character())
  expect_named(m$take, paste0("report:", km))
  sp <- m$study$planner$spec
  expect_identical(sp$text[[rel]], other$planner$spec$text[[rel]])
  expect_identical(sp$outputs[[km]]$note, "Other")
  expect_identical(sp$outputs[[dm]]$note, "Mine")
  # one report, two places
  m <- .un_merge(s, .un_out(s, km, note = "Mine"), .un_out(s, km, label = "Other label"))
  expect_identical(m$study$planner$spec$outputs[[km]][c("note", "label")], list(note = "Mine", label = "Other label"))
  # one place
  m <- .un_merge(s, .un_out(s, km, note = "Mine"), .un_out(s, km, note = "Other"))
  expect_identical(m$clash, paste0("report:", km))
})

test_that("a report added, one taken out and the list's order come over; both orders changed is a clash", {
  s <- .un_study()
  ids <- s$planner$outputs$output_id
  mine <- .un_out(s, dm, note = "Mine")
  other <- s
  other$planner <- remove_output(copy_output(other$planner, km, "F-14-2-9"), ids[1L])
  m <- .un_merge(s, mine, other)
  expect_identical(m$clash, character())
  p <- m$study$planner
  expect_identical(p$outputs$output_id, other$planner$outputs$output_id)
  expect_identical(.toc_ids(p$spec$study$toc$outputs), .toc_ids(other$planner$spec$study$toc$outputs))
  expect_setequal(names(p$spec$outputs), p$outputs$output_id)
  expect_identical(p$spec$outputs[[dm]]$note, "Mine")
  turned <- function(x, to) {
    e <- .toc_entries(x$planner)
    x$planner <- .spec_set_toc(x$planner, e[to])
    x
  }
  m <- .un_merge(s, mine, turned(s, rev(ids)))
  expect_identical(m$study$planner$outputs$output_id, rev(ids))
  expect_identical(.un_merge(s, turned(s, ids[c(2:length(ids), 1L)]), turned(s, rev(ids)))$clash, .order_unit)
})

test_that("a report's entry and file are answered together", {
  s <- .un_study()
  mine <- s
  mine$planner <- .set_report_label(mine$planner, dm, "Mine")
  base <- .study_units(s)
  now <- base
  k <- paste0("entry:", dm)
  now[[k]]$label <- "By hand"
  m <- .merge_units(base, now, .study_units(mine))
  expect_setequal(m$clash, paste0(c("entry:", "report:"), dm))
  expect_length(m$take, 0L)
})

# ---- a report answered as one thing --------------------------------------------

.un_ids <- function(s) list(files = names(s$planner$spec$outputs), list = .toc_ids(s$planner$spec$study$toc$outputs))
.un_has <- function(s, id) unname(vapply(.un_ids(s), function(x) id %in% x, NA))
.un_reads <- function(s, from) {
  o <- .spec_now(s$planner)$outputs[[km]]
  o$page$report$ard_source <- paste0("table:", from)
  s$planner <- .spec_set_output(s$planner, km, o)
  s
}

test_that("a report one side deleted and the other edited is asked about whole: its entry comes back as it was", {
  s <- .un_study()
  gone <- s
  gone$planner <- remove_output(s$planner, dm)
  edited <- .un_out(s, dm, note = "Mine")
  entry <- .toc_entries(s$planner)[[dm]]
  expect_gt(length(entry), 2L)
  m <- .merge_studies(s, edited, gone)
  expect_setequal(m$conflicts, paste0(c("report:", "entry:"), dm))
  expect_identical(.un_has(m$study, dm), c(FALSE, FALSE))
  expect_identical(.un_has(m$mine, dm), c(TRUE, TRUE))
  expect_identical(.toc_entries(m$mine$planner)[[dm]], entry)
  expect_identical(m$mine$planner$spec$outputs[[dm]]$note, "Mine")
  # the entry alone edited: no entry with no file
  listed <- s
  listed$planner <- .set_toc_key(s$planner, "label", stats::setNames(list("Mine"), dm))
  m <- .merge_studies(s, listed, gone)
  expect_setequal(m$conflicts, paste0(c("report:", "entry:"), dm))
  expect_identical(.un_has(m$mine, dm), c(TRUE, TRUE))
  # ... and the other way round
  m <- .merge_studies(s, gone, edited)
  expect_identical(.un_has(m$study, dm), c(TRUE, TRUE))
  expect_identical(.un_has(m$mine, dm), c(FALSE, FALSE))
})

test_that("a report renamed is one thing: the files' version has the old one alone, mine the new one alone", {
  s <- .un_reads(.un_study(), dm)
  mine <- s
  mine$planner <- rename_output(rename_output(s$planner, dm, "T-X"), "T-X", "T-Y")
  expect_identical(.renames(mine$planner), stats::setNames("T-Y", dm))
  expect_length(.renames(rename_output(mine$planner, "T-Y", dm)), 0L)
  now <- .un_out(s, dm, note = "By hand")
  m <- .merge_studies(s, mine, now)
  expect_setequal(m$conflicts, paste0(c("report:", "entry:"), rep(c(dm, "T-Y"), each = 2L)))
  source <- function(x) .spec_now(x$planner)$outputs[[km]]$page$report$ard_source
  expect_identical(c(.un_has(m$study, dm), .un_has(m$study, "T-Y")), c(TRUE, TRUE, FALSE, FALSE))
  expect_identical(m$study$planner$spec$outputs[[dm]]$note, "By hand")
  expect_identical(source(m$study), paste0("table:", dm))
  expect_length(.renames(m$study$planner), 0L)
  expect_identical(c(.un_has(m$mine, dm), .un_has(m$mine, "T-Y")), c(FALSE, FALSE, TRUE, TRUE))
  expect_identical(source(m$mine), "table:T-Y")
  expect_identical(.renames(m$mine$planner), stats::setNames("T-Y", dm))
  # the files changed another report: nothing to ask, the rename goes along
  m <- .merge_studies(s, mine, .un_out(s, "T-14-1-2", note = "By hand"))
  expect_length(m$conflicts, 0L)
  expect_identical(c(.un_has(m$study, dm), .un_has(m$study, "T-Y")), c(FALSE, FALSE, TRUE, TRUE))
  expect_identical(.renames(m$study$planner), stats::setNames("T-Y", dm))
  # deleted in the files: asked too
  gone <- s
  gone$planner <- remove_output(s$planner, dm)
  m <- .merge_studies(s, mine, gone)
  expect_true("report:T-Y" %in% m$conflicts)
  expect_identical(.un_has(m$study, "T-Y"), c(FALSE, FALSE))
  # a draft keeps it, a save clears it
  .write_draft(mine)
  expect_identical(.renames(.read_draft("SAMPLE-01")$planner), stats::setNames("T-Y", dm))
  expect_length(.renames(suppressMessages(save_study(mine))$planner), 0L)
})

test_that("comments alone: taken from the one side that wrote them; with another change both, or asked", {
  s <- .un_study()
  noted <- function(x, text) {
    rel <- x$planner$spec$where[[dm]]
    x$planner$spec$text[[rel]] <- c(text, x$planner$spec$text[[rel]])
    x
  }
  lines <- function(x) x$planner$spec$text[[x$planner$spec$where[[dm]]]]
  a <- noted(s, "# by the first")
  k <- paste0("report:", dm)
  expect_identical(.changed_units(.study_units(s), .study_units(a)), k)
  expect_identical(.changed_units(.study_units(s), .study_units(a), meaning = TRUE), character())
  m <- .merge_studies(s, a, .un_out(s, km, note = "Other"))
  expect_identical(lines(m$study), lines(a))
  # an edit of the other side's: both, the comment kept
  m <- .merge_studies(s, .un_out(s, dm, note = "Mine"), a)
  expect_length(m$conflicts, 0L)
  expect_true("# by the first" %in% lines(m$study))
  expect_identical(m$study$planner$spec$outputs[[dm]]$note, "Mine")
  # both wrote one
  m <- .merge_studies(s, noted(s, "# by the second"), a)
  expect_identical(m$conflicts, k)
  expect_true("# by the first" %in% lines(m$study))
  expect_true("# by the second" %in% lines(m$mine))
  # the file moved by the other side
  moved <- s
  rel <- s$planner$spec$where[[dm]]
  to <- file.path(dirname(rel), "sub", basename(rel))
  moved$planner$spec$where[[dm]] <- to
  names(moved$planner$spec$text)[names(moved$planner$spec$text) == rel] <- to
  m <- .merge_studies(s, .un_out(s, dm, note = "Mine"), moved)
  expect_length(m$conflicts, 0L)
  expect_identical(m$study$planner$spec$where[[dm]], to)
  expect_null(m$study$planner$spec$text[[rel]])
})

test_that("a code list of the study taken from another state is in the view too", {
  s <- .un_study()
  # (a report's list that is the study's: its rows in the view are made of it)
  r <- file.path(s$path, s$planner$spec$where[["T-14-1-1"]])
  y <- readLines(r, encoding = "UTF-8")
  i <- match("  RACE:", y)
  end <- i + match(TRUE, grepl("^ {0,2}[A-Za-z]", y[-seq_len(i)]))
  writeLines(c(y[seq_len(i - 1L)], "  RACE: {list: RACE}", y[end:length(y)]), r, useBytes = TRUE)
  s <- suppressMessages(reload_from_spec("SAMPLE-01"))
  f <- tflspec::.study_path("defaults")
  other <- s
  other$planner$spec$text[[f]] <- sub("label: Black or African American", "label: Black", s$planner$spec$text[[f]])
  k <- paste0("file:", f)
  out <- .put_units(s, .study_units(other)[k])
  expect_identical(out$planner$spec$study$codelists$RACE[["BLACK OR AFRICAN AMERICAN"]], "Black")
  writeLines(other$planner$spec$text[[f]], file.path(s$path, f))
  now <- suppressMessages(reload_from_spec("SAMPLE-01"))$planner
  expect_true("Black" %in% now$sheets$codelists$label)
  expect_identical(.planner_body(out$planner), .planner_body(now))
  expect_identical(.planner_body(out$planner$spec$base), .planner_body(out$planner))
})

test_that("what is unsaved: units, the page and series edits, the series copy's texts; an edit undone is none", {
  s <- .un_study()
  expect_false(.unsaved(s, s))
  a <- s
  a$planner$style_edits <- list("tflspec_v1/page_standard" = list(font = "x"))
  expect_true(.unsaved(a, s))
  b <- s
  b$planner$series_edits <- list(tflspec_v1 = list(x = "1"))
  expect_true(.unsaved(b, s))
  d <- s
  d$planner <- .spec_set_study_cells(s$planner, utils::modifyList(.cells_study(s$planner), list(na = "n/a")))
  expect_true(.unsaved(d, s))
  # both answers of a merge have them
  for (x in list(a, b, d)) {
    x$planner <- .un_out(x, dm, note = "Mine")$planner
    m <- .merge_studies(s, x, .un_out(s, dm, note = "By hand"))
    expect_identical(m$conflicts, paste0("report:", dm))
    for (y in list(m$study, m$mine)) expect_identical(.other_edits(y$planner), .other_edits(x$planner))
  }
  e <- .un_out(s, dm, note = "Mine")
  expect_true(.unsaved(e, s))
  e$planner <- .spec_set_output(e$planner, dm, s$planner$spec$outputs[[dm]])
  local_mocked_bindings(.spec_bridge_run = function(...) stop("the spec was worked out"))
  e$planner <- .set_report_label(e$planner, e$planner$outputs$output_id[1L], "typed")
  expect_true(.unsaved(e, s))
})

test_that("a report that takes the id of one renamed or deleted since the save is no report of the save", {
  p <- .un_study()$planner
  new <- function(p, id) add_output(p, id, process_code = "x <- 1", description = "New")
  # the renamed one deleted, another of its new id
  x <- new(remove_output(rename_output(p, dm, "T-X"), "T-X"), "T-X")
  expect_length(.renames(.spec_in_step(x)), 0L)
  # another of the old id, renamed too; one deleted, and its id used again
  x <- rename_output(new(rename_output(p, dm, "T-X"), dm), dm, "T-Z")
  expect_identical(.renames(x), stats::setNames("T-X", dm))
  x <- rename_output(new(remove_output(p, dm), dm), dm, "T-Z")
  expect_length(.renames(x), 0L)
  # two that change ids
  x <- rename_output(rename_output(rename_output(p, dm, "T-X"), km, dm), "T-X", km)
  expect_mapequal(.renames(x), stats::setNames(c(km, dm), c(dm, km)))
})

test_that("lines that cannot be merged are asked about, not an error", {
  s <- .un_study()
  a <- .un_out(s, dm, note = "by # hand")
  rel <- a$planner$spec$where[[dm]]
  y <- a$planner$spec$text[[rel]]
  # (by hand: the note on two lines, the second looks like a comment)
  i <- grep("^note:", y)
  a$planner$spec$text[[rel]] <- c(y[seq_len(i - 1L)], "note: \"by", "  # hand\"", y[-seq_len(i)])
  m <- .merge_studies(s, .un_out(s, dm, label = "Mine"), a)
  expect_identical(m$conflicts, paste0("report:", dm))
  expect_identical(m$mine$planner$spec$outputs[[dm]]$label, "Mine")
  expect_identical(m$study$planner$spec$text[[rel]], a$planner$spec$text[[rel]])
})
