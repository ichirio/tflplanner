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
  mine$planner$outputs$description[mine$planner$outputs$output_id == dm] <- "Mine"
  base <- .study_units(s)
  now <- base
  k <- paste0("entry:", dm)
  now[[k]]$label <- "By hand"
  m <- .merge_units(base, now, .study_units(mine))
  expect_setequal(m$clash, paste0(c("entry:", "report:"), dm))
  expect_length(m$take, 0L)
})
