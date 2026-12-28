# The report list's changes on the study's SPEC (tflplanner#1513): the TOC's
# lines of what changed alone, the reports' files, and the list the same as
# the study opened from them.

rl_study <- function(env = parent.frame()) {
  home <- local_home(env)
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE, home = home))
  f <- file.path(s$path, "spec", "toc.yml")
  y <- readLines(f, encoding = "UTF-8")
  # a planned report with no file, a comment and a key by hand
  at <- grep("id: 14.1.3$", y)
  y <- append(y, c("    # asked for by the medical writer", "    owner: planning"), at)
  at <- grep("id: 14.1.4$", y)
  y <- append(y, c("  - id: 14.1.3.1", "    kind: table", "    label: Planned only"), at - 1L)
  writeLines(y, f, useBytes = TRUE)
  suppressMessages(open_study(s$path, home = home))
}
rl_toc <- function(p) p$spec$text[["spec/toc.yml"]]
rl_ids <- function(p) .toc_ids(p$spec$study$toc$outputs)
# the planner is the one its files give, and nothing waits for the bridge
rl_holds <- function(p, info) {
  expect_identical(.planner_body(p), p$spec$base, info = info)
  d <- tempfile("rl")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  f <- file.path(d, "toc.yml")
  writeLines(rl_toc(p), f, useBytes = TRUE)
  read <- yaml::yaml.load_file(f, handlers = list(r = function(x) x))$outputs
  expect_identical(.toc_ids(read), rl_ids(p), info = info)
  v <- .planner_from_spec(p$spec$study, p$spec$outputs)$outputs
  v <- v[match(p$outputs$output_id, v$output_id), ]
  rownames(v) <- NULL
  expect_identical(p$outputs, v, info = info)
}

test_that("copy, rename, delete, order and sets change their own lines of the TOC and leave the rest", {
  skip_on_cran()
  p <- .spec_in_step(rl_study()$planner)
  toc <- rl_toc(p)
  plan <- c("- id: 14.1.3.1", "label: Planned only", "# asked for by the medical writer", "owner: planning")
  keeps <- function(q, info) expect_true(all(plan %in% trimws(rl_toc(q))), info = info)

  q <- copy_output(p, "14.1.3", "14.1.3.2")
  rl_holds(q, "copy")
  keeps(q, "copy")
  expect_true(all(toc %in% rl_toc(q)))
  i <- match("14.1.3.2", q$outputs$output_id)
  expect_identical(q$outputs$description[i], p$outputs$description[p$outputs$output_id == "14.1.3"])
  expect_identical(q$outputs$output_id[i - 1L], "14.1.3")
  expect_identical(report_population(q, "14.1.3.2"), report_population(p, "14.1.3"))

  q <- rename_output(p, "14.1.3", "14.1.9")
  rl_holds(q, "rename")
  keeps(q, "rename")
  expect_identical(setdiff(toc, rl_toc(q)), "  - id: 14.1.3")
  expect_identical(setdiff(rl_toc(q), toc), "  - id: 14.1.9")
  # (in its place)
  expect_identical(match("14.1.9", rl_ids(q)), match("14.1.3", rl_ids(p)))
  expect_false("spec/outputs/14.1.3.yml" %in% names(q$spec$text))

  q <- remove_output(p, "14.1.2")
  rl_holds(q, "delete")
  keeps(q, "delete")
  expect_false("14.1.2" %in% c(rl_ids(q), q$outputs$output_id, names(q$spec$outputs)))
  expect_identical(nrow(q$outputs), nrow(p$outputs) - 1L)

  ids <- p$outputs$output_id
  q <- .set_list_order(p, ids[c(2L, 1L, seq_along(ids)[-(1:2)])])
  rl_holds(q, "order")
  keeps(q, "order")
  expect_identical(q$outputs$output_id[1:2], ids[2:1])
  expect_setequal(rl_toc(q), toc)
  expect_identical(sort_outputs(q)$outputs$output_id, p$outputs$output_id)

  q <- set_batch(p, "Topline", ids[c(1L, 3L)])
  rl_holds(q, "sets")
  keeps(q, "sets")
  expect_identical(batch_sets(q)$Topline, ids[c(1L, 3L)])
  q <- rename_batch(q, "Topline", "Final")
  expect_identical(batch_sets(q), list(Final = ids[c(1L, 3L)]))
  expect_identical(rl_toc(remove_batch(q, "Final")), toc)

  q <- .set_toc_key(p, "section", stats::setNames(list("14.9 Another section"), ids[1L]))
  rl_holds(q, "section")
  expect_identical(q$outputs$section[1L], "14.9 Another section")
  expect_error(.set_toc_key(p, "section", list(X = "a")), "No report 'X'")
})

test_that("a renamed table is read under its new id by the figure that prints its numbers; a copy has no file name of its own", {
  skip_on_cran()
  local_home()
  p <- .spec_in_step(suppressMessages(.create_sample01(run = FALSE))$planner)
  expect_identical(.figs_reading_table(p, "T-14-2-2"), "F-14-2-2")
  q <- rename_output(p, "T-14-2-2", "T-14-2-9")
  expect_identical(.figs_reading_table(q, "T-14-2-9"), "F-14-2-2")
  expect_true(any(grepl("ard_source: table:T-14-2-9", q$spec$text[["spec/outputs/F-14-2-2.yml"]], fixed = TRUE)))
  e <- .toc_entries(p)
  e[["T-14-2-2"]]$program <- "mine.R"
  e[["T-14-2-2"]]$sets <- "Topline"
  q <- copy_output(.spec_set_toc(p, e), "T-14-2-2", "T-14-2-8")
  expect_null(.toc_entries(q)[["T-14-2-8"]]$program)
  expect_null(.toc_entries(q)[["T-14-2-8"]]$sets)
  expect_identical(.toc_entries(q)[["T-14-2-2"]]$program, "mine.R")
})

test_that("a copy or a new name takes the entry the TOC plans for that id; one id is one entry", {
  skip_on_cran()
  p <- .spec_in_step(rl_study()$planner)
  one <- function(q, info) {
    rl_holds(q, info)
    expect_identical(sum(rl_ids(q) == "14.1.3.1"), 1L, info = info)
    expect_true("# asked for by the medical writer" %in% trimws(rl_toc(q)), info = info)
    expect_true("14.1.3.1" %in% q$outputs$output_id, info = info)
  }
  one(copy_output(p, "14.1.2", "14.1.3.1"), "copy")
  q <- rename_output(p, "14.1.2", "14.1.3.1")
  one(q, "rename")
  expect_false("14.1.2" %in% rl_ids(q))
})

test_that("a new name YAML must quote keeps its entry's lines and reads as it was given", {
  skip_on_cran()
  p <- .spec_in_step(rl_study()$planner)
  for (to in c("no", "T 1 #2", "12")) {
    q <- rename_output(p, "14.1.3", to)
    rl_holds(q, to)
    expect_true(to %in% rl_ids(q), info = to)
    expect_identical(length(setdiff(rl_toc(p), rl_toc(q))), 1L, info = to)
  }
})

test_that("a report the TOC does not name is listed, moved, renamed and given a set as any other", {
  skip_on_cran()
  p <- .spec_in_step(rl_study()$planner)
  e <- .toc_entries(p)
  p$spec <- .spec_put_toc(p$spec, list(outputs = unname(e[names(e) != "14.1.2"])))
  expect_false("14.1.2" %in% rl_ids(p))
  q <- set_batch(p, "Topline", "14.1.2")
  expect_identical(batch_sets(q)$Topline, "14.1.2")
  # (a report set of one is a word in the file, and in the object)
  expect_identical(.toc_entries(q)[["14.1.2"]]$sets, "Topline")
  expect_true("14.1.8" %in% rl_ids(rename_output(p, "14.1.2", "14.1.8")))
  ids <- setdiff(p$outputs$output_id, "14.1.2")
  expect_identical(.set_list_order(p, c("14.1.2", ids))$outputs$output_id[1L], "14.1.2")
})

test_that("the page form's section wins over the report's own token of that name", {
  skip_on_cran()
  p <- .spec_in_step(rl_study()$planner)
  p <- .pgs_set_token(p, "14.1.3", "OUTPUT_SECTION", "Old")
  q <- .set_report_info_spec(p, "14.1.3", "OUTPUT_SECTION", "14.1 New")
  expect_identical(q$outputs$section[q$outputs$output_id == "14.1.3"], "14.1 New")
  expect_null(q$spec$outputs[["14.1.3"]]$page$tokens[["OUTPUT_SECTION"]])
})

# rl_study()'s planner with the plan's own words on its planned entry
rl_planned <- function(...) {
  p <- .spec_in_step(rl_study(parent.frame())$planner)
  e <- .toc_entries(p)
  e[["14.1.3.1"]] <- utils::modifyList(e[["14.1.3.1"]], list(...))
  .spec_set_toc(p, e)
}

test_that("a copy or a new name on a planned id keeps the plan's title and section, has the report's set, and says so", {
  skip_on_cran()
  p <- rl_planned(section = "14.7 Planned", population = "XX", sets = "Topline")
  p$spec$text[["spec/outputs/14.1.2.yml"]] <- c("# by hand", p$spec$text[["spec/outputs/14.1.2.yml"]])
  set <- report_population(p, "14.1.2")
  for (how in c("copy", "rename")) {
    f <- if (how == "copy") copy_output else rename_output
    expect_message(q <- f(p, "14.1.2", "14.1.3.1"), paste0(
      "^14.1.3.1 keeps its planned title and section[.] Its analysis set is the report's, ", set, " [(]planned: XX[)][.]\n$"),
      info = how)
    rl_holds(q, how)
    row <- q$outputs[q$outputs$output_id == "14.1.3.1", ]
    expect_identical(c(row$description, row$section, row$population, row$batches),
                     c("Planned only", "14.7 Planned", set, "Topline"), info = how)
    expect_identical(q$spec$outputs[["14.1.3.1"]]$label, "Planned only", info = how)
    expect_identical(.o_population(q$spec$outputs[["14.1.3.1"]], q$spec$study), set, info = how)
    expect_identical(q$spec$text[["spec/outputs/14.1.3.1.yml"]][1L], "# by hand", info = how)
    expect_identical("14.1.2" %in% rl_ids(q), how == "copy", info = how)
  }
  # (a long title, on two lines of the file: the rest is the copied file's lines)
  long <- paste(rep("A long planned title", 8L), collapse = " ")
  p <- rl_planned(label = long)
  p$spec$text[["spec/outputs/14.1.2.yml"]] <- c("# by hand", p$spec$text[["spec/outputs/14.1.2.yml"]])
  suppressMessages(q <- copy_output(p, "14.1.2", "14.1.3.1"))
  expect_identical(q$spec$outputs[["14.1.3.1"]]$label, long)
  expect_identical(q$spec$text[["spec/outputs/14.1.3.1.yml"]][1L], "# by hand")
  # (the set planned is the copied report's: not named)
  p <- rl_planned(population = set)
  expect_message(copy_output(p, "14.1.2", "14.1.3.1"), "^14.1.3.1 keeps its planned title[.]\n$")
  # (nothing planned but the id: the copied report's title and section, nothing said)
  p <- rl_planned(label = NULL)
  expect_no_message(q <- copy_output(p, "14.1.2", "14.1.3.1"))
  rl_holds(q, "nothing planned")
  expect_identical(q$outputs$description[q$outputs$output_id == "14.1.3.1"],
                   p$outputs$description[p$outputs$output_id == "14.1.2"])
})

test_that("a new report on a planned id keeps the planned value of what is left empty", {
  skip_on_cran()
  p <- rl_planned(section = "14.7 Planned")
  q <- add_output(p, "14.1.3.1", description = "Typed", template = list(name = "tflspec_v1/t_dm_baseline"))
  rl_holds(q, "add")
  row <- q$outputs[q$outputs$output_id == "14.1.3.1", ]
  expect_identical(c(row$description, row$section), c("Typed", "14.7 Planned"))
  # (its set too, in the report as in the list; a set given wins)
  tp <- list(name = "tflspec_v1/t_dm_baseline")
  sets <- setdiff(p$ard$populations$population_id, report_population(q, "14.1.3.1"))
  p <- rl_planned(population = sets[1L])
  q <- add_output(p, "14.1.3.1", description = "Typed", template = tp)
  expect_identical(report_population(q, "14.1.3.1"), sets[1L])
  expect_identical(.o_population(q$spec$outputs[["14.1.3.1"]], q$spec$study), sets[1L])
  q <- add_output(p, "14.1.3.1", description = "Typed", template = tp, population = "SAF")
  expect_identical(report_population(q, "14.1.3.1"), "SAF")
})

test_that("an id the TOC plans in other letters is refused, the same letters are not", {
  skip_on_cran()
  p <- .spec_in_step(rl_study()$planner)
  e <- .toc_entries(p)
  p <- .spec_set_toc(p, c(e, list(`T-9` = list(id = "T-9", kind = "table"))))
  for (f in list(function(id) copy_output(p, "14.1.2", id), function(id) rename_output(p, "14.1.2", id))) {
    e <- expect_error(f("t-9"), "The TOC plans 't-9' as 'T-9'", fixed = TRUE)
    expect_match(.error_text(e, function(x) tr(x, "ja")), "[\u3040-\u30ff]")
    expect_true("T-9" %in% f("T-9")$outputs$output_id)
  }
})

test_that("a report set renamed or removed is so in the reports the TOC plans too", {
  skip_on_cran()
  p <- rl_planned(sets = c("Topline", "Final"))
  p <- set_batch(p, "Topline", "14.1.2")
  planned <- function(q) unlist(.toc_entries(q)[["14.1.3.1"]]$sets)
  expect_identical(planned(p), c("Topline", "Final"))
  expect_error(rename_batch(p, "Topline", "Final"), "exists already")
  q <- rename_batch(p, "Topline", "First")
  expect_identical(planned(q), c("First", "Final"))
  expect_identical(batch_sets(q), list(First = "14.1.2"))
  expect_identical(planned(remove_batch(p, "Topline")), "Final")
  rl_holds(q, "sets")
})

test_that("an order that leaves reports out keeps them, at the end in their old order", {
  skip_on_cran()
  p <- .spec_in_step(rl_study()$planner)
  ids <- p$outputs$output_id
  q <- .set_list_order(p, ids[3:2])
  expect_identical(q$outputs$output_id, ids[c(3L, 2L, seq_along(ids)[-(2:3)])])
  expect_setequal(rl_ids(q), rl_ids(p))
})
