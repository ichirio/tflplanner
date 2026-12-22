# tfl_ai_diff(): what an answer changes, item by item.

ai_diff_toc <- function(...) {
  tfl_ai_parse(c("```yaml", "tflspec_ai: {task: toc, version: 1}", "toc:", ...,
                 "```"), "toc")
}

test_that("toc rows: added, changed field by field, removed, same", {
  cur <- data.frame(output_id = c("T-1", "T-2", "T-3"),
                    title = c("Demographics", "Disposition", "AEs"),
                    population = c("Safety", "Safety ", NA))
  new <- ai_diff_toc(
    "- {output_id: T-1, title: Demographics, population: Safety}",
    "- {output_id: T-2, title: Subject Disposition, population: All Subjects}",
    "- {output_id: T-4, title: Labs}"
  )
  d <- tfl_ai_diff(cur, new)
  expect_identical(d$status, c("same", "changed", "changed", "added", "removed"))
  expect_identical(d$key, c("T-1", "T-2", "T-2", "T-4", "T-3"))
  expect_identical(d$field[2:3], c("title", "population"))
  expect_identical(d$was[2:3], c("Disposition", "Safety"))
  expect_identical(d$now[2:3], c("Subject Disposition", "All Subjects"))
  expect_identical(unique(d$part), "toc")
  # an answer against an answer, and against nothing
  expect_identical(tfl_ai_diff(new, new)$status, rep("same", 3L))
  expect_identical(tfl_ai_diff(NULL, new)$status, rep("added", 3L))
})

test_that("normalized text: blanks and spaces are not changes", {
  cur <- data.frame(output_id = "T-1", title = " A ", footnote = "")
  new <- data.frame(output_id = "T-1", title = "A", footnote = NA)
  expect_identical(tfl_ai_diff(cur, new, "toc")$status, "same")
})

# a figure's template report
ai_diff_fig <- function(args = list(population = "ITT", by = "TRT01P"), data = list(), content = list()) {
  tflspec::tfl_output("F-1", kind = "figure",
                      template = list(name = "tflspec_v1/f_km", args = args),
                      data = data, content = content)
}

test_that("a figure: its template's arguments, its data rows by id, its items by function", {
  item <- function(fn, ...) tflspec::tfl_item(fn, list(...))
  cur <- ai_diff_fig(data = list(list(id = "adsl_sub", from = "ADSL", population = "ITT"),
                                 list(id = "adtte_sub", from = "ADTTE")),
                     content = list(item("geom_hline", yintercept = 0.5),
                                    item("annotate", geom = "text", label = "a"),
                                    item("labs", caption = "x")))
  new <- cur
  new$template$args$by <- "TRT01A"                     # changed
  new$template$args$time_unit <- "months"              # added argument
  new$data <- cur$data[c(2, 1)]                        # adsl_sub moved
  new$content <- list(cur$content[[1]],
                      item("geom_vline", xintercept = 12),       # inserted
                      item("annotate", geom = "text", label = "b"))  # changed
  # labs removed
  d <- tfl_ai_diff(cur, new, "figure")
  st <- function(part, key) d$status[d$part == part & d$key == key]
  t <- d[d$part == "template", ]
  expect_identical(t$field, c("by", "time_unit"))
  expect_identical(t$was, c("TRT01P", NA_character_))
  expect_identical(t$now, c("TRT01A", "months"))
  expect_identical(st("data", "adtte_sub"), "same")
  expect_identical(st("data", "adsl_sub"), "moved")
  expect_identical(st("content", "geom_hline"), "same")
  expect_identical(st("content", "geom_vline"), "added")
  expect_identical(st("content", "annotate"), "changed")
  expect_identical(d$was[d$part == "content" & d$key == "annotate"], "a")
  expect_identical(st("content", "labs"), "removed")
})

test_that("an inserted item of a function already there leaves the old one same", {
  item <- function(fn, ...) tflspec::tfl_item(fn, list(...))
  cur <- ai_diff_fig(content = list(item("labs", caption = "x"), item("geom_hline", yintercept = 0.5)))
  new <- cur
  new$content <- list(cur$content[[1]], item("geom_hline", yintercept = 0.25), cur$content[[2]])
  d <- tfl_ai_diff(cur, new, "figure")
  expect_identical(d$status[d$part == "content"], c("same", "added", "same"))
  expect_identical(d$key[d$part == "content"], c("labs", "geom_hline", "geom_hline#2"))
})

test_that("a figure from nothing is all added; a parsed answer works", {
  a <- tfl_ai_parse(readLines(test_path("fixtures", "ai", "figure-yaml.md")), "figure")
  d <- tfl_ai_diff(NULL, a)
  # (the name and each argument beside it, each a row)
  expect_true(all(d$status[d$part == "template"] == "changed"))
  expect_true(all(c("name", "param", "by") %in% d$field[d$part == "template"]))
  expect_identical(d$now[d$part == "template" & d$field == "name"], "tflspec_v1/f_km")
  expect_true(all(tfl_ai_diff(a$report, a)$status == "same"))
})

test_that("tfl_ai_diff() checks its arguments", {
  expect_error(tfl_ai_diff(NULL, list()), "give the `task`")
  expect_error(tfl_ai_diff(list(), ai_diff_fig(), "figure"), "tfl_output")
  expect_error(tfl_ai_diff(data.frame(x = 1), NULL, "toc"), "output_id")
})
