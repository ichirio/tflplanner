# The arguments of a table's and a listing's template in groups: an analysis
# at a time, a function of the content at a time (spec tflplanner 3-1-2-4)

# a definition as tflspec gives it, small: two analyses, one of them made
# only when asked for, and content of three functions
groups_def <- function() {
  prm <- function(step, ...) list(step = step, ...)
  list(
    params = list(
      by = prm("analysis"), vars = prm("analysis"), ref = prm("analysis"), level = prm("analysis"),
      alone = prm("analysis"), rows = prm("analysis", columns = list(id = NULL, where = NULL)),
      cell = prm("content"), both = prm("content"), last = prm("content"), order = prm("content")),
    derive = list(level_text = list(value = "conf = {level}"),
                  row_items = list(each = "{rows}", value = "{where} & {ref}")),
    analysis = list(
      list(id = "MAIN", label = "Subjects per group", by = "{by}", variables = "{vars}"),
      list(id = "ROWS", items = "{row_items}", by = "{by}"),
      list(id = "DIFF", when = "{ref}", label = "Risk difference between two groups",
           by = "{by}", vars = "{vars}", ref = "{ref}", args = "{level_text}")),
    content = list(
      list(plan_cells = list(categorical = "{cell}", na = "{both}")),
      list(plan_cells = list(RATE = "{cell}"), id = "cells_rate"),
      list(own_layout = list(text = "{both}", stop = "{last}")),
      list(plan_sort = list(by = "{order}"), when = "{order}")))
}

test_that("an argument stands with the one thing it shapes, or with the common ones", {
  g <- .tpl_arg_groups(groups_def())
  # (of two analyses always there; by the way of a derived value)
  expect_identical(g[["by"]], "common")
  expect_identical(g[["level"]], "analysis:DIFF")
  expect_identical(g[["rows"]], "analysis:ROWS")
  # (with the analysis always there, not the one made only when asked for)
  expect_identical(g[["vars"]], "analysis:MAIN")
  expect_identical(g[["ref"]], "analysis:ROWS")
  # (nothing of its own step reads it)
  expect_identical(g[["alone"]], "common")
  # content: the items of one function are one group
  expect_identical(g[["cell"]], "content:plan_cells")
  expect_identical(g[["both"]], "common")
  expect_identical(g[["last"]], "content:own_layout")
  expect_identical(g[["order"]], "content:plan_sort")
  # shared by one always there and two made only when asked for: common
  d <- groups_def()
  d$analysis[[4L]] <- list(id = "RATIO", when = "{ref}", vars = "{vars}")
  g <- .tpl_arg_groups(d)
  expect_identical(g[["vars"]], "common")
  # (by two made only when asked for: common too)
  d$analysis[[4L]] <- list(id = "RATIO", when = "{ref}", args = "{level_text}")
  g <- .tpl_arg_groups(d)
  expect_identical(g[["vars"]], "analysis:MAIN")
  expect_identical(g[["level"]], "common")
})

test_that("a definition that makes nothing (a page only) has common arguments only", {
  d <- list(params = list(size = list(step = "page"), by = list(step = "analysis")), page = list(rtf_page = list()))
  expect_identical(nrow(.tpl_objects(d)), 0L)
  expect_identical(unname(.tpl_arg_groups(d)), c("common", "common"))
})

test_that("the groups in order: the common ones first, then as the definition has them; the words of their headings", {
  d <- groups_def()
  g <- .tpl_arg_groups(d)
  o <- .tpl_objects(d)
  a <- .tpl_group_list(g, o, names(d$params)[1:6])
  expect_identical(vapply(a, `[[`, "", "key"), c("common", "analysis:MAIN", "analysis:ROWS", "analysis:DIFF"))
  expect_identical(a[[1L]]$args, c("by", "alone"))
  # (an analysis without a label: its ID)
  expect_identical(vapply(a, `[[`, "", "title"),
                   c("Common", "Subjects per group", "ROWS", "Risk difference between two groups"))
  expect_identical(vapply(a[-1L], `[[`, "", "id"), c("MAIN", "ROWS", "DIFF"))
  k <- .tpl_group_list(g, o, names(d$params)[7:10], "ja")
  # (a function the app has no word for: its name)
  expect_identical(vapply(k[-1L], `[[`, "", "title"),
                   c(tr("Cells", "ja"), "own_layout", tr("Order of the rows", "ja")))
  expect_false(identical(tr("Cells", "ja"), "Cells"))
})

test_that("every analysis of the shipped tables and listings has a label", {
  for (t in .i18n_table_templates("tflspec_v1")) {
    ob <- .tpl_objects(.tflspec_fn(".tpl_def")(t, NULL))
    # (a sample that only adds to an analysis of the one it extends)
    ob <- ob[ob$step == "analysis" & !grepl("/sample_", t), , drop = FALSE]
    expect_identical(ob$id[is.na(ob$label)], character(), info = t)
  }
})

test_that("a group shows its key arguments, the others folded with their count; one without is a closed line", {
  g <- list(list(key = "analysis:A", args = c("x", "y"), title = "Rate", id = "A"),
            list(key = "analysis:B", args = c("z", "w"), title = "Test", id = "B"))
  h <- as.character(shiny::tagList(.tpl_groups_ui(
    g, up = "x", row = function(a, upper) shiny::span(paste0("field-", a)), lang = "en")))
  expect_match(h, "(?s)Rate.*[(]A[)].*field-x.*More settings [(]1[)].*field-y.*Test", perl = TRUE)
  b <- sub("(?s).*(<details[^>]*data-group=\"analysis:B\".*)", "\\1", h, perl = TRUE)
  expect_match(b, "(?s)<summary.*Test.*[(]B[)].*>[(]2[)]<.*</summary>.*field-z.*field-w", perl = TRUE)
  expect_false(grepl("^<details[^>]* open", b))
  # (opened before: open when it is drawn again)
  h <- as.character(shiny::tagList(.tpl_groups_ui(
    g, up = "x", row = function(a, upper) shiny::span(a), open = function(k) k == "tpl_open_analysis_B")))
  expect_match(h, "<details[^>]*data-group=\"analysis:B\"[^>]* open")
})

# A study whose copy holds a series of the company's own, with one report of it
own_series_study <- function(home) {
  st <- file.path(home, "STUDY-OWN")
  dir <- file.path(tflspec::.study_series_root(st), "own_series")
  dir.create(file.path(dir, "templates"), recursive = TRUE)
  writeLines(c("spec_version: 3", "study_id: STUDY-OWN"), file.path(st, "study.yml"))
  writeLines(c("name: page_standard", "label: Page", "page:", "  rtf_page: {orientation: landscape}"),
             file.path(dir, "templates", "page_standard.yml"))
  writeLines(c("name: own_series", "label: Templates of one's own", "released: 2026-12-24", "fixes: []", "values: {}"),
             file.path(dir, "series.yml"))
  arg <- function(name, step, tier, type = "string", required = FALSE) {
    sprintf("  %s: {type: %s, input: text, %s, step: %s, tier: %s, description: The %s.}", name, type,
            if (required) "required: true" else "default: ~", step, tier, name)
  }
  writeLines(c(
    "name: t_own", "label: Own", "params:",
    arg("arm", "analysis", "required", "list<column>", TRUE), arg("items", "analysis", "required", "list<column>", TRUE),
    arg("values", "analysis", "usual", "list<column>"), arg("cell", "content", "key"),
    "data:", "  - {id: adsl, from: ADSL}",
    "analysis:",
    "  - {id: OURS, label: Our own counts, method: categorical, data: adsl, by: [\"{arm}\"], variables: \"{items}\"}",
    "  - {id: NUM, method: continuous, data: adsl, by: [\"{arm}\"], variables: \"{values}\"}",
    "content:",
    "  - table_plan: {cols: \"{arm}\", rows: {group: variable}}",
    "  - plan_cells: {categorical: \"{cell}\"}"),
    file.path(dir, "templates", "t_own.yml"))
  id <- "own_series/t_own"
  dir.create(file.path(st, "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
  writeLines(c("spec_version: 3", "id: T-OWN", "kind: table", "label: Own", "template:", paste("  name:", id),
               "  arm: TRT01A", "  items: RACE"), file.path(st, "spec", "outputs", "T-OWN.yml"))
  list(path = st, series = dir, id = id)
}

test_that("a company's own template: its analyses and its names, on the card; a figure has no group", {
  skip_on_cran()
  home <- local_home()
  own <- own_series_study(home)
  st <- own$path
  dir <- own$series
  id <- own$id
  s <- suppressWarnings(suppressMessages(open_study(st, home = home)))
  g <- .tpl_groups_of(id, s$path, c("arm", "items", "values"))
  expect_identical(lapply(g, `[[`, "args"), list("arm", "items", "values"))
  expect_identical(vapply(g, `[[`, "", "title"), c("Common", "Our own counts", "NUM"))
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    session$setInputs(target = "T-OWN", nav = "make", step = "ard", content_nav = "content")
    h <- paste(as.character(output$tpl_card_ard$html), collapse = "")
    at <- vapply(c("common", "analysis:OURS", "analysis:NUM"), function(k) {
      as.integer(regexpr(sprintf('data-group="%s"', k), h, fixed = TRUE))
    }, 1L)
    expect_true(all(at > 0L) && !is.unsorted(at))
    expect_match(h, "Our own counts", fixed = TRUE)
  }))
  # the groups are kept with the definition: a changed one is read again
  f <- file.path(dir, "templates", "t_own.yml")
  writeLines(sub("Our own counts", "Counts of ours", readLines(f)), f)
  expect_identical(.tpl_groups_of(id, s$path, c("arm", "items"))[[2L]]$title, "Counts of ours")
})

test_that("a part of the study's series that does not read closes no session: the card is drawn", {
  skip_on_cran()
  home <- local_home()
  own <- own_series_study(home)
  writeLines("statistics: [unclosed", file.path(own$series, "ard_statistics.yml"))
  s <- suppressWarnings(suppressMessages(open_study(own$path, home = home)))
  suppressWarnings(suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    session$setInputs(target = "T-OWN", nav = "make", step = "ard", content_nav = "content")
    expect_match(paste(as.character(output$tpl_card_ard$html), collapse = ""), "Our own counts", fixed = TRUE)
    expect_false(session$isClosed())
  })))
})

test_that("a figure's content stays as it is", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(
    "F-GRP", "figure", label = "KM", template = list(name = "tflspec_v1/f_km", args = list(param = "OS"))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "KM", population = "SAF")
  s <- suppressWarnings(suppressMessages(save_study(s, home = home)))
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    session$setInputs(target = "F-GRP", nav = "make", step = "content", content_nav = "content")
    h <- paste(as.character(output$tpl_card_fig$html), collapse = "")
    expect_match(h, "rp-tpl-arg-row", fixed = TRUE)
    expect_false(grepl("data-group", h, fixed = TRUE))
  }))
})
