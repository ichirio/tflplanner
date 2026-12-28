# An edit of one report's own rows bridges that report alone (#1203 G1):
# the reports it changed, and the spec the same as the whole study's bridge.

test_that("the reports a view differs by: a report's own rows, else none", {
  skip_on_cran()
  local_home()
  p <- add_output(add_output(new_planner(), "T-A", type = "table"), "T-B", type = "table")
  s <- suppressMessages(new_study("CUT1", planner = p))
  p <- .spec_ensure(s$planner)
  q <- set_page_cell(p, "page", "paper_size", "T-A", "a4")
  expect_identical(.body_changed_reports(.planner_body(q), p$spec$base), "T-A")
  # (nothing changed: none)
  expect_null(.body_changed_reports(p$spec$base, p$spec$base))
  # (the study's own rows changed too: none, the whole study is bridged)
  b <- .planner_body(q)
  b$study[1L] <- paste0(b$study[1L], "x")
  expect_null(.body_changed_reports(b, p$spec$base))
  # the report bridged alone reads as the whole study's bridge has it
  cut <- .code_spec(q)
  whole <- .spec_sync(q, q$spec$meta)$spec
  expect_identical(cut$outputs[["T-A"]]$page, whole$outputs[["T-A"]]$page)
  expect_identical(cut$outputs[["T-B"]]$page, whole$outputs[["T-B"]]$page)
})

test_that("a report's description edited: its TOC entry is the edit's, bridged alone (#1203 G1 review)", {
  skip_on_cran()
  local_home()
  home <- getOption("tflplanner.home")
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  p <- suppressMessages(sample_study_copy(home))$planner
  id <- p$outputs$output_id[1L]
  p$outputs$description[1L] <- "An edited description"
  expect_identical(.body_changed_reports(.planner_body(p), p$spec$base), id)
  toc <- function(s) Filter(function(e) identical(e$id, id), s$study$toc$outputs)
  expect_identical(toc(.code_spec(p)), toc(.spec_sync(p, p$spec$meta)$spec))
  # (a whole sync after it is a whole one: the cut not taken from the cache)
  q <- .spec_sync(p, p$spec$meta)
  expect_true(any(grepl("An edited description", unlist(q$spec$text), fixed = TRUE)))
})

test_that("the page form's spec: the edited report bridged alone, the same as the whole study's (#1203 G1)", {
  skip_on_cran()
  local_home()
  home <- getOption("tflplanner.home")
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  p0 <- .spec_ensure(suppressMessages(sample_study_copy(home))$planner)
  id <- p0$outputs$output_id[1L]
  renamed <- p0
  renamed$outputs$description[1L] <- "An edited description"
  for (p in list(renamed, set_page_cell(p0, "page", "paper_size", id, "a4"))) {
    asked <- list()
    real <- .spec_bridge
    now <- with_mocked_bindings(
      .spec_now(p),
      .spec_bridge = function(..., only = NULL) {
        asked[[length(asked) + 1L]] <<- only %||% "the whole study"
        real(..., only = only)
      })
    # (the view's and the base's, the report alone)
    expect_identical(unique(unlist(asked)), id)
    whole <- .spec_sync(p, p$spec$meta)$spec
    expect_identical(now$outputs, whole$outputs)
    expect_identical(now$study, whole$study)
    expect_identical(now$text, whole$text)
  }
  # (other fields asked for, or a report added: the whole study, as before)
  expect_null(.spec_ahead_reports(p0))
  more <- add_output(p0, "T-NEW-1", type = "table")
  expect_true("T-NEW-1" %in% names(.spec_now(more)$outputs))
})

test_that("a report gone, or the reports in another order: the study's list differs, bridged whole (#1203 G3 review)", {
  skip_on_cran()
  local_home()
  p <- add_output(add_output(new_planner(), "T-A", type = "table"), "T-B", type = "table")
  s <- suppressMessages(new_study("CUT2", planner = p))
  p <- .spec_ensure(s$planner)
  expect_null(.spec_ahead_reports(remove_output(p, "T-A")))
  q <- set_page_cell(p, "page", "paper_size", "T-A", "a4")
  q$outputs <- q$outputs[2:1, , drop = FALSE]
  rownames(q$outputs) <- NULL
  expect_null(.spec_ahead_reports(q))
  toc <- function(p) vapply(.spec_now(p)$study$toc$outputs, function(e) e$id, "")
  expect_identical(toc(q), c("T-B", "T-A"))
  expect_identical(toc(remove_output(p, "T-A")), "T-B")
})
