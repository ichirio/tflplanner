# `when:` on a template's cards and rows (impl plan 18.2): the card says its
# condition; an item left out is shown with why, never hidden

test_that("a condition and a reason are said in the app's language (a switch as on / off)", {
  expect_identical(.when_label("risk_table", TRUE), "only when risk_table is on")
  expect_identical(.when_label("risk_table", FALSE), "only when risk_table is off")
  expect_identical(.when_label("mode", "b"), "only when mode is b")
  expect_identical(.when_label("mode", list(c("b", "c"))), "only when mode is one of b, c")
  expect_identical(.when_not_placed("risk_table", FALSE), "not placed: risk_table is off")
  expect_identical(.when_not_placed("mode", "a"), "not placed: mode is a")
  expect_identical(.when_not_placed("mode", NULL), "not placed: mode has no value")
  ja <- function(x) tr(x, "ja")
  expect_identical(.when_label("risk_table", TRUE, ja),
                   "risk_table \u304c\u30aa\u30f3\u306e\u3068\u304d\u3060\u3051")
  expect_identical(.when_not_placed("risk_table", FALSE, ja),
                   "\u7f6e\u3044\u3066\u3044\u307e\u305b\u3093\uff08risk_table \u304c \u30aa\u30d5\uff09")
})

test_that("the template card lists its conditional items; one left out says why", {
  d <- data.frame(kind = c("card", "card"), id = NA_character_, position = 1:2,
                  fn = c("plan_total", "add_risktable"), reason = c("total is true", "risk_table is false"),
                  param = c("total", "risk_table"), placed = c(TRUE, FALSE), stringsAsFactors = FALSE)
  d$expect <- list(TRUE, TRUE)
  d$value <- list(TRUE, FALSE)
  h <- as.character(.tpl_conditions_ui(d))
  expect_match(h, "plan_total()", fixed = TRUE)
  expect_match(h, "only when total is on", fixed = TRUE)
  expect_match(h, "add_risktable()", fixed = TRUE)
  expect_match(h, "not placed: risk_table is off", fixed = TRUE)
  # (only the one left out says so)
  expect_identical(lengths(regmatches(h, gregexpr("not placed", h, fixed = TRUE))), 1L)
  expect_null(.tpl_conditions_ui(NULL))
})

test_that("a report's own card shows its when: as a badge", {
  h <- as.character(builder_card("c1", "plan_total", when = "{total}"))
  expect_match(h, "rp-badge-when", fixed = TRUE)
  expect_match(h, "only when total is on", fixed = TRUE)
  expect_match(h, "This card is placed only when the condition holds.", fixed = TRUE)
  h2 <- as.character(builder_card("c1", "plan_total", when = list(mode = c("b", "c"))))
  expect_match(h2, "only when mode is one of b, c", fixed = TRUE)
  expect_false(grepl("rp-badge-when", as.character(builder_card("c1", "plan_total")), fixed = TRUE))
  # (a card's mark, sent again after an edit, leaves the when: badge in its
  # head: the page takes away the other badges only)
  expect_match(.builder_cards_js, ".rp-badge:not(.rp-badge-when), .rp-revert", fixed = TRUE)
})

test_that("an edit of a card keeps its when:", {
  it <- tflspec::tfl_item("plan_total", list(position = "last"))
  it[["when"]] <- "{total}"
  new <- tflspec::tfl_item("plan_total", list(position = "first"))
  out <- .content_put(list(it), "plan_total", 1L, new)
  expect_identical(out[[1L]]$args$position, "first")
  expect_identical(out[[1L]][["when"]], "{total}")
  # (one that says its own keeps it; taking the card away takes it)
  new[["when"]] <- list(total = TRUE)
  expect_identical(.content_put(list(it), "plan_total", 1L, new)[[1L]][["when"]], list(total = TRUE))
  expect_length(.content_put(list(it), "plan_total", 1L, NULL), 0L)
})

test_that("a template report's card left out by its param is in the template card's list (t_hierarchy, total)", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  nm <- "tflspec_v1/t_hierarchy"
  invisible(tryCatch(tfl_copy_templates(s$path, nm), error = function(e) NULL))
  p <- s$planner
  o <- tflspec::tfl_output("T-W-1", "table", label = "T-W-1",
                           template = list(name = nm, args = list(population = "SAF", from = "ADAE", by = "TRT01A",
                                                         hierarchy = c("AEBODSYS", "AEDECOD"),
                                                         total = FALSE)))
  p <- .spec_add_output(p, o, label = "T-W-1")
  r <- .tpl_resolved(p, "T-W-1")
  expect_false(is.null(r))
  expect_false(is.null(attr(r, "conditions")))
  d <- .tpl_conditions(p, "T-W-1", "content")
  expect_true("plan_total" %in% d$fn)
  i <- match("plan_total", d$fn)
  expect_false(d$placed[i])
  h <- as.character(.tpl_conditions_ui(d))
  expect_match(h, "not placed: total is off", fixed = TRUE)
  # (with its template and step: the param by its heading, the card by its
  # title, the step the param is in)
  h <- as.character(.tpl_conditions_ui(d, template = nm, part = "content"))
  head <- .tpl_arg_heading(.tpl_params(nm)[["total"]], identity)
  expect_match(h, paste0("not placed: ", head, " is off"), fixed = TRUE)
  expect_match(h, sprintf(">%s</span>", .label_text(.verb_meaning("plan_total"), "en")), fixed = TRUE)
  expect_match(h, "(plan_total())</code>", fixed = TRUE)
  sec <- .tpl_arg_section(nm, "total")
  if (!identical(sec, "content")) {
    o_on <- d
    o_on$placed[i] <- TRUE
    expect_match(as.character(.tpl_conditions_ui(o_on, template = nm, part = "content")),
                 sprintf("is on (%s)", .step_labels[[sec]]), fixed = TRUE)
  }
  # (the program has no total: the card is not placed)
  expect_false("plan_total" %in% vapply(r$content, function(it) it$fn, ""))
  # with total on: placed, the condition still said
  o2 <- p$spec$outputs[["T-W-1"]]
  o2$template$args$total <- TRUE
  p <- .spec_set_output(p, "T-W-1", o2)
  d2 <- .tpl_conditions(p, "T-W-1", "content")
  expect_true(d2$placed[match("plan_total", d2$fn)])
  # (total's own line; the risk difference cards stay out, risk_diff off)
  expect_false(grepl("not placed: total", as.character(.tpl_conditions_ui(d2)), fixed = TRUE))
})

test_that("a condition on a name the template makes says the arguments it stands on, never the name", {
  skip_if_not_installed("tflspec")
  tp <- "tflspec_v1/t_hierarchy"
  # (hierarchy_rd_on: {if: "{ref_group}"} -- the argument is said, not the made name)
  expect_identical(.when_args("hierarchy_rd_on", tp), list(kind = "derived", args = "ref_group"))
  expect_identical(.when_args("total", tp), list(kind = "arg", args = "total"))
  nm <- .when_not_placed("hierarchy_rd_on", NULL, template = tp)
  expect_match(nm, "ref_group", fixed = TRUE)
  expect_false(grepl("hierarchy_rd_on", nm, fixed = TRUE))
  ja <- .when_not_placed("hierarchy_rd_on", NULL, function(x) tr(x, "ja"), template = tp)
  expect_false(grepl("hierarchy_rd_on", ja, fixed = TRUE))
  expect_match(ja, "ref_group", fixed = TRUE)
  expect_false(grepl("hierarchy_rd_on", .when_label("hierarchy_rd_on", TRUE, template = tp), fixed = TRUE))
  # a name that cannot be followed: said without a name
  expect_identical(.when_not_placed("no_such_name", NULL, template = tp), "not placed on its condition")
})

test_that("no condition of any series template holds a name that is not an argument", {
  skip_if_not_installed("tflspec")
  tpls <- paste0("tflspec_v1/", sub("[.]yml$", "", list.files(file.path(tflspec::tfl_series_dir("tflspec_v1"), "templates"))))
  whens <- function(x) {
    if (!is.list(x)) return(character())
    own <- x[["when"]]
    own <- if (is.character(own)) sub("^\\{(.*)\\}$", "\\1", own) else if (is.list(own)) names(own)
    c(own, unlist(lapply(x, whens), use.names = FALSE))
  }
  n <- 0L
  for (tp in tpls) {
    def <- tryCatch(tflspec:::.tpl_def(tp, NULL), error = function(e) NULL)
    if (!is.list(def)) next
    args <- names(.tpl_params(tp))
    for (p in unique(whens(def[c("content", "data", "analysis")]))) {
      txt <- c(.when_label(p, TRUE, template = tp), .when_not_placed(p, NULL, template = tp), .when_not_placed(p, FALSE, template = tp),
               .when_label(p, TRUE, function(x) tr(x, "ja"), template = tp), .when_not_placed(p, NULL, function(x) tr(x, "ja"), template = tp))
      if (!p %in% args) {
        expect_false(any(grepl(p, txt, fixed = TRUE)), info = paste(tp, p))
      }
      # every name in a bracket (a heading's "(name)") is an argument
      br <- unlist(regmatches(txt, gregexpr("(?<=\\()[a-z][a-z0-9_]*(?=\\))", txt, perl = TRUE)))
      expect_true(all(br %in% args), info = paste(tp, p, paste(setdiff(br, args), collapse = ",")))
      n <- n + 1L
    }
  }
  expect_gt(n, 20L)
})
