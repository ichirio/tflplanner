# A template argument's suggestion (R/srv_add_report.R, tpl_widget()): a
# placeholder and the top of the choices, never a filled-in value -- in the
# builder's cards, where the arguments are put after Add (spec 2-4-1).
# Fictional data: Example Pharma's study.

# t_summary's parameters with the defaults of `args` taken away
mock_no_default <- function(args, tpl = "tflspec_v1/t_summary", env = parent.frame()) {
  orig <- .tpl_params
  testthat::local_mocked_bindings(.tpl_params = function(name) {
    p <- orig(name)
    if (identical(name, tpl)) for (a in args) p[[a]]$default <- NULL
    p
  }, .env = env)
}

ui_study <- function(id) {
  s <- new_study(id)
  dir.create(file.path(s$path, "data/adam"), recursive = TRUE, showWarnings = FALSE)
  d <- data.frame(USUBJID = paste0("EX-", 1:4), AGE = c(40, 52, 61, 33), SEX = c("F", "M", "F", "M"),
                  RACE = c("WHITE", "ASIAN", "WHITE", "BLACK"), WEIGHTBL = c(60, 80, 72, 90),
                  stringsAsFactors = FALSE)
  saveRDS(d, file.path(s$path, "data/adam/adsl.rds"))
  s
}

# a template report added, then open in the builder (its cards drawn, their
# fields' observers bound)
open_tpl <- function(session, output, kind = "table", tpl = "tflspec_v1/t_summary", id = "T-D") {
  ins <- list(add = 1, modal_type = kind, modal_how = "template", modal_id = id, modal_desc = "x")
  ins[[paste0("modal_tpl_", kind)]] <- tpl
  do.call(session$setInputs, ins)
  suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
  session$setInputs(target = id, nav = "make", step = "data", content_nav = "content")
  invisible(cards_html(output))
}
open_demog <- function(session, output) open_tpl(session, output)
# the builder's template cards as one string
cards_html <- function(output) {
  paste(vapply(c("tpl_card_data", "tpl_card_ard", "tpl_card", "tpl_card_lf", "tpl_card_page"), function(o) {
    paste(tryCatch(suppressWarnings(suppressMessages(as.character(output[[o]]$html))),
                   error = function(e) ""), collapse = "")
  }, ""), collapse = "")
}

# the <select> and its options (the script after it) of an argument in the builder's cards
field_html <- function(output, arg) {
  h <- cards_html(output)
  m <- regexpr(sprintf("<select [^>]*id=\"tpl_tflspec_v1_t_summary__%s\".*?</script>", arg), h)
  regmatches(h, m)
}

test_that("no default: an empty field, the suggestion as placeholder, 'Add all' first (multi-pick)", {
  skip_on_cran()
  local_home()
  ui_study("U1")
  mock_no_default(c("continuous", "categorical"))
  shiny::testServer(server_for("U1"), {
    open_demog(session, output)
    f <- field_html(output, "continuous")
    expect_length(f, 1L)
    expect_match(f, "multiple", fixed = TRUE)
    expect_false(grepl("selected", f, fixed = TRUE))
    # (the top group: Add all, before the data's columns)
    expect_match(f, "Add all suggested (AGE, WEIGHTBL)", fixed = TRUE)
    expect_lt(regexpr("Add all suggested", f, fixed = TRUE), regexpr(">USUBJID<", f, fixed = TRUE))
    expect_match(f, "<optgroup label=\"Suggested\"", fixed = TRUE)
    h <- cards_html(output)
    expect_match(h, "Suggested: AGE, WEIGHTBL", fixed = TRUE)
    expect_match(h, "Suggested: SEX, RACE", fixed = TRUE)
    expect_match(h, "onItemAdd", fixed = TRUE)
  })
})

test_that("'Add all' picked: the field's values are the suggested ones, in order; others kept", {
  skip_on_cran()
  local_home()
  ui_study("U2")
  mock_no_default(c("continuous", "categorical"))
  shiny::testServer(server_for("U2"), {
    open_demog(session, output)
    session$setInputs(tpl_tflspec_v1_t_summary__population = "SAF", tpl_tflspec_v1_t_summary__continuous = .tpl_suggest_all, tpl_tflspec_v1_t_summary__categorical = "SEX",
                      tpl_tflspec_v1_t_summary__by = "TRT01A")
    tp <- .tpl_of(session$userData$rv$p, "T-D")
    expect_identical(tp$args$continuous, c("AGE", "WEIGHTBL"))
    expect_identical(tp$args$categorical, "SEX")
  })
  expect_identical(.tpl_suggest_expand(c("RACE", .tpl_suggest_all, "SEX"), c("SEX", "AGE")),
                   c("RACE", "SEX", "AGE"))
  expect_identical(.tpl_suggest_expand(c("A", "B"), "C"), c("A", "B"))
})

test_that("nothing picked: nothing written (the placeholder is not a value)", {
  skip_on_cran()
  local_home()
  ui_study("U3")
  mock_no_default(c("continuous"))
  shiny::testServer(server_for("U3"), {
    open_demog(session, output)
    session$setInputs(tpl_tflspec_v1_t_summary__population = "SAF", tpl_tflspec_v1_t_summary__by = "TRT01A", tpl_tflspec_v1_t_summary__continuous = character(0))
    tp <- .tpl_of(session$userData$rv$p, "T-D")
    expect_null(tp$args$continuous)
  })
})

test_that("a param with a default: the same field as before, no suggestion", {
  skip_on_cran()
  local_home()
  ui_study("U4")
  # (variable sets are no template defaults any more (canon 1.12): given one here)
  orig <- .tpl_params
  testthat::local_mocked_bindings(.tpl_params = function(name) {
    p <- orig(name)
    if (identical(name, "tflspec_v1/t_summary")) {
      p$continuous$default <- "AGE"
      p$categorical$default <- "SEX"
    }
    p
  })
  shiny::testServer(server_for("U4"), {
    open_demog(session, output)
    h <- cards_html(output)
    expect_false(grepl("Add all suggested", h, fixed = TRUE))
    expect_false(grepl("Suggested", h, fixed = TRUE))
  })
})

test_that("a template or argument not in the table: no extra item", {
  skip_on_cran()
  local_home()
  ui_study("U5")
  shiny::testServer(server_for("U5"), {
    open_tpl(session, output, "listing", "tflspec_v1/l_records", "L-1")
    expect_false(grepl("Suggested", cards_html(output), fixed = TRUE))
  })
})

test_that(".tpl_suggest_select: a single pick lists the suggested values as the first group, no Add all", {
  tt <- function(x) x
  h <- as.character(.tpl_suggest_select("f", "F", c("", "AEBODSYS", "AEDECOD", "X"), "AEDECOD", FALSE,
                                        list(), tt))
  expect_match(h, "<optgroup label=\"Suggested\">", fixed = TRUE)
  expect_match(h, "placeholder\":\"Suggested: AEDECOD", fixed = TRUE)
  expect_false(grepl("Add all", h, fixed = TRUE))
  expect_false(grepl("onItemAdd", h, fixed = TRUE))
  # (the blank first, the suggestion not again below it)
  expect_lt(regexpr("value=\"\"", h, fixed = TRUE), regexpr("optgroup", h, fixed = TRUE))
  expect_length(gregexpr("value=\"AEDECOD\"", h, fixed = TRUE)[[1L]], 1L)
  # (Esc closes the list only; the list is no wider than the field)
  expect_match(h, "stopPropagation", fixed = TRUE)
  expect_match(h, "max-width", fixed = TRUE)
  # (a suggested value keeps the label its choice has)
  h <- as.character(.tpl_suggest_select("p", "P", c(" " = "", "FAS - Full" = "FAS", "SAF - Safety" = "SAF"),
                                        "FAS", FALSE, list(), tt))
  expect_match(h, "<option value=\"FAS\">FAS - Full</option>", fixed = TRUE)
})

test_that(".tpl_suggest_select: a multi-pick lists each suggested value, once, with Add all above them", {
  tt <- function(x) x
  s <- paste0("V", 1:8)
  h <- as.character(.tpl_suggest_select("g", "G", c("OTHER", s), s, TRUE, list(), tt))
  expect_match(h, "Add all suggested (V1, V2, V3, …)", fixed = TRUE)
  expect_lt(regexpr("Add all", h, fixed = TRUE), regexpr("value=\"V1\"", h, fixed = TRUE))
  expect_length(gregexpr("value=\"V1\"", h, fixed = TRUE)[[1L]], 1L)
  expect_lt(regexpr("value=\"V8\"", h, fixed = TRUE), regexpr("value=\"OTHER\"", h, fixed = TRUE))
  # (the swap and the upkeep of the item: selectize's options, not page script)
  for (k in c("onItemAdd", "onItemRemove", "addItem", "removeOption", "stopPropagation", "max-width")) {
    expect_match(h, k, fixed = TRUE)
  }
  # (a search never finds it; taking it away is not closing the list)
  expect_match(h, "getScoreFunction", fixed = TRUE)
  expect_match(h, "if (value === '__tpl_suggest_all__') return;", fixed = TRUE)
  # (one suggested value: no Add all)
  h1 <- as.character(.tpl_suggest_select("g", "G", c("OTHER", s), "V2", TRUE, list(), tt))
  expect_false(grepl("<option value=\"__tpl_suggest_all__\"", h1, fixed = TRUE))
  expect_match(h1, "value=\"V2\"", fixed = TRUE)
})
