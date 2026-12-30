# A save that stops says that nothing was saved, and where it stopped

test_that("a refused save names the report and the field as the screen calls it", {
  skip_on_cran()
  home <- local_home()
  suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  s <- suppressMessages(save_study(s, home = home))
  # (value labels that are no map, as a field once wrote them)
  args <- list(continuous = "AGE", value_labels = list(SEX = "Woman"))
  bad <- tflspec::tfl_output("T-VL", "table", template = list(name = "tflspec_v1/t_dm_baseline", args = args))
  notes <- list()
  local_mocked_bindings(showNotification = function(ui, ...) notes[[length(notes) + 1L]] <<- as.character(ui),
                        .package = "shiny")
  spec <- list.files(file.path(s$path, "spec"), recursive = TRUE, full.names = TRUE)
  before <- tools::md5sum(spec)
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    rv$p <- .spec_add_output(rv$p, bad)
    notes <<- list()
    session$setInputs(save = 1)
    expect_true(session$userData$dirty())
  })
  said <- paste(unlist(notes), collapse = " ")
  expect_match(said, "Nothing was saved. Report T-VL, ", fixed = TRUE)
  expect_match(said, "(value_labels):", fixed = TRUE)
  expect_match(said, "SEX", fixed = TRUE)
  expect_identical(tools::md5sum(spec), before)
  # an error of no report's: that nothing was saved, and the error
  p <- s$planner
  e <- simpleError("Could not write x.")
  expect_identical(.save_refused_text(e, p, p), "Nothing was saved. Could not write x.")
  expect_null(.save_refused_at("Could not write x.", p, p))
})

test_that("what is wrong with an argument's value is said in the screen's language, without the template and the argument again", {
  ja <- function(x) tr(x, "ja")
  tp <- "tflspec_v1/t_dm_baseline"
  who <- "tfl_template_resolve()"
  # tflspec's checks (R/tpl_resolve.R), each: argument, message, words of the Japanese
  said <- list(
    c("total", paste0(who, ": ", tp, "'s total is yes or no (true or false); the report gives \"x\". Write `total: yes` or `total: no`."), "`total: yes`"),
    c("digits", paste0(who, ": ", tp, "'s digits is a number; the report gives \"x\". Write a number, `digits: 5`."), "`digits: 5`"),
    c("by", paste0(who, ": ", tp, "'s by is one value (column); the report gives 2."), "2"),
    c("kind", paste0(who, ": ", tp, "'s kind is one of a, b; the report gives \"x\"."), "a, b"),
    c("rows", paste0(who, ": ", tp, "'s rows (row 2): id is needed, the row's id."), "2"),
    c("rows", paste0(who, ": ", tp, "'s rows (row A): how is one of a, b; the report gives \"x\"."), "a, b"),
    c("value_labels", paste0("template ", tp, ": value_labels: SEX is a map ({code: text})."), "SEX"))
  for (s in said) {
    x <- .arg_error_view(s[2L], s[1L], ja)
    expect_type(x, "character")
    expect_match(x, "[\u3040-\u30ff]", info = s[2L])
    expect_match(x, s[3L], fixed = TRUE)
    expect_false(grepl("the report| is |t_dm_baseline", x), info = s[2L])
    # in English: the message's own words
    en <- .arg_error_view(s[2L], s[1L])
    expect_true(endsWith(s[2L], en), info = en)
  }
  expect_null(.arg_error_view("Could not write x.", "by", ja))
})

test_that("tflspec still says an argument's errors in the forms the app knows", {
  study <- structure(list(settings = list()), class = "tfl_study_spec")
  tried <- function(name, args, arg) {
    e <- tryCatch(tflspec::tfl_template_resolve(tflspec::tfl_output("F-1", "figure", template = list(name = name, args = args)),
                                                study = study),
                  error = conditionMessage)
    expect_type(e, "character")
    expect_false(is.null(.arg_error_view(e, arg)), info = paste(e, collapse = " "))
  }
  km <- list(population = "FAS", param = "OS", by = "TRT01A")
  tried("tflspec_v1/f_km", c(km, list(y_type = "nonsense")), "y_type")
  tried("tflspec_v1/f_km", c(km, list(risktable = "maybe")), "risktable")
  tried("tflspec_v1/f_km", c(km, list(x_max = "far")), "x_max")
  tried("tflspec_v1/f_km", utils::modifyList(km, list(param = list("OS", "PFS"))), "param")
})

test_that("a report whose program cannot be written is held back and named; the rest is saved, and it is still there to change", {
  skip_on_cran()
  home <- local_home()
  suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  s <- suppressMessages(save_study(s, home = home))
  args <- list(continuous = "AGE", value_labels = list(SEX = "Woman"))
  bad <- tflspec::tfl_output("T-VL", "table", template = list(name = "tflspec_v1/t_dm_baseline", args = args))
  notes <- list()
  local_mocked_bindings(showNotification = function(ui, ...) notes[[length(notes) + 1L]] <<- as.character(ui),
                        .package = "shiny")
  shiny::testServer(server_for("SAMPLE-01"), {
    session$flushReact()
    rv <- session$userData$rv
    o <- .spec_now(rv$p)$outputs[["F-14-2-3"]]
    o$note <- "Another report's change"
    rv$p <- .spec_add_output(.spec_set_output(rv$p, "F-14-2-3", o), bad)
    notes <<- list()
    session$setInputs(save = 1)
    expect_true(session$userData$dirty())
    expect_true("T-VL" %in% rv$p$outputs$output_id)
    expect_false("T-VL" %in% rv$saved$outputs$output_id)
    # (put right: saved too)
    good <- tflspec::tfl_output("T-VL", "table", template = list(name = "tflspec_v1/t_dm_baseline", args = args["continuous"]))
    rv$p <- .spec_set_output(rv$p, "T-VL", good)
    now <- open_study("SAMPLE-01", home = home)$planner
    expect_identical(now$spec$outputs[["F-14-2-3"]]$note, "Another report's change")
    expect_false("T-VL" %in% now$outputs$output_id)
    session$setInputs(save = 2)
    expect_false(session$userData$dirty())
  })
  expect_match(paste(unlist(notes), collapse = " "), "Report T-VL was not saved, the rest was", fixed = TRUE)
  expect_true("T-VL" %in% open_study("SAMPLE-01", home = home)$planner$outputs$output_id)
})
