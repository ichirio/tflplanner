# A template report with a required argument empty that tflspec finds
# (t_summary: `continuous` or `categorical`, #752): its error is said in the
# app's language, naming the arguments by their card headings and the step
# they are filled in; its ARD code is not run while the error stands (no
# second note, "The ARD code ... did not run"); filled in, it runs.

skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

# the notes shown (text, type, id) and the reports whose ARD code ran
watch_toasts <- function(env = parent.frame()) {
  seen <- new.env()
  seen$notes <- list()
  seen$fetched <- character()
  local_mocked_bindings(
    showNotification = function(ui, ..., id = NULL, type = "default") {
      seen$notes[[length(seen$notes) + 1L]] <- list(
        text = gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", paste(as.character(ui), collapse = " "))),
        type = type, id = id %||% NA_character_)
      invisible("id")
    },
    showModal = function(ui, session = NULL) invisible(),
    removeModal = function(session = NULL) invisible(),
    .package = "shiny", .env = env)
  local_mocked_bindings(
    fetch_ard = function(study, output_id, ...) {
      seen$fetched <- c(seen$fetched, output_id)
      stop("(the ARD code ran)", call. = FALSE)
    },
    .env = env)
  seen
}
toast_texts <- function(seen) trimws(vapply(seen$notes, function(n) n$text, ""))
toast_ids <- function(seen) vapply(seen$notes, function(n) n$id, "")

# a new t_summary report with no variables, in the sample study (not run), on
# its content step
add_demog_no_vars <- function(session) {
  session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_tpl_table = "tflspec_v1/t_summary",
                    modal_id = "99-1", modal_desc = "Demography", modal_section = "Sec A",
                    mtpl_tflspec_v1_t_summary__population = "SAF", mtpl_tflspec_v1_t_summary__by = "TRT01A")
  session$setInputs(add_ok = 1)
  session$setInputs(target = "T-99-1", nav = "make", step = "content", content_nav = "content")
}

toast_study <- function(lang, env = parent.frame()) {
  home <- local_home(env)
  .set_config("language", lang)
  suppressMessages(create_sample_study(run = FALSE, home = home, study_id = "TOAST"))
  "TOAST"
}


ja_want <- paste0("連続変数（continuous）か ",
                  "カテゴリ変数（categorical）を 2 analysis ",
                  "で入れてください。")
en_want <- "Fill in Continuous variables (continuous) or Categorical variables (categorical) in 2 analysis."

test_that("the text names the arguments by their card headings and the step; English and Japanese", {
  local_home()
  ja <- function(x) tr(x, "ja")
  expect_identical(.tpl_args_missing_text("tflspec_v1/t_summary", c("continuous", "categorical"), any = TRUE), en_want)
  expect_identical(.tpl_args_missing_text("tflspec_v1/t_summary", c("continuous", "categorical"), any = TRUE, t = ja),
                   ja_want)
  # (each needed: "and"; the report's population a template hides: step 1)
  expect_identical(.tpl_args_missing_text("tflspec_v1/t_summary", c("population", "by")),
                   paste("Fill in Analysis set (population) and Variable that splits the columns (by)",
                         "in 1 data, 2 analysis."))
  # (the heading is the card's)
  prm <- .tpl_params("tflspec_v1/t_summary")
  expect_identical(.tpl_arg_heading(prm$continuous, ja), "連続変数（continuous）")
  # tflspec's condition, read as data; another error keeps its own message
  e <- structure(class = c("tflspec_template_args_missing", "error", "condition"),
                 list(message = "template t_summary: give ...", call = NULL, template = "tflspec_v1/t_summary",
                      args = c("continuous", "categorical"), any = TRUE))
  expect_identical(.error_text(e), en_want)
  expect_identical(.error_note_id(e), "tpl_args_missing")
  expect_identical(.error_text(simpleError("No file x")), "No file x")
  expect_null(.error_note_id(simpleError("No file x")))
  # where the preview waits: the rule as the text above, the card's own by name
  rule <- list(template = "tflspec_v1/t_summary", args = c("continuous", "categorical"), any = TRUE)
  expect_identical(.tpl_missing_say(structure(rule$args, rule = rule)), en_want)
  expect_identical(.tpl_missing_say("population"),
                   "Required arguments are empty: population. The preview waits for them.")
})

test_that("ja: the save's error names the arguments in Japanese; the ARD code is not run, no second note", {
  id <- toast_study("ja")
  seen <- watch_toasts()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    add_demog_no_vars(session)
    expect_true("T-99-1" %in% names(rv$p$spec$outputs))
    # the new report's first preview waits: its ARD code is not run
    expect_identical(seen$fetched, character())
    expect_false(any(grepl("ARD", toast_texts(seen), fixed = TRUE)))
    seen$notes <- list()
    # (the save's R warning, tflspec's: the report's sheets kept as they are)
    suppressWarnings(session$setInputs(save = 1))
    hit <- grepl(ja_want, toast_texts(seen), fixed = TRUE)
    expect_identical(sum(hit), 1L)
    expect_false(any(grepl("give `continuous`", toast_texts(seen), fixed = TRUE)))
    expect_identical(toast_ids(seen)[hit], "tpl_args_missing")
    # Update preview: the same note (its id), nothing else; the ARD code not run
    seen$notes <- list()
    session$setInputs(ard_preview = 1)
    expect_identical(seen$fetched, character())
    expect_length(seen$notes, 1L)
    expect_match(toast_texts(seen), ja_want, fixed = TRUE)
    expect_identical(toast_ids(seen), "tpl_args_missing")
  })
})

test_that("en: a clear English text; once a variable is filled in, the ARD code runs as before", {
  id <- toast_study("en")
  seen <- watch_toasts()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    add_demog_no_vars(session)
    expect_identical(seen$fetched, character())
    seen$notes <- list()
    session$setInputs(ard_preview = 1)
    expect_identical(seen$fetched, character())
    expect_length(seen$notes, 1L)
    expect_match(toast_texts(seen), en_want, fixed = TRUE)
    # filled in: the gate opens, and Update preview runs the report's ARD code
    session$setInputs(tpl_tflspec_v1_t_summary__continuous = "AGE")
    expect_identical(.tpl_of(rv$p, "T-99-1")$args$continuous, "AGE")
    expect_length(.tpl_missing_report(rv$p, "T-99-1"), 0L)
    seen$notes <- list()
    session$setInputs(ard_preview = 2)
    expect_true("T-99-1" %in% seen$fetched)
    expect_false(any(grepl("Fill in", toast_texts(seen), fixed = TRUE)))
  })
})

test_that("a set on a report with no subject-level row: tflspec's stop said in the app's language, nothing written (tflspec#1156)", {
  id <- toast_study("ja")
  path <- open_study(id)$path
  # (a study's own template whose data has no subject-level row, and a report of it)
  writeLines(c("name: t_ae_records", "label: AE records (no subject-level row)",
               "extends: [page_standard, style_table]",
               "data:", "  - {id: rec_ae, from: ADAE}",
               "analysis:", "  - {id: AE, method: categorical, data: rec_ae, by: [TRT01A], variables: [AEDECOD]}",
               "content:", "  - table_plan: {cols: TRT01A}"),
             file.path(path, "spec", "series", "tflspec_v1", "templates", "t_ae_records.yml"))
  f <- file.path(path, "spec", "outputs", "T-NS.yml")
  writeLines(c("spec_version: 3", "id: T-NS", "kind: table", "label: AE records",
               "template:", "  name: tflspec_v1/t_ae_records"), f)
  toc <- file.path(path, "spec", "toc.yml")
  y <- yaml::read_yaml(toc)
  y$outputs <- c(y$outputs, list(list(id = "T-NS", kind = "table", label = "AE records")))
  yaml::write_yaml(y, toc)
  before <- readLines(f)
  seen <- watch_toasts()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    o <- rv$p$spec$outputs[["T-NS"]]
    expect_false(is.null(o))
    session$setInputs(target = "T-NS", nav = "make", step = "data")
    seen$notes <- list()
    suppressMessages(session$setInputs(ard_report_pop_pick_by = list(report = "T-NS", value = "SAF")))
    errs <- Filter(function(n) identical(n$type, "error"), seen$notes)
    expect_length(errs, 1L)
    expect_match(errs[[1L]]$text, "T-NS には", fixed = TRUE)
    expect_match(errs[[1L]]$text, "SAF", fixed = TRUE)
    # nothing written: the report as it was, no set
    expect_identical(rv$p$spec$outputs[["T-NS"]], o)
    expect_true(is.na(.o_population(rv$p$spec$outputs[["T-NS"]])))
  })
  expect_identical(readLines(f), before)
  # (English)
  e <- structure(class = c("tflspec_no_subject_row", "error", "condition"),
                 list(message = "x", call = NULL, output_id = "T-NS", population = "SAF"))
  expect_match(.error_text(e), "^T-NS has no subject-level row .*Add a subject-level row to its data")
})
