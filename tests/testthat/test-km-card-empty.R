# f_km's card: the summary table's statistics emptied again, and the
# number-at-risk table switched off and on, in a report that writes only
# what it says and in one that writes every argument.  Fictional data.
skip_on_cran()
skip_if_quick()  # slow: starts the app (helper.R)

test_that("SR0162 summary_stats emptied on the card: the file, the card opened again and the program have no table; risktable off and on", {
  home <- local_home()
  # (no page here to say that a card is drawn: a value put back is an edit)
  withr::local_options(tflplanner.tpl_stale_window = 0)
  s <- suppressMessages(sample_study_copy(home))
  args <- list(name = "tflspec_v1/f_km", population = "SAF", param = "TTSKIN", by = "TRT01A",
               ref_group = "Control", summary_stats = c("n", "hr_ci"))
  for (full in c("F-98-1", "F-98-2")) {
    o <- .new_template_output(full, "figure", args, s$planner$spec$study, label = "KM curves",
                              params = if (full == "F-98-2") "full" else "minimal")
    s$planner <- .spec_add_template(s$planner, o, label = "KM curves")
  }
  s <- suppressWarnings(suppressMessages(save_study(s, home = home)))
  file <- function(id) yaml::read_yaml(file.path(s$path, "spec", "outputs", paste0(id, ".yml")))$template
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    has <- function(id, fn) any(grepl(paste0(fn, "("), program_code(rv$p, id), fixed = TRUE))
    n <- 0L
    cards <- function() paste(vapply(c("tpl_card_data", "tpl_card_ard", "tpl_card", "tpl_card_fig"), function(o)
      paste(as.character(suppressWarnings(output[[o]]$html)), collapse = ""), ""), collapse = "")
    save <- function() {
      n <<- n + 1L
      suppressWarnings(session$setInputs(save = n))
    }
    for (id in c("F-98-1", "F-98-2")) {
      expect_true(has(id, "tfl_km_summary"), info = id)
      # the field emptied
      tpl_fill(session, output, id, list(summary_stats = ""))
      save()
      expect_length(file(id)$summary_stats, 0L)
      expect_false(has(id, "tfl_km_summary"), info = id)
      expect_true(has(id, "add_risktable"), info = id)
      tpl_fill(session, output, id, list(risktable = FALSE))
      save()
      expect_false(file(id)$risktable, info = id)
      expect_false(has(id, "add_risktable"), info = id)
      tpl_fill(session, output, id, list(risktable = TRUE))
      save()
      expect_false(isFALSE(file(id)$risktable), info = id)
      expect_true(has(id, "add_risktable"), info = id)
      # opened again: the field is empty, nothing to check
      tpl_reopen(session, id)
      session$setInputs(nav = "make", step = "content", content_nav = "content")
      h <- cards()
      field <- regmatches(h, regexpr("(?s)<select [^>]*id=\"tpl_tflspec_v1_f_km__summary_stats\".*?</select>", h, perl = TRUE))
      expect_match(field, "value=\"hr_ci\"", fixed = TRUE)
      expect_no_match(field, "selected", fixed = TRUE)
      expect_length(.tpl_missing_report(rv$p, id), 0L)
    }
  }))
  # (a report with every argument written says the empty list; it reads back)
  expect_true(any(grepl("summary_stats: []", readLines(file.path(s$path, "spec", "outputs", "F-98-2.yml")), fixed = TRUE)))
  o <- suppressMessages(open_study(s$meta$study_id, home = home))
  expect_identical(o$spec$status, "same")
  expect_null(o$spec$problems)
})
