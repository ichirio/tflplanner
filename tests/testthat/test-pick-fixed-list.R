# A template argument that is a list of fixed words (input: pick, choices:
# fixed: f_km's summary_stats, risktable_stats) is the multi-select of the
# card, not a text box of YAML; the words in the order picked (#1415)

test_that("a list of fixed words is the multi-select, its words the ones offered; one word stays the single select", {
  skip_on_cran()
  prm <- .tpl_params("tflspec_v1/f_km")
  words <- list(summary_stats = c("n", "events", "median", "median_ci", "hr", "hr_ci", "pvalue"),
                risktable_stats = c("n.risk", "cum.event", "cum.censor", "n.event", "n.censor"))
  for (a in names(words)) {
    expect_identical(.tpl_type(prm[[a]]), "choices", info = a)
    expect_identical(as.character(prm[[a]]$choices), words[[a]], info = a)
    # the order picked is the order written; nothing picked is no value
    v <- rev(words[[a]])[1:2]
    expect_identical(.tpl_field_arg(v, "choices", prm[[a]], NULL, echo = FALSE), v)
    expect_identical(.tpl_set_arg(list(), prm[[a]], v)[[a]], v)
    expect_null(.tpl_field_arg(character(), "choices", prm[[a]], v, echo = FALSE))
  }
  expect_identical(.tpl_type(prm$y_type), "choice")
})

test_that("on the card: the order picked is the file's; a word the template does not know stays in the field and the file, and the check says it", {
  skip_on_cran()
  skip_if_quick()  # slow: starts the app (helper.R)
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  f <- file.path(s$path, "spec", "outputs", "F-14-2-3.yml")
  x <- readLines(f)
  # (a report written before: `mean` is no word of summary_stats)
  writeLines(append(x, "  summary_stats: [n, mean, median]", after = grep("^  y_label:", x)), f)
  stats <- function() unlist(yaml::read_yaml(f)$template$summary_stats)
  s <- suppressMessages(open_study(s$meta$study_id, home = home))
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    session$setInputs(target = "F-14-2-3", nav = "make", step = "content", content_nav = "content")
    h <- paste(vapply(c("tpl_card", "tpl_card_fig", "tpl_card_data", "tpl_card_ard"), function(o)
      paste(as.character(suppressWarnings(output[[o]]$html)), collapse = ""), ""), collapse = "")
    field <- regmatches(h, regexpr("(?s)<select [^>]*id=\"tpl_tflspec_v1_f_km__summary_stats\".*?</select>", h, perl = TRUE))
    expect_match(field, "value=\"mean\" selected", fixed = TRUE)
    # the field says what it was drawn with: no edit
    session$setInputs(tpl_tflspec_v1_f_km__summary_stats = c("n", "mean", "median"))
    expect_identical(as.character(unlist(.tpl_of(rv$p, "F-14-2-3")$args$summary_stats)), c("n", "mean", "median"))
    # another argument edited and saved: the word is still there
    session$setInputs(tpl_tflspec_v1_f_km__risktable_stats = c("cum.event", "n.risk"))
    suppressWarnings(session$setInputs(save = 1L))
    expect_identical(stats(), c("n", "mean", "median"))
    expect_identical(unlist(yaml::read_yaml(f)$template$risktable_stats), c("cum.event", "n.risk"))
  }))
  # the check says it, by the argument and the word (tflspec's message; one
  # that does not name them says the card's list)
  chk <- suppressMessages(suppressWarnings(tflspec::tfl_check_spec(s$path, output_id = "F-14-2-3", adam = FALSE)))
  chk <- chk[chk$level %in% "error", , drop = FALSE]
  expect_identical(nrow(chk), 1L)
  expect_match(chk$message, "n, events, median, median_ci, hr, hr_ci, pvalue", fixed = TRUE)
  if ("list_words" %in% names(attributes(tflspec::tfl_resolve_output(tflspec::tfl_read_output(f), tflspec::tfl_read_study_spec(s$path))))) {
    expect_match(chk$message, "summary_stats is one of .*gives \"mean\"")
  }
  # ... and so the app's Check lists it, where tflspec has its findings
  skip_if_not("tfl_check_findings" %in% getNamespaceExports("tflspec"), "tfl_check_findings() is not in this tflspec")
  r <- suppressMessages(suppressWarnings(getExportedValue("tflspec", "tfl_check_findings")(s$path, output_id = "F-14-2-3")))
  expect_identical(r$message[r$level %in% "error"], chk$message)
})
