# The study tab: Title, Short title, the read-only Study ID (#386); no veil
# while a field is edited (#51).

test_that("a study keeps a short title in study.yml and says it in the setup", {
  skip_on_cran()
  withr::local_options(list(tflplanner.home = withr::local_tempdir()))
  root <- withr::local_tempdir()
  s <- new_study("SI-1", title = "A long, formal title of the study",
                    short_title = "Short one", root = root)
  expect_identical(s$meta$short_title, "Short one")
  expect_identical(open_study("SI-1")$meta$short_title, "Short one")
  expect_identical(list_studies()$short_title, "Short one")
  txt <- readLines(file.path(s$path, "programs", "study_setup.R"))
  expect_true(any(grepl("^study_short_title +<- \"Short one\"$", txt)))
  # none: NA, as the other fields
  t2 <- new_study("SI-2", root = root)
  expect_true(is.na(t2$meta$short_title))
})

test_that("a new study's company tokens are spec/options.yml's; study.yml says only its own (canon 12-01)", {
  skip_on_cran()
  withr::local_options(list(tflplanner.home = withr::local_tempdir()))
  root <- withr::local_tempdir()
  s <- new_study("SI-3", title = "A title", root = root)
  opt <- yaml::read_yaml(file.path(s$path, "spec", "options.yml"))
  # (the built-in standards' tokens, the series' over their built-in
  # default ones: tflplanner 1-2-2, 6-3-1; tflspec SR0341)
  co <- .builtin_standards()$default_tokens
  ser <- yaml::read_yaml(file.path(tflspec::tfl_series_dir(test_series), "options.yml"))$tokens
  co$value[co$name %in% names(ser)] <- unlist(ser[co$name[co$name %in% names(ser)]])
  expect_identical(unlist(opt$tokens)[co$name], stats::setNames(co$value, co$name))
  expect_identical(opt$tokens[names(ser)], ser)
  st <- yaml::read_yaml(file.path(s$path, "study.yml"))
  expect_false(any(co$name %in% names(st$tokens)))
  # the study tab shows them as the study's values
  expect_identical(study_token(s$planner, co$name[1]), co$value[1])
  # one the study changes is its own: study.yml; the company's stays
  s$planner <- set_study_token(s$planner, co$name[1], "Acme Pharma")
  # (a copy of a study field, as a study made before kept: dropped)
  s$planner <- set_study_token(s$planner, "STUDY_ID", "SI-3")
  s <- suppressMessages(save_study(s))
  st <- yaml::read_yaml(file.path(s$path, "study.yml"))
  expect_identical(st$tokens[[co$name[1]]], "Acme Pharma")
  expect_false(any(.study_field_tokens() %in% names(st$tokens)))
  opt2 <- yaml::read_yaml(file.path(s$path, "spec", "options.yml"))
  expect_identical(opt2$tokens, opt$tokens)
})

test_that("a study made before, with a study field's copy in study.yml's tokens, opens, saves and runs", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  f <- file.path(s$path, "study.yml")
  lines <- readLines(f, encoding = "UTF-8")
  at <- which(lines == "tokens:")
  .write_lf(append(lines, "  STUDY_ID: OLD-1", after = at), f)
  s <- suppressMessages(open_study(s$meta$study_id))
  s <- suppressMessages(save_study(s))
  expect_false(any(.study_field_tokens() %in% names(yaml::read_yaml(f)$tokens)))
  r <- suppressMessages(run_batch(s, only = "T-14-1-1"))
  expect_true(all(r$status %in% "OK"))
})

test_that("editing a field or Save does not put up the busy veil", {
  js <- .updating_js
  expect_match(js, "textarea, select", fixed = TRUE)
  expect_match(js, "#save", fixed = TRUE)
  expect_match(js, "if (e.target && e.target.closest && e.target.closest(quiet)) return;",
               fixed = TRUE)
})

test_that("an update with no input in it is not sent", {
  # (shiny 1.14 queues a send for every input set: a form drawn again sent
  # one empty update -- a round trip and a server flush -- an input)
  js <- .updating_js
  expect_match(js, "if (values && typeof values === 'object' && !Object.keys(values).length) return;",
               fixed = TRUE)
  expect_match(js, "return send.call(this, values);", fixed = TRUE)
  expect_match(js, "if (app.rpNoEmpty) return;", fixed = TRUE)
  # (only for the shiny versions with the fault: none other is touched)
  expect_match(js, "if (!/^1[.]1[1-6][.]/.test(v)) return;", fixed = TRUE)
})

test_that("the session's start veils the page till the server has been idle a second", {
  # (8-7-7: nothing to click before the first screen is drawn; the background
  # poll, busy a moment every few seconds, does not hold the veil)
  js <- .updating_js
  expect_match(js, "h.add('rp-starting');", fixed = TRUE)
  expect_match(js, "done = setTimeout(function() { h.remove('rp-starting'); }, 1000);", fixed = TRUE)
  expect_match(js, "$(document).on('shiny:busy', function() { clearTimeout(done); });", fixed = TRUE)
  expect_match(js, "shiny:disconnected', function() { clearTimeout(done); h.remove('rp-starting'); }",
               fixed = TRUE)
  html <- as.character(app_ui())
  expect_match(html, "html.rp-starting body::after { visibility: visible;", fixed = TRUE)
  expect_match(html, "html.rp-starting body::before { visibility: visible; }", fixed = TRUE)
})

test_that("a study being opened keeps the veil and the mark till its list has its rows", {
  # (the server is idle for a moment between its first answer and the list)
  js <- .updating_js
  expect_match(js, "addCustomMessageHandler('rp-opening', function(x) { h.add('rp-opening'); })", fixed = TRUE)
  expect_match(js, "$(document).on('draw.dt', '#outputs'", fixed = TRUE)
  expect_match(js, "$(document).on('shiny:disconnected', opened);", fixed = TRUE)
  html <- as.character(app_ui())
  expect_match(html, "html.rp-opening body::after { visibility: visible;", fixed = TRUE)
  expect_match(html, "html.rp-opening body::before { visibility: visible; }", fixed = TRUE)
})

test_that("the study's fields and their tokens are tflspec's list", {
  f <- tflspec::tfl_study_fields()
  expect_identical(.study_fields(), f$key[f$type == "text"])
  expect_true(all(c("study_id", "title", "short_title", "compound", "phase",
                    "description") %in% .study_fields()))
  expect_identical(.study_field_tokens(), f$token_name[f$token])
  expect_identical(.study_field_token("title"), "STUDY_TITLE")
  expect_identical(.study_field_token("study_id"), "STUDY_ID")
  # a field that makes no token: no chip on the study tab
  expect_null(.study_field_token("created"))
  expect_identical(with_token("Created", NULL), "Created")
})

test_that("a study made before loses its copies of the study's fields on save", {
  # (a planner with its object: the study's tokens are the object's)
  x <- .spec_ensure(new_planner(), list(study_id = "OLD-7"))
  x <- set_study_token(x, "COMPANY", "Acme")
  x <- set_study_token(x, "STUDY_ID", "OLD-7")
  x <- set_study_token(x, "STUDY_TITLE", "An old title")
  x <- add_output(x, "T-1", type = "table")
  x <- set_sheet_rows(x, "tokens", "T-1", data.frame(name = "OUTPUT_TITLE", value = "Its title"))
  y <- .study_field_tokens_out(x)
  # (tflspec makes them from study.yml; a study row of the same name stops)
  expect_identical(study_token(y, "STUDY_ID"), NA_character_)
  expect_identical(study_token(y, "STUDY_TITLE"), NA_character_)
  expect_identical(study_token(y, "COMPANY"), "Acme")
  expect_identical(sheet_rows(y, "tokens", "T-1")$value, "Its title")
  # none to drop: as it was
  expect_identical(.study_field_tokens_out(y), y)
})

