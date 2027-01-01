# AI drafts (#431): the adapters over tflspec's AI requests and the
# agent's SPEC drafts (ai/spec/outputs), and the tab's steps 2 to 4.
# Step 1 is in test-ai-draft-step1.R; requests added to a study, its review
# and run settings and its instruction files in test-ai-draft-added.R.

# (slow: a study is prepared with tflspec -- run on CI and locally with
# NOT_CRAN=true, not in CRAN's check)
skip_on_cran()
skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)
skip_if_not_installed("haven")
# (the study is prepared here, before the first test: helper-ai-draft-study.R)
invisible(ai_prepared)

# a draft whose ai: block leaves a place to confirm (as tflspec's own test
# of the agent's route writes it)
ai_draft_confirm <- function(path, id) {
  f <- file.path(path, "ai", "spec", "outputs", paste0(id, ".yml"))
  if (!file.exists(f)) ai_draft(path, id)
  o <- tflspec::tfl_read_output(f)
  o$ai$confirm <- list(list(where = "content", item = "plan_cells",
                            why = "the shell shows n (%) but not its denominator"))
  tflspec::tfl_write_output(o, f)
  invisible(f)
}

# a draft with no `page:`, as the agent writes it (the AI never writes the
# page, tflspec#1082): the study's copy of tflspec_v1's standard page prints
# the report's label, title and population, and titles of its own would
# print them twice, a WARNING of the check (tflspec#518)
ai_draft_no_page <- function(path, id) {
  f <- file.path(path, "ai", "spec", "outputs", paste0(id, ".yml"))
  o <- tflspec::tfl_read_output(f)
  o$page <- NULL
  tflspec::tfl_write_output(o, f)
  invisible(f)
}

test_that("the requests: one row each, in the order written, the reports from tflspec's record", {
  local_home()
  path <- ai_study(register = FALSE)
  r <- .ai_requests(path)
  expect_identical(r$request, c("demographics-1", "efficacy-1", "ae-1", "figure-1"))
  expect_identical(r$family, c("demographics", "efficacy", "ae", "figure"))
  expect_identical(r$outputs, c("T-14-1-1", "T-14-2-1", "T-14-3-1, T-14-3-5", "F-14-2-2"))
  expect_identical(r$n, c(1L, 1L, 2L, 1L))
  expect_identical(r$file, paste0("ai/requests/", r$request, ".md"))
  txt <- .ai_request_text(path, "ae-1")
  expect_identical(r$chars[r$request == "ae-1"], nchar(sub("\n$", "", txt)))
  expect_match(txt, "T-14-3-1", fixed = TRUE)
  # (no draft yet; no answers file, no instructions file)
  expect_identical(r$drafts, c(0L, 0L, 0L, 0L))
  expect_true(all(is.na(r$draft_time)))
  expect_false(any(c("answer", "answer_time") %in% names(r)))
  expect_false(file.exists(file.path(path, "ai", "requests", "00-instructions.md")))
  # no requests: no rows
  expect_identical(nrow(.ai_requests(tempfile())), 0L)
})

test_that("a request's drafts: how many of its reports have one, and the newest's time", {
  local_home()
  path <- ai_study(register = FALSE)
  none <- .ai_request_drafts(path, "T-14-3-1, T-14-3-5")
  expect_identical(none$n, 0L)
  expect_identical(none$of, 2L)
  expect_true(is.na(none$time))
  ai_draft(path, "T-14-3-1")
  one <- .ai_request_drafts(path, "T-14-3-1, T-14-3-5")
  expect_identical(one$n, 1L)
  expect_s3_class(one$time, "POSIXct")
  expect_false(is.na(one$time))
  ai_draft(path, "T-14-3-5")
  expect_identical(.ai_request_drafts(path, "T-14-3-1, T-14-3-5")$n, 2L)
  expect_identical(.ai_request_drafts(path, "")$of, 0L)
  r <- .ai_requests(path)
  expect_identical(r$drafts, c(0L, 0L, 2L, 0L))
  expect_s3_class(r$draft_time, "POSIXct")
  expect_false(is.na(r$draft_time[r$request == "ae-1"]))
  expect_true(is.na(r$draft_time[r$request == "efficacy-1"]))
})

test_that("a text file not in UTF-8 (Shift-JIS) is an error that says how to save it", {
  local_home()
  path <- ai_study(register = FALSE)
  f <- file.path(path, "ai", "note.md")
  sjis <- iconv("解析対象", "UTF-8", "CP932", toRaw = TRUE)[[1L]]
  writeBin(c(charToRaw("label: "), sjis, charToRaw("\n")), f)
  expect_error(.aitab_read_text(f), class = "tflplanner_ai_encoding")
  expect_error(.aitab_read_text(f), "not UTF-8")
  # a mark at the start (Notepad's UTF-8) is read without it, CR LF as LF
  writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("a\r\nb")), f)
  expect_identical(.aitab_read_text(f), "a\nb")
})

test_that("the check's levels: OK, WARNING, ERROR, no draft", {
  expect_identical(.ai_check_level(c("ok", "warning", "error", "no answer")),
                   c("OK", "WARNING", "ERROR", "no draft"))
  expect_true(is.na(.ai_check_level("other")))
  expect_identical(.ai_check_level(character()), character())
})

test_that("the drafts checked: tflspec's list (reports, next_steps, assumptions), what is to confirm", {
  local_home()
  path <- ai_study(register = FALSE)
  ai_draft(path, "T-14-1-1")
  # a draft with a problem: its fix request written
  d <- file.path(path, "ai", "spec", "outputs")
  a <- readLines(file.path(ai_example, "drafts", "T-14-3-1.yml"), encoding = "UTF-8")
  writeLines(sub("table_plan:", "table_plann:", a), file.path(d, "T-14-3-1.yml"))
  co <- .ai_collect(path)
  expect_s3_class(co, "tfl_ai_collected")
  expect_true(all(c("reports", "next_steps", "assumptions", "time", "confirm") %in% names(co)))
  expect_true(is.data.frame(co$confirm))
  expect_true(all(c("output_id", "where", "item", "why", "file") %in% names(co$confirm)))
  r <- co$reports
  expect_true(all(c("request", "output_id", "status", "problems", "first", "file",
                    "repair", "problems_text") %in% names(r)))
  # (a row a report: ae-1's two)
  expect_identical(r$request, c("demographics-1", "efficacy-1", "ae-1", "ae-1", "figure-1"))
  # (the shipped first draft checks clean: OK -- the level is the check's
  # raised over the collect's, one for every screen)
  s1 <- r$status[1L]
  expect_identical(s1, "ok")
  expect_identical(r$status, c(s1, "no answer", "error", "error", "no answer"))
  l1 <- .ai_check_level(s1)
  expect_identical(.ai_check_level(r$status), c(l1, "no draft", "ERROR", "ERROR", "no draft"))
  # (an ERROR or WARNING row always says its first problem)
  expect_false(any(.ai_blank(r$first[r$status %in% c("error", "warning")])))
  expect_identical(r$file, c("ai/spec/outputs/T-14-1-1.yml", NA, NA, NA, NA))
  expect_identical(r$repair, c(NA, NA, "ai/repairs/ae-1.md", "ai/repairs/ae-1.md", NA))
  expect_match(.ai_request_text(path, "ae-1", "repair"), "table_plan", fixed = TRUE)
  expect_identical(names(co$next_steps), unique(r$request))
  expect_match(co$next_steps[["ae-1"]], "agent's chat", fixed = TRUE)
  expect_true(all(c("output_id", "where", "item", "assumption") %in% names(co$assumptions)))
  expect_true("T-14-1-1" %in% co$assumptions$output_id)
  # (no answers folder)
  expect_false(dir.exists(file.path(path, "ai", "answers")))
  # a request's status: its worst report's
  expect_identical(.ai_request_status(c("ae-1", "efficacy-1", "x"), r), c("error", "no answer", NA))
  expect_identical(.ai_status_label(c("demographics-1", "ae-1", "efficacy-1"), r),
                   c(paste(l1, 1), "ERROR 2", "no draft"))
  # (the app's words for the levels: the same as step 3's table)
  ja <- c(OK = "OK", ERROR = "ERROR", `no draft` = "下書きなし")
  expect_identical(.ai_status_label(c("ae-1", "efficacy-1"), r, function(x) unname(ja[x])),
                   c("ERROR 2", "下書きなし"))
  n <- .ai_counts(.ai_requests(path), co)
  expect_identical(n$drafts, 2L)
  expect_null(n$answers)
  # (the reports': ok 1, not known 0, no answer 2, error 2)
  expect_identical(unname(n$status), c(as.integer(s1 == "ok"), as.integer(s1 == "warning"), 0L, 2L, 2L))
})

test_that("the status line counts each report once: a conventions request lists reports of other requests (#1203 G14)", {
  r <- data.frame(request = c("General-conventions", "T-DM", "F-KM"),
                  outputs = c("14.1.1, 14.1.2, 14.2.1", "14.1.1, 14.1.2", "14.2.1"),
                  n = c(3L, 2L, 1L), drafts = c(2L, 2L, 0L),
                  drafted = c("14.1.1, 14.1.2", "14.1.1, 14.1.2", ""), stringsAsFactors = FALSE)
  n <- .ai_counts(r)
  expect_identical(n$requests, 3L)
  expect_identical(n$reports, 3L)
  expect_identical(n$drafts, 2L)
})

test_that("what a draft leaves to confirm: listed by .ai_confirm(), the drafts' and the study's", {
  local_home()
  path <- ai_study(register = FALSE)
  expect_identical(nrow(.ai_confirm(path)), 0L)
  ai_draft_confirm(path, "T-14-1-1")
  cf <- .ai_confirm(path)
  expect_identical(cf$output_id, "T-14-1-1")
  expect_identical(cf$item, "plan_cells")
  expect_match(cf$file, "ai/spec/outputs/T-14-1-1.yml", fixed = TRUE)
  # (no such study: none)
  expect_identical(nrow(.ai_confirm(file.path(tempdir(), "no-such-study"))), 0L)
})

test_that("after a check the study is read again from its files; never over unsaved changes", {
  local_home()
  path <- ai_study()
  for (q in c("demographics-1", "ae-1")) ai_drafts_of(path, q)
  .ai_collect(path)
  # (the drafts adopted: step 4)
  ai_adopt_all(path)
  expect_error(.ai_reload_study("XYZ-1", unsaved = TRUE), class = "tflplanner_ai_unsaved")
  s <- .ai_reload_study("XYZ-1", unsaved = FALSE)
  expect_true(all(c("T-14-1-1", "T-14-3-1") %in% output_ids(s$planner)))
  # the new files' fingerprints recorded: no save sees them as made outside
  expect_true(all(spec_status("XYZ-1")$status == "same"))
})

# -- the tab (shiny::testServer on the whole app) ------------------------

test_that("the tab is there unless turned off", {
  local_home()
  old <- options(tflplanner.ai_drafts = NULL)
  on.exit(options(old), add = TRUE)
  expect_true(grepl("ai-requests", as.character(app_ui("en")), fixed = TRUE))
  options(tflplanner.ai_drafts = FALSE)
  expect_false(grepl("ai-requests", as.character(app_ui("en")), fixed = TRUE))
})

test_that("when a send ends, the page reads the drafts again by itself: the counts above and in the table, nothing typed or unsaved is lost", {
  local_home()
  path <- ai_study()
  withr::local_options(tflplanner.ai_drafts = TRUE)
  log <- file.path(path, "ai", "api", "logs", "20261225-100000")
  dir.create(log, recursive = TRUE)
  st <- list(job = basename(log), study_id = "XYZ-1", state = "running", N = 1L, requests = "ae-1", pid = Sys.getpid(),
             created = format(.proc_created(Sys.getpid()), digits = 15))
  .ai_api_job_write(log, .ai_api_job_fill(st, NA))
  shiny::testServer(server_for("XYZ-1"), {
    rv <- session$userData$rv
    session$flushReact()
    expect_match(output$`ai-status_line`$html, "drafts 0 / 5", fixed = TRUE)
    rv$meta$title <- "mine"
    session$setInputs(`ai-api_pick` = c("ae-1", "figure-1"))
    session$setInputs(`ai-api_pick` = "figure-1")
    ai_drafts_of(path, "ae-1")
    st$state <- "done"
    st$ended <- "2026-12-25 10:05:00"
    .ai_api_job_write(log, .ai_api_job_fill(st, "ok"))
    session$elapse(.ai_jobs_poll_ms + 10)
    expect_match(output$`ai-status_line`$html, "drafts 2 / 5", fixed = TRUE)
    expect_match(output$`ai-requests`, "2 / 2", fixed = TRUE)
    expect_identical(rv$meta$title, "mine")
    expect_true(isTRUE(session$userData$dirty()))
    expect_identical(input$`ai-api_pick`, "figure-1")
  })
})

test_that("steps 2 to 4: the list and its drafts, Check, the levels and what is to confirm, the copy", {
  local_home()
  path <- ai_study()
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  # (step 4's list read only once its tab is opened, not at the start)
  n_list <- 0L
  real_list <- .ai_list
  local_mocked_bindings(.ai_list = function(dir) {
    n_list <<- n_list + 1L
    real_list(dir)
  })
  shiny::testServer(server_for("XYZ-1"), {
    rv <- session$userData$rv
    ai <- session$userData$ai
    session$flushReact()
    expect_identical(n_list, 0L)
    expect_identical(ai$requests()$request,
                     c("demographics-1", "efficacy-1", "ae-1", "figure-1"))
    expect_match(output$`ai-status_line`$html, "5 reports, 4 requests", fixed = TRUE)
    expect_match(output$`ai-status_line`$html, "drafts 0 / 5", fixed = TRUE)
    # the request's text, as the copy and View give it
    expect_identical(ai$text("ae-1"), .ai_request_text(path, "ae-1"))
    # before a check: what Check does
    expect_match(output$`ai-result_all`$html, "Check reads the AI's SPEC drafts", fixed = TRUE)
    # the agent writes the drafts (ae-1's, one of them with a place to confirm)
    ai_drafts_of(path, "ae-1")
    ai_draft_confirm(path, "T-14-3-1")
    # (no page of their own, as the agent writes them: drafts the checks
    # find nothing in, OK)
    for (oid in c("T-14-3-1", "T-14-3-5")) ai_draft_no_page(path, oid)
    session$setInputs(`ai-reread` = 1)
    expect_identical(ai$requests()$drafts[ai$requests()$request == "ae-1"], 2L)
    expect_match(output$`ai-requests`, "2 / 2", fixed = TRUE)
    # unsaved changes: no check
    rv$meta$title <- "mine"
    expect_true(isTRUE(session$userData$dirty()))
    session$setInputs(`ai-status_reread` = 1)
    expect_null(ai$collected())
    expect_identical(rv$meta$title, "mine")
    # saved: the check reads the drafts
    rv$meta$title <- rv$saved_meta$title
    session$setInputs(`ai-status_reread` = 2)
    co <- ai$collected()
    expect_identical(co$reports$status[co$reports$request == "ae-1"], rep("ok", 2L))
    expect_identical(co$confirm$output_id, "T-14-3-1")
    # step 3's table: the level, the count to confirm, the draft's ai: block
    html <- output$`ai-result_all`$html
    expect_match(html, "Checked ", fixed = TRUE)
    expect_match(html, "<td>T-14-3-1</td>", fixed = TRUE)
    expect_match(html, "<td class=\"text-success\">OK</td>", fixed = TRUE)
    expect_match(html, "<td class=\"text-muted\">no draft</td>", fixed = TRUE)
    expect_match(html, "1 to confirm", fixed = TRUE)
    # the status line above it: the same words as the table's levels
    expect_match(output$`ai-status_line`$html, "OK 2, WARNING 0, no draft 3, ERROR 0", fixed = TRUE)
    expect_match(html, "<details>", fixed = TRUE)
    expect_match(html, "the shell shows n (%) but not its denominator", fixed = TRUE)
    expect_match(html, "treatment-emergent is TRTEMFL", fixed = TRUE)
    # (a draft not copied yet: copied first)
    expect_match(html, "Copy it into the study first (step 4)", fixed = TRUE)
    # (no ERROR or WARNING: no fix text)
    expect_false(grepl("Copy the fix text", html, fixed = TRUE))
    # step 4: the drafts not adopted yet are ticked at first, copied into the study
    expect_identical(n_list, 0L)
    session$setInputs(`ai-step` = "list")
    expect_gt(n_list, 0L)
    expect_false("T-14-3-1" %in% output_ids(rv$p))
    expect_match(output$`ai-taken_note`$html, "step 4", fixed = TRUE)
    # (not while the study has unsaved changes: nothing written)
    rv$meta$title <- "mine"
    session$setInputs(`ai-adopt` = 1)
    session$setInputs(`ai-adopt_fresh` = 1)
    expect_false(file.exists(file.path(path, "spec", "outputs", "T-14-3-1.yml")))
    rv$meta$title <- rv$saved_meta$title
    session$setInputs(`ai-adopt` = 2)
    session$setInputs(`ai-adopt_fresh` = 2)
    # (saved at once: the adopted report's program written, for a run)
    expect_length(list.files(file.path(path, "programs", "tfl"), "14.3.1"), 1L)
    expect_true("T-14-3-1" %in% output_ids(rv$p))
    expect_false(isTRUE(session$userData$dirty()))
    expect_true(all(spec_status("XYZ-1")$status == "same"))
    # copied: checked again, a place to confirm opens the report in the
    # builder, its card in view
    session$setInputs(`ai-status_reread` = 3)
    html <- output$`ai-result_all`$html
    expect_match(html, "Open in Make a report", fixed = TRUE)
    expect_match(html, "data-item=\"", fixed = TRUE)
  })
})

test_that("steps 3 and 4 in Japanese: the columns in Japanese, the levels kept as the check's codes", {
  home <- local_home()
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "ws"), language = "ja"))
  path <- ai_study()
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  shiny::testServer(server_for("XYZ-1"), {
    ai_drafts_of(path, "ae-1")
    for (oid in c("T-14-3-1", "T-14-3-5")) ai_draft_no_page(path, oid)
    session$setInputs(`ai-reread` = 1)
    session$setInputs(`ai-status_reread` = 1)
    # step 3: the headers in Japanese; OK / WARNING / ERROR are the check's
    # codes (tflspec's, and its fix text's in Japanese too)
    html <- output$`ai-result_all`$html
    expect_match(html, "帳票 ID (output_id)", fixed = TRUE)
    expect_match(html, "最初の問題", fixed = TRUE)
    expect_match(html, "<td class=\"text-success\">OK</td>", fixed = TRUE)
    expect_match(html, "下書きなし", fixed = TRUE)
    expect_match(output$`ai-status_line`$html,
                 "OK 2, WARNING 0, 下書きなし 3, ERROR 0", fixed = TRUE)
    # step 4: the report ID's column as step 3's
    session$setInputs(`ai-step` = "list")
    tab <- output$`ai-list_table`
    expect_match(tab, "帳票 ID (output_id)", fixed = TRUE)
    expect_match(tab, "最初の問題", fixed = TRUE)
  })
})

test_that("step 3: an ERROR row says its first problem and gives the fix text to copy", {
  local_home()
  path <- ai_study()
  d <- file.path(path, "ai", "spec", "outputs")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  a <- readLines(file.path(ai_example, "drafts", "T-14-3-1.yml"), encoding = "UTF-8")
  writeLines(sub("table_plan:", "table_plann:", a), file.path(d, "T-14-3-1.yml"))
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  shiny::testServer(server_for("XYZ-1"), {
    ai <- session$userData$ai
    session$setInputs(`ai-status_reread` = 1)
    html <- output$`ai-result_all`$html
    expect_match(html, "<td class=\"text-danger\">ERROR</td>", fixed = TRUE)
    expect_match(html, "has no table_plan item", fixed = TRUE)
    expect_match(html, "data-what=\"repair\" data-id=\"ae-1\"", fixed = TRUE)
    expect_match(html, "Copy the fix text", fixed = TRUE)
    expect_match(ai$text("ae-1", "repair"), "table_plan", fixed = TRUE)
    expect_match(output$`ai-taken_note`$html, "No report could be taken in", fixed = TRUE)
  })
})

test_that("step 3: the table, the status line and step 4 show the same level for each report", {
  local_home()
  path <- ai_study()
  for (r in c("demographics-1", "ae-1")) ai_drafts_of(path, r)
  # T-14-3-5: its form is wrong (the collect says ERROR).  The study's
  # options.yml has no STATUS token (a study made empty): the others read,
  # but the check -- not the collect -- says ERROR
  d <- file.path(path, "ai", "spec", "outputs")
  a <- readLines(file.path(d, "T-14-3-5.yml"), encoding = "UTF-8")
  writeLines(sub("table_plan:", "table_plann:", a), file.path(d, "T-14-3-5.yml"))
  # (the token is in the study's options.yml and in its copy of the series'
  # options.yml: a study made empty has neither)
  opts <- list.files(file.path(path, "spec"), "^options[.]yml$", recursive = TRUE, full.names = TRUE)
  with_status <- stats::setNames(lapply(opts, readLines), opts)
  # (STATUS only: a line of its own, or an entry of a flow map -- the copy's
  # `tokens: {COMPANY: ..., STATUS: ...}` keeps its COMPANY, the study's
  # options.yml has no tokens of its own before the copy)
  for (opt in opts) {
    x <- grep("^\\s*STATUS:", with_status[[opt]], invert = TRUE, value = TRUE)
    writeLines(gsub(",?\\s*\\bSTATUS:\\s*[^,}]*", "", x, perl = TRUE), opt)
  }
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  shiny::testServer(server_for("XYZ-1"), {
    ai <- session$userData$ai
    # the three screens' levels for each report must agree
    agree <- function() {
      r <- ai$collected()$reports
      st <- .ai_state_of(r)
      lv <- stats::setNames(.ai_check_level(st), r$output_id)
      # the table: each row's level
      html <- output$`ai-result_all`$html
      for (i in seq_len(nrow(r))) {
        expect_match(html, sprintf("<td>%s</td>\\s*<td class=\"[a-z-]*\">\\s*%s(\\s*<br/?>\\s*<span class=\"text-break\">\\(no program yet\\)</span>)?\\s*</td>", r$output_id[i], lv[[i]]),
                     perl = TRUE)
      }
      # every ERROR / WARNING row says its first problem, in the table too
      bad <- r$status %in% c("error", "warning")
      expect_true(all(!is.na(r$first[bad]) & nzchar(r$first[bad])))
      for (f in r$first[bad]) expect_match(html, htmltools::htmlEscape(substr(f, 1L, 30L)), fixed = TRUE)
      # the status line: the same counts
      n <- table(factor(lv, c("OK", "WARNING", "no draft", "ERROR")))
      expect_match(output$`ai-status_line`$html,
                   sprintf("OK %d, WARNING %d, no draft %d, ERROR %d", n[["OK"]], n[["WARNING"]],
                           n[["no draft"]], n[["ERROR"]]), fixed = TRUE)
      # step 4: a report at ERROR cannot be adopted, the others can, and the
      # list says the same level and first problem
      dl <- .ai_list_levels(.ai_list(path), r)
      dl <- dl[match(r$output_id, dl$output_id), ]
      expect_identical(.ai_adoptable(dl)[!is.na(dl$file)] , st[!is.na(dl$file)] %in% c("ok", "warning"))
      expect_identical(dl$status[st %in% "error"], st[st %in% "error"])
      expect_identical(dl$problem[bad & st %in% "error"], r$first[bad & st %in% "error"])
      ok <- r$output_id[st %in% c("ok", "warning") & !is.na(dl$file)]
      expect_match(output$`ai-list_ticked`$html, sprintf("%d ticked", length(ok)), fixed = TRUE)
      lv
    }
    session$setInputs(`ai-step` = "list", `ai-status_reread` = 1)
    lv <- agree()
    # the check's error finding on a draft that reads is WARNING (6-5-1-8: it is
    # copied); ERROR is a draft that does not read
    expect_identical(lv[["T-14-1-1"]], "WARNING")
    expect_identical(lv[["T-14-3-1"]], "WARNING")
    # (and a WARNING whose finding still stops a program says so, in the table
    # and in step 4's column)
    expect_match(output$`ai-result_all`$html, "<td>T-14-1-1</td>\\s*<td class=\"[a-z-]*\">\\s*WARNING\\s*<br/?>\\s*<span class=\"text-break\">\\(no program yet\\)</span>\\s*</td>", perl = TRUE)
    expect_identical(lv[["T-14-3-5"]], "ERROR")
    expect_identical(lv[["T-14-2-1"]], "no draft")
    r <- ai$collected()$reports
    expect_match(r$first[r$output_id == "T-14-1-1"], "STATUS", fixed = TRUE)
    expect_match(r$first[r$output_id == "T-14-3-5"], "table_plan", fixed = TRUE)
    # the token given: T-14-1-1 is no longer ERROR; the request of the broken
    # draft is an ERROR in the collect, both its reports
    for (opt in opts) writeLines(with_status[[opt]], opt)
    session$setInputs(`ai-status_reread` = 2)
    lv <- agree()
    expect_false(lv[["T-14-1-1"]] %in% "ERROR")
    expect_identical(lv[["T-14-3-1"]], "WARNING")
    expect_identical(lv[["T-14-3-5"]], "ERROR")
  })
})

# -- the coding agent ------------------------------------------------------------

test_that("the agent in the app: one prompt on step 2, to copy", {
  local_home()
  out <- .ai_new_study("AG-2", ai_toc, "onco_toc_shell.xlsx", ai_adam, list(size = 3L), series = test_series)
  path <- out$study$path
  expect_true(file.exists(file.path(path, "AGENTS.md")))
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  shiny::testServer(server_for("AG-2"), {
    ai <- session$userData$ai
    expect_identical(ai$mode(), "agent")
    expect_identical(output$`ai-mode_now`, "agent")
    h <- output$`ai-agent_card`$html
    expect_match(h, "AGENTS.md", fixed = TRUE)
    expect_match(h, "Copy the prompt", fixed = TRUE)
    expect_identical(ai$text("agent", "agent"), .aitab_agent_prompt(path))
    # (one prompt: no message for the next requests, no other file to show)
    expect_no_match(h, "data-what=\"continue\"", fixed = TRUE)
    expect_no_match(h, "data-what=\"file\"", fixed = TRUE)
  })
})

# what tfl_ai_run() writes for a report that
# passed its checks but could not be built
ai_unbuilt_repair <- function(path, request, id, why) {
  dir.create(file.path(path, "ai", "repairs"), recursive = TRUE, showWarnings = FALSE)
  writeLines(c(sprintf("# Repair: %s", request), "",
               "The answer passed its checks, but a report could not be built.", "",
               "## Could not be built", "", sprintf("- %s: %s", id, why)),
             file.path(path, "ai", "repairs", paste0(request, ".md")))
}

test_that("the reports run.R could not build: read from ai/repairs, none when there is no file", {
  local_home()
  path <- ai_study(register = FALSE)
  u <- .ai_unbuilt(path)
  expect_identical(nrow(u), 0L)
  ai_unbuilt_repair(path, "ae-1", "T-14-3-1", "object 'AEDECOD' not found: in the ARD")
  # a fix request of the checks alone (no such section): not one
  writeLines(c("# Repair", "", "- table_plan: unknown"), file.path(path, "ai", "repairs", "labs-1.md"))
  u <- .ai_unbuilt(path)
  expect_identical(u$request, "ae-1")
  expect_identical(u$output_id, "T-14-3-1")
  expect_identical(u$reason, "object 'AEDECOD' not found: in the ARD")
  expect_named(attr(u, "texts"), "ae-1")
})

# its own file, ai/repairs/<request>-build.md
ai_build_repair <- function(path, request, id, why) {
  dir.create(file.path(path, "ai", "repairs"), recursive = TRUE, showWarnings = FALSE)
  writeLines(c(sprintf("# Repair: %s -- could not be built", request), "",
               sprintf("Fix the answer and run `Rscript run.R %s`.", request), "",
               "## Could not be built", "", sprintf("- %s: %s", id, why)),
             file.path(path, "ai", "repairs", paste0(request, "-build.md")))
}

test_that("a report not built, from <request>-build.md: read first; its texts after a check", {
  local_home()
  path <- ai_study(register = FALSE)
  # both files: the separate one's reason
  ai_unbuilt_repair(path, "ae-1", "T-14-3-1", "the old section")
  ai_build_repair(path, "ae-1", "T-14-3-1", "the build file")
  u <- .ai_unbuilt(path)
  expect_identical(u$reason, "the build file")
  expect_identical(u$from, "build")
  expect_identical(attr(u, "build"), "ae-1")
  expect_length(attr(u, "texts"), 0L)

  out <- .ai_new_study("AG-4", ai_toc, "onco_toc_shell.xlsx", ai_adam, list(size = 3L), series = test_series)
  path <- out$study$path
  ai_drafts_of(path, "demographics-1")
  ai_build_repair(path, "demographics-1", "T-14-1-1", "object 'ard' not found")
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  shiny::testServer(server_for("AG-4"), {
    ai <- session$userData$ai
    session$setInputs(`ai-status_reread` = 1)
    expect_true(file.exists(file.path(path, "ai", "repairs", "demographics-1-build.md")))
    expect_match(ai$text("demographics-1", "build"), "could not be built", fixed = TRUE)
    expect_match(ai$text("demographics-1", "unbuilt"), "object 'ard' not found", fixed = TRUE)
    expect_identical(ai$text("demographics-1", "rerun"), "Rscript run.R demographics-1")
  })
})

test_that("the drafts' check: a level and what is to confirm a report, the fix text of the ERROR one", {
  path <- withr_tempdir()
  area <- file.path(path, "ai", "spec", "outputs")
  dir.create(area, recursive = TRUE)
  # (the study's ID and company tokens, as a study's folder has them
  # (spec/options.yml), and its copy of its series, which the report's
  # template names -- a study with none does not read, PR-3b: its standard
  # page's header says {STUDY_ID}, {COMPANY} and {STATUS}, and a token with
  # no value is an ERROR)
  writeLines(c(paste0("spec_version: ", .tflspec_spec_version()), "study_id: X"), file.path(path, "study.yml"))
  dir.create(file.path(path, "spec"))
  invisible(tfl_copy_templates(path, series = test_series))
  file.copy(sample_tokens_file(), file.path(path, "spec", "options.yml"))
  # (T-1 counts no BIGN: its own header, of the style's card id `header`, has
  # no N -- style_table's "(N={n})" would be a WARNING, N=NA)
  writeLines(c("id: T-1", "kind: table", "label: One", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
               "content:", "  - table_plan: {cols: TRT01A}", "  - id: header",
               "    plan_col_header: {header: [{line: '1', cols: .values, span: each, text: '{col}'}]}",
               "ai:", "  confirm:", "    - {where: content, item: plan_cells, why: the decimals}"),
             file.path(area, "T-1.yml"))
  writeLines(c("id: T-2", "kind: table", "content: [unclosed"), file.path(area, "T-2.yml"))
  ck <- .ai_check_drafts(path)
  r <- ck$reports
  expect_identical(r$level[match(c("T-1", "T-2"), r$output_id)], c("OK", "ERROR"))
  expect_identical(r$confirms[r$output_id == "T-1"], 1L)
  expect_identical(names(ck$fix), "T-2")
  # built too: T-1 reads but cannot be made (no data here) -- an ERROR, with
  # its fix text, like the others
  if ("build" %in% names(formals(tflspec::tfl_check_spec))) {
    cb <- .ai_check_drafts(path, build = TRUE)
    expect_identical(cb$reports$level[match("T-1", cb$reports$output_id)], "ERROR")
    expect_true(all(c("T-1", "T-2") %in% names(cb$fix)))
  }
  # the fix text's language: the study's (study.yml's ai: language)
  expect_no_warning(l0 <- .ai_fix_language(path))
  expect_identical(l0, "en")
  writeLines(c("study_id: X", "ai:", "  language: Japanese"), file.path(path, "study.yml"))
  expect_identical(.ai_fix_language(path), "ja")
})
