# AI drafts (#431): workbooks and requests added to a study, the study's review
# depth and run settings, and its instruction files made again.

# (slow: a study is prepared with tflspec -- run on CI and locally with
# NOT_CRAN=true, not in CRAN's check)
skip_on_cran()
skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)
skip_if_not_installed("haven")
# (the study is prepared here, before the first test: helper-ai-draft-study.R)
invisible(ai_prepared)

# -- several workbooks, and requests added ----------------

# the example split in two (its TOC alone, its shells alone), and a second
# TOC of one more table with its shell (a sheet named as one of the first's)
ai_split_books <- function(dir) {
  wb <- openxlsx::loadWorkbook(ai_toc)
  for (s in setdiff(names(wb), "TOC")) openxlsx::removeWorksheet(wb, s)
  openxlsx::saveWorkbook(wb, file.path(dir, "toc.xlsx"), overwrite = TRUE)
  wb <- openxlsx::loadWorkbook(ai_toc)
  openxlsx::removeWorksheet(wb, "TOC")
  openxlsx::saveWorkbook(wb, file.path(dir, "shells.xlsx"), overwrite = TRUE)
  file.path(dir, c("toc.xlsx", "shells.xlsx"))
}

ai_more_book <- function(dir) {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "TOC")
  openxlsx::writeData(wb, "TOC", data.frame(
    No = "T-14-3-2", Type = "Table", Title = "Serious Adverse Events by System Organ Class",
    Population = "Safety Population"))
  openxlsx::addWorksheet(wb, "Safety")
  openxlsx::writeData(wb, "Safety", c("Table 14.3.2", "Serious Adverse Events by System Organ Class",
                                      "(Safety Population)", "", "System Organ Class | Drug X | Control"))
  f <- file.path(dir, "more.xlsx")
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
  f
}

# (tflspec's sheet-first requests do not stop a TOC item
# asked for again with add = TRUE, nor drop its old request on overwrite --
# the tests of it skipped until tflspec does; tried once)
ai_asks_again_stops <- local({
  ans <- NULL
  function() {
    if (is.null(ans)) {
      d <- tempfile("ai-again-")
      dir.create(d)
      on.exit(unlink(d, recursive = TRUE))
      file.copy(ai_prepared, d, recursive = TRUE)
      path <- file.path(d, "XYZ-1")
      m <- ai_more_book(d)
      .ai_write_requests(path, m, "more.xlsx", ai_adam, list(add = TRUE))
      e <- tryCatch({
        .ai_write_requests(path, m, "more.xlsx", ai_adam, list(add = TRUE))
        ""
      }, error = function(e) conditionMessage(e))
      ans <<- .ai_is_asked_again(e)
    }
    ans
  }
})

skip_unless_asked_again_stops <- function() {
  if (!ai_asks_again_stops()) {
    skip("tflspec's sheet-first requests do not stop a TOC item asked for again (add = TRUE)")
  }
}

test_that("the shells in a workbook of their own: read, kept in docs/, each request's workbook", {
  local_home()
  d <- file.path(tempdir(), "ai-books")
  dir.create(d, showWarnings = FALSE)
  f <- ai_split_books(d)
  p <- .ai_prepare(file.path(studies_root(), "BK-0"), f[1L], ai_adam, list(), dry_run = TRUE,
                   shells = f[2L])
  expect_identical(unique(p$toc$book), "shells.xlsx")
  expect_true(all(p$toc$shell_found))
  out <- .ai_new_study("BK-1", f[1L], "toc.xlsx", ai_adam, list(size = 3L),
                       shells = list(list(path = f[2L], name = "shells.xlsx")), series = test_series)
  path <- out$study$path
  expect_true(all(file.exists(file.path(path, "docs", c("toc.xlsx", "shells.xlsx")))))
  r <- .ai_requests(path)
  expect_true("book" %in% names(r))
  expect_identical(unique(r$book), "shells.xlsx")
})

test_that("requests added: the next names, the drafts kept; a report asked again only with overwrite", {
  local_home()
  path <- ai_study()
  d <- file.path(tempdir(), "ai-more")
  dir.create(d, showWarnings = FALSE)
  m <- ai_more_book(d)
  ai_drafts_of(path, "ae-1")
  own <- file.path(path, c("study.yml", "spec/data.yml", "spec/defaults.yml"))
  before <- tools::md5sum(own)
  n0 <- nrow(.ai_requests(path))
  # the dry run says nothing is asked for twice; then added
  p <- .ai_prepare(path, m, ai_adam, list(add = TRUE), dry_run = TRUE)
  expect_identical(nrow(.ai_already_asked(path, p$toc$toc_id)), 0L)
  w <- .ai_write_requests(path, m, "more.xlsx", ai_adam, list(add = TRUE))
  r <- .ai_requests(path)
  expect_identical(nrow(r), n0 + 1L)
  expect_identical(r$request[nrow(r)], "Safety")
  expect_identical(r$book[nrow(r)], "more.xlsx")
  expect_true(file.exists(file.path(path, "ai", "spec", "outputs", "T-14-3-1.yml")))
  expect_true(file.exists(file.path(path, "docs", "more.xlsx")))
  # the same workbook again: asked for already
  again <- .ai_already_asked(path, "T-14-3-2")
  expect_identical(again$request, "Safety")
  skip_unless_asked_again_stops()
  e <- tryCatch(.ai_write_requests(path, m, "more.xlsx", ai_adam, list(add = TRUE)),
                error = function(e) conditionMessage(e))
  expect_true(.ai_is_asked_again(e))
  expect_match(e, "T-14-3-2 already asked for (Safety)", fixed = TRUE)
  # written again (overwrite): one request for it, the study's own files kept
  .ai_write_requests(path, m, "more.xlsx", ai_adam, list(add = TRUE, overwrite = TRUE))
  r2 <- .ai_requests(path)
  expect_identical(sum(r2$outputs == "T-14-3-2"), 1L)
  expect_identical(nrow(r2), nrow(r))
  expect_identical(unname(tools::md5sum(own)), unname(before))
})

test_that("an agent's study: a request asked again keeps the study's files and the agent's", {
  local_home()
  skip_unless_asked_again_stops()
  out <- .ai_new_study("AG-4", ai_toc, "onco_toc_shell.xlsx", ai_adam, list(size = 3L), series = test_series)
  path <- out$study$path
  d <- file.path(tempdir(), "ai-more-agent")
  dir.create(d, showWarnings = FALSE)
  m <- ai_more_book(d)
  .ai_write_requests(path, m, "more.xlsx", ai_adam, list(add = TRUE))
  own <- file.path(path, c("study.yml", "spec/data.yml", "spec/defaults.yml", "AGENTS.md"))
  before <- tools::md5sum(own)
  .ai_write_requests(path, m, "more.xlsx", ai_adam,
                     list(add = TRUE, overwrite = TRUE))
  expect_identical(unname(tools::md5sum(own)), unname(before))
  expect_identical(sum(.ai_requests(path)$outputs == "T-14-3-2"), 1L)
})

test_that("the agent's first message: ai/agent_prompt.md when the study has it", {
  local_home()
  out <- .ai_new_study("AG-3", ai_toc, "onco_toc_shell.xlsx", ai_adam, list(size = 3L), series = test_series)
  path <- out$study$path
  expect_true(file.exists(file.path(path, "ai", "agent_prompt.md")))
  expect_identical(.aitab_agent_prompt(path), out$prepared$agent_prompt)
  writeLines("Follow the steps.", file.path(path, "ai", "agent_prompt.md"))
  expect_identical(.aitab_agent_prompt(path), "Follow the steps.")
  # none (a study prepared before it was written): a plain one, its paths
  # from the study folder (no absolute path)
  unlink(file.path(path, "ai", "agent_prompt.md"))
  m <- .aitab_agent_prompt(path)
  expect_match(m, "ai/AGENTS.md", fixed = TRUE)
  expect_match(m, "continue", fixed = TRUE)
  expect_false(grepl(normalizePath(path, "/"), m, fixed = TRUE))
})

test_that("step 1 in the app: a workbook added to the requests; asked again, written with overwrite", {
  local_home()
  path <- ai_study()
  d <- file.path(tempdir(), "ai-more-app")
  dir.create(d, showWarnings = FALSE)
  m <- ai_more_book(d)
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  shiny::testServer(server_for("XYZ-1"), {
    ai <- session$userData$ai
    n0 <- nrow(ai$requests())
    session$setInputs(`ai-study_mode` = "open", `ai-toc_path` = m, `ai-adam_dir` = ai_adam,
                      `ai-add` = TRUE, `ai-language` = "English", `ai-max_levels` = 15)
    session$setInputs(`ai-read` = 1)
    expect_match(output$`ai-prep_status`$html, "Added to the", fixed = TRUE)
    session$setInputs(`ai-write` = 1)
    r <- ai$requests()
    expect_identical(nrow(r), n0 + 1L)
    expect_match(output$`ai-requests`, "more.xlsx", fixed = TRUE)
    # read again: asked for already, said; written again on overwrite
    session$setInputs(`ai-read` = 2)
    expect_match(output$`ai-prep_status`$html, "T-14-3-2 (Safety)", fixed = TRUE)
    skip_unless_asked_again_stops()
    session$setInputs(`ai-write` = 2)
    expect_identical(nrow(ai$requests()), n0 + 1L)
    session$setInputs(`ai-write_overwrite` = 1)
    expect_identical(sum(ai$requests()$outputs == "T-14-3-2"), 1L)
    expect_identical(nrow(ai$requests()), n0 + 1L)
  })
})

test_that("a study made with the ADaM outside its folder: its data found, no D01 for a report taken in", {
  local_home()
  out <- .ai_new_study("ABS-1", ai_toc, "onco_toc_shell.xlsx", ai_adam, list(size = 3L), series = test_series)
  path <- out$study$path
  # the catalog's paths are the ADaM folder's own (absolute)
  expect_true(all(startsWith(out$study$planner$ard$datasets$path, ai_adam)))
  ai_drafts_of(path, "ae-1")
  .ai_collect(path)
  ai_adopt_all(path)
  s <- .ai_reload_study("ABS-1", unsaved = FALSE)
  expect_true("T-14-3-1" %in% output_ids(s$planner))
  r <- study_review(s, data = "read", lang = "en")
  expect_false(any(r$rule %in% c("D01", "D02")),
               info = paste(r$rule, r$output_id, r$message, collapse = "\n"))
  expect_false(any(r$output_id %in% "T-14-3-1" & r$level == "error"),
               info = paste(r$rule, r$output_id, r$message, collapse = "\n"))
})

test_that("an ADaM folder inside the study is passed relative; a folder with only its data can become the study", {
  d <- file.path(tempfile("adamrel"), "ABC-1")
  dir.create(file.path(d, "data", "adam"), recursive = TRUE)
  on.exit(unlink(dirname(d), recursive = TRUE), add = TRUE)
  inside <- normalizePath(file.path(d, "data", "adam"), "/")
  expect_identical(.ai_adam_in_study(inside, d), "data/adam")
  expect_identical(.ai_adam_in_study(paste0(inside, "/"), d), "data/adam")
  outside <- normalizePath(tempdir(), "/")
  expect_identical(.ai_adam_in_study(outside, d), outside)
  # a sibling folder that only starts with the study's name stays absolute
  sib <- paste0(normalizePath(d, "/"), "-other/adam")
  expect_identical(.ai_adam_in_study(sib, d), sib)
  # the new study's ID: a folder holding only data is fine, a study is not
  home <- file.path(dirname(d), "home")
  expect_null(.ai_new_study_problem("ABC-1", root = dirname(d), home = home))
  writeLines("study_id: ABC-1", file.path(d, "study.yml"))
  expect_match(.ai_new_study_problem("ABC-1", root = dirname(d), home = home), "already there")
})

test_that("a new study that fails keeps what its folder held before (its data/adam)", {
  root <- tempfile("keep")
  d <- file.path(root, "KEEP-1")
  dir.create(file.path(d, "data", "adam"), recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  saveRDS(data.frame(USUBJID = "1"), file.path(d, "data", "adam", "adsl.rds"))
  home <- file.path(root, "home")
  bad <- file.path(root, "no-such-toc.xlsx")
  expect_error(.ai_new_study("KEEP-1", bad, "no-such-toc.xlsx", file.path(d, "data", "adam"),
                             root = root, home = home, series = test_series))
  expect_true(file.exists(file.path(d, "data", "adam", "adsl.rds")))
  expect_identical(sort(list.files(d, all.files = TRUE, no.. = TRUE)), "data")
  # a folder that was not there is taken away whole
  expect_error(.ai_new_study("KEEP-2", bad, "no-such-toc.xlsx", file.path(d, "data", "adam"),
                             root = root, home = home, series = test_series))
  expect_false(dir.exists(file.path(root, "KEEP-2")))
})

test_that("step 1: a number unticked and applied, then back to the rule, before and after writing", {
  local_home()
  ai_study()
  shiny::testServer(server_for("XYZ-1"), {
    ai <- session$userData$ai
    session$setInputs(`ai-study_mode` = "new", `ai-new_id` = "NUM-8", `ai-new_title` = "Eight",
                      `ai-new_series` = test_series,
                      `ai-toc_path` = ai_toc, `ai-adam_dir` = ai_adam,
                      `ai-language` = "English", `ai-max_levels` = 15)
    session$setInputs(`ai-read` = 1)
    n <- ai$prepared()$numbers
    skip_if(is.null(n) || !nrow(n))
    k <- which(n$make %in% TRUE)[1L]
    row_of <- function() {
      m <- ai$prepared()$numbers
      m[m$sheet == n$sheet[k] & m$number == n$number[k], , drop = FALSE]
    }
    session$setInputs(`ai-num_toggle` = list(sheet = n$sheet[k], number = n$number[k], on = FALSE, n = 1))
    session$setInputs(`ai-numbers_apply` = 1)
    expect_false(row_of()$make)
    expect_identical(row_of()$source, "given")
    # (the TOC view follows: the item made by no sheet now has no shell,
    # unless another sheet makes it)
    tc <- ai$prepared()$toc
    id <- n$toc_id[k]
    if (!is.na(id) && sum(ai$prepared()$numbers$toc_id %in% id & ai$prepared()$numbers$make %in% TRUE) == 0L) {
      expect_false(tc$shell_found[(tc$toc_id %||% tc$output_id) == id])
      expect_match(output$`ai-toc_head`$html, "1 of them with no shell", fixed = TRUE)
    }
    session$setInputs(`ai-numbers_rule` = 1)
    expect_true(row_of()$make)
    expect_identical(row_of()$source, "rule")
    # (written with the change, then set back on the open study)
    session$setInputs(`ai-num_toggle` = list(sheet = n$sheet[k], number = n$number[k], on = FALSE, n = 2))
    session$setInputs(`ai-numbers_apply` = 2)
    session$setInputs(`ai-write` = 1)
    session$setInputs(`ai-study_mode` = "open", `ai-read` = 2)
    expect_false(row_of()$make)
    session$setInputs(`ai-numbers_rule` = 2)
    expect_true(row_of()$make)
  })
})

# -- the review depth (study.yml's ai: review, tflspec#598) ----------------

test_that("review depth: study.yml over defaults.yml over the default; a partial one keeps the rest", {
  d <- withr_tempdir()
  dir.create(file.path(d, "spec"))
  # nothing said: the default
  expect_identical(.ai_review_read(d), c(figure = "3", table = "2", listing = "1"))
  expect_identical(.ai_review_read(NULL), c(figure = "3", table = "2", listing = "1"))
  # defaults.yml (one value is every kind's, a list is per kind)
  writeLines(c("ai:", "  review:", "    table: 3", "    listing: none"), file.path(d, "spec", "defaults.yml"))
  expect_identical(.ai_review_read(d), c(figure = "3", table = "3", listing = "none"))
  writeLines(c("ai:", "  review: 0"), file.path(d, "spec", "defaults.yml"))
  expect_identical(.ai_review_read(d), c(figure = "0", table = "0", listing = "0"))
  # study.yml wins, per kind
  writeLines(c("study_id: X", "ai:", "  review:", "    figure: 1", "    listing: 2"), file.path(d, "study.yml"))
  expect_identical(.ai_review_read(d), c(figure = "1", table = "0", listing = "2"))
  # (YAML reads a bare no as FALSE: none)
  writeLines(c("study_id: X", "ai:", "  review:", "    figure: no"), file.path(d, "study.yml"))
  expect_identical(.ai_review_read(d)[["figure"]], "none")
})

test_that("review depth: the selects' choices and first values", {
  h <- as.character(ai_ui("ai"))
  for (k in c("figure", "table", "listing")) expect_match(h, paste0("ai-review_", k), fixed = TRUE)
  expect_match(h, "Review depth", fixed = TRUE)
  expect_match(h, "3 + output", fixed = TRUE)
  expect_match(h, "<option value=\"none\">None</option>", fixed = TRUE)
  ja <- as.character(ai_ui("ai", "ja"))
  expect_match(ja, "確認の深さ", fixed = TRUE)
  expect_match(ja, "0 確認のみ", fixed = TRUE)
  expect_match(ja, ">Figure</label>", fixed = TRUE)
  expect_match(h, ">Figures</label>", fixed = TRUE)
  expect_match(ja, "3 ＋出力", fixed = TRUE)
})

test_that("review depth: a change is written into study.yml (its other keys kept) and AGENTS.md again", {
  local_home()
  path <- ai_study()
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  sy <- file.path(path, "study.yml")
  y0 <- yaml::read_yaml(sy)
  writeLines(c(readLines(sy, encoding = "UTF-8"), "ai:", "  language: Japanese"), sy, useBytes = TRUE)
  ag <- file.path(path, "ai", "AGENTS.md")
  expect_true(file.exists(ag))
  expect_match(paste(readLines(ag, encoding = "UTF-8"), collapse = "\n"),
               "Tables: level **2**", fixed = TRUE)
  Sys.setFileTime(ag, Sys.time() - 3600)
  before <- file.mtime(ag)
  shiny::testServer(server_for("XYZ-1"), {
    session$setInputs(`ai-study_mode` = "open")
    # (the first values are what is there: nothing written)
    session$setInputs(`ai-review_figure` = "3", `ai-review_table` = "2", `ai-review_listing` = "1")
    expect_identical(file.mtime(ag), before)
    # a change
    session$setInputs(`ai-review_table` = "3")
    y <- yaml::read_yaml(sy)
    expect_identical(y$ai$review, list(figure = 3L, table = 3L, listing = 1L))
    expect_identical(y$ai$language, "Japanese")
    expect_identical(y$study_id, y0$study_id)
    expect_identical(names(y), unique(c(names(y0), "ai")))
    expect_gt(file.mtime(ag), before)
    expect_match(paste(readLines(ag, encoding = "UTF-8"), collapse = "\n"),
                 "Tables: level **3**", fixed = TRUE)
    # none is the string
    session$setInputs(`ai-review_listing` = "none")
    expect_identical(yaml::read_yaml(sy)$ai$review$listing, "none")
    expect_match(paste(readLines(ag, encoding = "UTF-8"), collapse = "\n"),
                 "Listings: not built by you", fixed = TRUE)
    expect_identical(.ai_review_read(path), c(figure = "3", table = "3", listing = "none"))
    # unsaved changes: nothing written
    session$userData$rv$meta$title <- "mine"
    expect_true(isTRUE(session$userData$dirty()))
    session$setInputs(`ai-review_figure` = "0")
    expect_identical(yaml::read_yaml(sy)$ai$review$figure, 3L)
  })
})

# -- how the agent works (study.yml's ai: run) -------------------------------

test_that("run: study.yml over defaults.yml over the default; unknown values ignored", {
  d <- withr_tempdir()
  dir.create(file.path(d, "spec"))
  expect_identical(.ai_run_read(d), "one")
  expect_identical(.ai_run_read(NULL), "one")
  writeLines(c("ai:", "  run: batch"), file.path(d, "spec", "defaults.yml"))
  expect_identical(.ai_run_read(d), "batch")
  writeLines(c("study_id: X", "ai:", "  run: one"), file.path(d, "study.yml"))
  expect_identical(.ai_run_read(d), "one")
  writeLines(c("study_id: X", "ai:", "  run: sometimes"), file.path(d, "study.yml"))
  expect_identical(.ai_run_read(d), "batch")
})

test_that("run: the select's choices", {
  h <- as.character(ai_ui("ai"))
  expect_match(h, "ai-run", fixed = TRUE)
  expect_match(h, "One request at a time", fixed = TRUE)
  tt <- function(x) x
  expect_identical(unname(.ai_run_choices(tt)), c("one", "batch"))
  expect_identical(names(.ai_run_choices(tt)), c("One request at a time", "Everything together"))
  ja <- as.character(ai_ui("ai", "ja"))
  expect_match(ja, "1 依頼ずつ処理", fixed = TRUE)
})

test_that("run: a change is written into study.yml (other keys kept) and AGENTS.md again", {
  local_home()
  path <- ai_study()
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  sy <- file.path(path, "study.yml")
  y0 <- yaml::read_yaml(sy)
  writeLines(c(readLines(sy, encoding = "UTF-8"), "ai:", "  language: Japanese"), sy, useBytes = TRUE)
  ag <- file.path(path, "ai", "AGENTS.md")
  Sys.setFileTime(ag, Sys.time() - 3600)
  before <- file.mtime(ag)
  shiny::testServer(server_for("XYZ-1"), {
    session$setInputs(`ai-study_mode` = "open")
    session$setInputs(`ai-run` = "one")
    expect_identical(file.mtime(ag), before)
    session$setInputs(`ai-run` = "batch")
    y <- yaml::read_yaml(sy)
    expect_identical(y$ai$run, "batch")
    expect_identical(y$ai$language, "Japanese")
    expect_identical(y$study_id, y0$study_id)
    expect_gt(file.mtime(ag), before)
    # unsaved changes: nothing written
    session$userData$rv$meta$title <- "mine"
    session$setInputs(`ai-run` = "one")
    expect_identical(yaml::read_yaml(sy)$ai$run, "batch")
  })
})

test_that("review depth: the company standard is the start; the files override it", {
  home <- local_home()
  f <- file.path(withr_tempdir(), "acme.xlsx")
  s <- .builtin_standards()
  s$settings$value[s$settings$key == "ai_review_figure"] <- "none"
  s$settings$value[s$settings$key == "ai_review_table"] <- "0"
  s$settings$value[s$settings$key == "ai_review_listing"] <- "bad"
  writexl::write_xlsx(s, f)
  suppressMessages(setup_tflplanner(standards = f))
  # (a wrong value: the built-in default of that kind)
  expect_identical(.ai_review_company(), c(figure = "none", table = "0", listing = "1"))
  d <- withr_tempdir()
  dir.create(file.path(d, "spec"))
  expect_identical(.ai_review_read(d), c(figure = "none", table = "0", listing = "1"))
  expect_identical(.ai_review_read(NULL), c(figure = "none", table = "0", listing = "1"))
  # defaults.yml over it, per kind; study.yml over that
  writeLines(c("ai:", "  review:", "    table: 3"), file.path(d, "spec", "defaults.yml"))
  expect_identical(.ai_review_read(d), c(figure = "none", table = "3", listing = "1"))
  writeLines(c("study_id: X", "ai:", "  review:", "    figure: 2"), file.path(d, "study.yml"))
  expect_identical(.ai_review_read(d), c(figure = "2", table = "3", listing = "1"))
  # a new study's study.yml carries the company's levels
  st <- new_study("NEW-AI")
  y <- yaml::read_yaml(file.path(st$path, "study.yml"))
  expect_identical(y$ai$review, list(figure = "none", table = 0L, listing = 1L))
  expect_identical(.ai_review_read(st$path), c(figure = "none", table = "0", listing = "1"))
  # the state knows the file as it is: the study opens and saves unchanged
  st2 <- open_study("NEW-AI")
  expect_false(identical(st2$planner$spec$status, "invalid"))
  expect_no_error(save_study(st2))
  expect_identical(.ai_review_read(st$path), c(figure = "none", table = "0", listing = "1"))
  # a save that changes defaults.yml (the font) keeps study.yml's ai: review
  st2$planner <- set_study_page_value(st2$planner, "font", "Arial")
  save_study(st2)
  expect_identical(yaml::read_yaml(file.path(st$path, "study.yml"))$ai$review,
                   list(figure = "none", table = 0L, listing = 1L))
})

test_that("review depth: the built-in standards give the old defaults, a new study carries them", {
  local_home()
  expect_identical(.ai_review_company(), c(figure = "3", table = "2", listing = "1"))
  st <- new_study("NEW-AI0")
  y <- yaml::read_yaml(file.path(st$path, "study.yml"))
  expect_identical(y$ai$review, list(figure = 3L, table = 2L, listing = 1L))
})

test_that("6-2-7-3: instruction files of another version: a strip with Update, until they are made again", {
  local_home()
  path <- ai_study()
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  shiny::testServer(server_for("XYZ-1"), {
    ai <- session$userData$ai
    # prepared by the installed version: no strip
    expect_false(ai$kit()$differ)
    expect_null(output$`ai-kit_notice`$html)
    # an older version's files
    f <- file.path(path, "ai", "agent_inputs.yml")
    y <- yaml::read_yaml(f)
    y$tflplanner <- "0.0.1"
    yaml::write_yaml(y, f)
    session$setInputs(`ai-reread` = 1)
    expect_match(output$`ai-kit_notice`$html, "(made by: tflplanner 0.0.1, tflspec ", fixed = TRUE)
    expect_match(output$`ai-kit_notice`$html, "\"Update\" makes them again.", fixed = TRUE)
    expect_match(output$`ai-kit_notice`$html, "Update (tfl_ai_refresh_agents)", fixed = TRUE)
    # Update: made again, the strip gone
    session$setInputs(`ai-kit_update` = 1)
    expect_false(ai$kit()$differ)
    expect_null(output$`ai-kit_notice`$html)
  })
})

test_that("6-2-7-3 (2): the AI tab opened makes them again in the background; the check waits for it", {
  local_home()
  path <- ai_study()
  old <- options(tflplanner.ai_drafts = TRUE)
  on.exit(options(old), add = TRUE)
  shiny::testServer(server_for("XYZ-1"), {
    ai <- session$userData$ai
    f <- file.path(path, "ai", "agent_inputs.yml")
    y <- yaml::read_yaml(f)
    y$tflplanner <- "0.0.1"
    yaml::write_yaml(y, f)
    writeLines("edited by hand", file.path(path, "ai", "AGENTS.md"))
    # started in the background (it may have ended by the time the tab is
    # drawn); the check waits for one still running, then goes on
    session$setInputs(nav = "ai")
    session$setInputs(`ai-status_reread` = 1)
    expect_null(.ai_kit_bg_state(path))
    expect_false(ai$kit()$differ)
    bk <- list.dirs(file.path(path, "ai", ".backup"), recursive = FALSE)
    expect_length(bk, 1L)
    expect_identical(readLines(file.path(bk[1L], "ai", "AGENTS.md")), "edited by hand")
    expect_null(output$`ai-kit_notice`$html)
  })
})
