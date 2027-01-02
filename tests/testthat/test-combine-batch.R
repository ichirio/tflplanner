# An official run's reports combined into one RTF with a table of contents
# (spec 5-7, #1205): the run's RTFs, the failed ones left out, the file kept
# with the run and noted in its batch.txt; the Runs tab's step in an R
# process of its own.  The runs are fake (helper-runs.R): an RTF as
# rtfreporter writes it, nothing run.

skip_on_cran()

cb_study <- function(id = "CB") {
  p <- add_output(new_planner(), "DM", process_code = "x <- 1")
  p <- add_output(p, "VS", process_code = "x <- 1")
  p <- add_output(p, "AE", process_code = "x <- 1")
  new_study(id, planner = p)
}

# one report's RTF as rtfreporter writes it: its lines
cb_rtf <- function(title) {
  f <- tempfile(fileext = ".rtf")
  on.exit(unlink(f))
  doc <- rtfreporter::rtf_document() |>
    rtfreporter::rtf_tables(data.frame(Parameter = "Age", Value = "51.0")) |>
    rtfreporter::rtf_titles(list(title))
  suppressMessages(rtfreporter::generate_rtfreport(doc, f, overwrite = TRUE))
  readLines(f, warn = FALSE)
}

test_that("combine_batch_reports(): a run that made no RTF lists every report as not made", {
  local_home()
  s <- cb_study("CBN")
  b <- "20260101_100000_report"
  fake_run(s$path, b)
  s <- open_study(s$path)
  r <- combine_batch_reports(s, b)
  expect_setequal(r$output_id, c("DM", "VS", "AE"))
  expect_true(all(r$state == "not made"))
})

test_that("combine_batch_reports(): the TOC's order, what the run made well; combine_batch(): the chosen ones, in the order given", {
  local_home()
  s <- cb_study()
  for (id in c("DM", "VS", "AE")) {
    writeLines("x <- 1", file.path(s$path, "programs", "tfl", paste0(id, ".R")))
  }
  b <- "20260101_100000_report"
  # DM and AE made; VS failed but left a file
  fake_run(s$path, b, ids = c("DM", "VS", "AE"), status = c("OK", "Error", "OK"),
           files = list("output/tfl/DM.rtf" = cb_rtf("Demographics"),
                        "output/tfl/VS.rtf" = cb_rtf("Vital Signs"),
                        "output/tfl/AE.rtf" = cb_rtf("Adverse Events")))
  s <- open_study(s$path)
  r <- combine_batch_reports(s, b)
  # (the study's TOC's order)
  toc <- vapply(yaml::read_yaml(file.path(s$path, "spec", "toc.yml"))$outputs, `[[`, "", "id")
  expect_identical(r$output_id, toc)
  expect_identical(r$state[match(c("DM", "VS", "AE"), r$output_id)], c("ok", "failed", "ok"))
  # the order given, not the TOC's
  res <- combine_batch(s, b, output_ids = c("DM", "AE"))
  expect_identical(res$batch, b)
  expect_identical(res$included$output_id, c("DM", "AE"))
  expect_identical(normalizePath(res$file, "/"),
                   normalizePath(file.path(s$path, "runs", b, "output", "combined.rtf"), "/"))
  res <- combine_batch(s, b, output_ids = c("AE", "DM"), toc = FALSE,
                       cover = list(title = "Study X"), book_page = "Page {AUTO_PAGE} of {AUTO_TOTAL_PAGES}")
  expect_identical(res$included$output_id, c("AE", "DM"))
  # a report the run did not make well: an error naming it
  expect_error(combine_batch(s, b, output_ids = c("DM", "VS")), "VS \\(failed\\)")
  # none given: every report it made well
  expect_setequal(combine_batch(s, b)$included$output_id, c("DM", "AE"))
  # the run's record names the file; the file is not one of the run's RTFs
  bt <- readLines(file.path(s$path, "runs", b, "batch.txt"))
  expect_true(any(grepl("^Combined : .* output/combined.rtf \\(2 reports", bt)))
  rtf <- .combine_run_rtfs(s, file.path(s$path, "runs", b))
  expect_false(any(grepl("combined", basename(rtf$files))))
  expect_identical(rtf$failed, "VS")
})

test_that("a run is combined as it ran: titles, numbers and order of its own copy of the SPEC", {
  local_home()
  s <- cb_study("CB2")
  b <- "20260101_100000_report"
  for (id in c("DM", "VS", "AE")) writeLines("x <- 1", file.path(s$path, "programs", "tfl", paste0(id, ".R")))
  fake_run(s$path, b, ids = c("DM", "VS"), files = list("output/tfl/DM.rtf" = cb_rtf("Demographics"),
                                                         "output/tfl/VS.rtf" = cb_rtf("Vital Signs")))
  # (the copies a run keeps of what it ran)
  d <- file.path(s$path, "runs", b)
  file.copy(file.path(s$path, c("study.yml", "spec")), d, recursive = TRUE)
  s <- open_study(s$path)
  was <- combine_batch_reports(s, b)
  # a title changed, a report taken out, a set made, after the run
  s$planner <- suppressMessages(remove_output(s$planner, "VS"))
  s$planner <- set_batch(s$planner, "Topline", "DM")
  suppressMessages(save_study(s))
  f <- file.path(s$path, "spec", "outputs", "DM.yml")
  writeLines(c(grep("^label:", readLines(f), value = TRUE, invert = TRUE), "label: A title after the run"), f)
  s <- open_study(s$path)
  now <- suppressMessages(tflspec::tfl_combine_rtf(s$path, .combine_run_rtfs(s, d)$files))$rows
  expect_false("VS" %in% now$output_id)
  expect_identical(now$title[now$output_id == "DM"], "A title after the run")
  expect_identical(combine_batch_reports(s, b), was)
  res <- combine_batch(s, b, output_ids = c("DM", "VS"))
  expect_identical(res$included$title, was$title[match(c("DM", "VS"), was$output_id)])
  # (the set as it is now)
  r <- combine_batch_reports(s, b, set = "Topline")
  expect_identical(r$output_id[r$in_set], "DM")
  expect_error(combine_batch_reports(s, b, set = "Nope"), "no report set Nope")
  # a report made after the run: last, not made in it, in its set
  s$planner <- add_output(s$planner, "NEW", process_code = "x <- 1")
  s$planner <- set_batch(s$planner, "Topline", c("DM", "NEW"))
  suppressMessages(save_study(s))
  s <- open_study(s$path)
  r <- combine_batch_reports(s, b, set = "Topline")
  expect_identical(r$output_id, c(was$output_id, "NEW"))
  expect_identical(r$state[r$in_set], c("ok", "not made"))
  expect_identical(combine_batch(s, b, set = "Topline")$included$output_id, "DM")
  expect_no_match(tail(readLines(file.path(d, "batch.txt")), 1L), "study's SPEC", fixed = TRUE)
  # a copy tflspec does not read (an older form), then none: the study's
  # SPEC, said by the list and in the run's record
  expect_identical(attr(r, "spec"), "run")
  expect_identical(r$title[r$output_id == "NEW"], .report_short_title(s$planner, "NEW"))
  cat("no_such_key: 1\n", file = file.path(d, "spec", "outputs", "DM.yml"), append = TRUE)
  r <- combine_batch_reports(s, b)
  expect_identical(attr(r, "spec"), "study")
  expect_identical(r$title[r$output_id == "DM"], "A title after the run")
  expect_identical(combine_batch(s, b, output_ids = "DM")$included$title, "A title after the run")
  expect_match(tail(readLines(file.path(d, "batch.txt")), 1L), "study's SPEC", fixed = TRUE)
  expect_false(any(grepl("combined", .combine_run_rtfs(s, d)$files, fixed = TRUE)))
  unlink(file.path(d, "study.yml"))
  expect_identical(attr(combine_batch_reports(s, b), "spec"), "study")
})

test_that("combine_batch(): no run that made reports, a run that is not one: an error", {
  local_home()
  s <- cb_study("CB2")
  expect_error(combine_batch(s), "no official run that made reports")
  fake_run(s$path, "20260101_100000_ard", part = "ard", ids = "DM")
  expect_error(combine_batch(open_study(s$path), "20260101_100000_ard"), "no official run")
})

test_that("the Runs tab combines in an R process of its own and reads its result (8-7-7)", {
  local_home()
  s <- cb_study("CB3")
  writeLines("x <- 1", file.path(s$path, "programs", "tfl", "DM.R"))
  b <- "20260101_100000_report"
  fake_run(s$path, b, ids = "DM", files = list("output/tfl/DM.rtf" = cb_rtf("Demographics")))
  # (the R process waits in its site profile until the test writes `go`, so
  # that it is still busy while the test asks)
  go <- withr::local_tempfile()
  hold <- withr::local_tempfile(lines = sprintf("while (!file.exists(%s)) Sys.sleep(0.05)",
                                                deparse(normalizePath(go, "/", mustWork = FALSE))))
  withr::local_envvar(R_PROFILE = hold)
  key <- .combine_bg_start(open_study(s$path), b, list(output_ids = "DM"))
  expect_true(.combine_bg_busy(key))
  expect_error(.combine_bg_start(open_study(s$path), b), "being combined")
  expect_null(.combine_bg_result(key))
  file.create(go)
  .combine_jobs[[key]]$px$wait(180000)
  res <- .combine_bg_result(key)
  expect_null(res$error)
  expect_identical(res$batch, b)
  expect_identical(res$included$output_id, "DM")
  expect_true(file.exists(res$file))
  expect_false(.combine_bg_busy(key))
})

# A study of `ids` with an official run of them that has its copy of the SPEC
cb_run <- function(id, ids = c("DM", "VS"), b = "20260101_100000_report") {
  s <- cb_study(id)
  for (i in ids) writeLines("x <- 1", file.path(s$path, "programs", "tfl", paste0(i, ".R")))
  fake_run(s$path, b, ids = ids, files = stats::setNames(lapply(ids, cb_rtf), paste0("output/tfl/", ids, ".rtf")))
  file.copy(file.path(s$path, c("study.yml", "spec")), file.path(s$path, "runs", b), recursive = TRUE)
  open_study(s$path)
}
# tflspec's readings of a whole SPEC while `expr` runs, in this R
cb_readings <- function(expr) {
  n <- 0L
  read <- .spec_titles_read
  testthat::with_mocked_bindings(expr, .spec_titles_read = function(dir) {
    n <<- n + 1L
    read(dir)
  })
  n
}

test_that("what a SPEC says of its reports is made once for one content: a run finds what was made from the study", {
  # (covr writes what each process ran into the library: the package counts as
  # changed then, and what was kept is rightly made again)
  skip_on_covr()
  local_home()
  s <- cb_run("CB5")
  b <- "20260101_100000_report"
  d <- file.path(s$path, "runs", b)
  # made ahead from the study, in an R process of its own; asked again
  # meanwhile, for the run too: the same job
  key <- .spec_titles_ahead(s$path)
  px <- .combine_jobs[[key]]$px
  expect_identical(.spec_titles_ahead(d), key)
  expect_identical(.combine_jobs[[key]]$px, px)
  px$wait(180000)
  expect_null(.combine_bg_result(key)$error)
  expect_null(.spec_titles_ahead(s$path))
  # the run's list: nothing read again, and the same as worked out here
  expect_identical(cb_readings(r <- combine_batch_reports(s, b)), 0L)
  x <- .spec_titles_kept(d)
  expect_identical(x["rows"], .spec_titles_read(d))
  expect_identical(r$title, c(x$rows$title, .report_short_title(s$planner, "AE"))[match(r$output_id, c(x$rows$output_id, "AE"))])
})

test_that("what is kept is never old: the SPEC, tflspec's options or its build changed, it is made anew; so is a file that does not read", {
  local_home()
  s <- cb_run("CB6")
  known <- function() .spec_titles_known(.spec_titles_kept(s$path))
  expect_false(known())
  expect_identical(cb_readings(.spec_titles(s$path)), 1L)
  expect_true(known())
  # a title, at the same size and time
  f <- file.path(s$path, "spec", "outputs", "DM.yml")
  # (its bytes: writeLines() gives other line ends on Windows)
  was <- readBin(f, "raw", file.size(f))
  at <- file.mtime(f)
  writeLines(sub("^kind: table", "kind: figure", readLines(f)), f)
  expect_false(known())
  writeBin(was, f)
  Sys.setFileTime(f, at)
  expect_true(known())
  # a file added
  g <- file.path(s$path, "spec", "outputs", "ZZ.yml")
  writeLines("id: ZZ", g)
  expect_false(known())
  unlink(g)
  # an option, another build
  withr::with_options(list(tflspec.made_up = 1), expect_false(known()))
  local({
    b <- .code_hash_rec$builds
    on.exit(.code_hash_rec$builds <- b, add = TRUE)
    .code_hash_rec$builds[["tflspec"]] <- "another"
    expect_false(known())
  })
  expect_true(known())
  # a kept file cut short
  k <- .spec_titles_kept(s$path)$file
  writeBin(as.raw(1:9), k)
  expect_false(known())
  expect_identical(cb_readings(x <- .spec_titles(s$path)), 1L)
  expect_true(known())
  # the SPEC changed while it was read: not kept
  expect_error(.spec_titles_make(s$path, file.path(dirname(k), "x.rds"), "another"), "changed while it was read")
  expect_false(file.exists(file.path(dirname(k), "x.rds")))
  # the oldest go
  local_mocked_bindings(.spec_titles_max = 2L)
  old <- file.path(dirname(k), c("o1.rds", "o2.rds"))
  for (i in 1:2) {
    saveRDS(1, old[i])
    Sys.setFileTime(old[i], Sys.time() - 1000 * (3 - i))
  }
  .spec_titles_make(s$path, k, x$md5)
  expect_identical(file.exists(c(k, old)), c(TRUE, FALSE, TRUE))
})

test_that("the run's files are looked at each time: an RTF deleted, a program failed since are seen", {
  local_home()
  s <- cb_run("CB7")
  b <- "20260101_100000_report"
  st <- function() {
    r <- combine_batch_reports(s, b)
    r$state[match(c("DM", "VS"), r$output_id)]
  }
  expect_identical(st(), c("ok", "ok"))
  unlink(file.path(s$path, "runs", b, "output", "tfl", "DM.rtf"))
  expect_identical(st(), c("not made", "ok"))
  f <- file.path(s$path, "runs", b, "run.csv")
  r <- utils::read.csv(f, colClasses = "character")
  r$status[r$output_id == "VS"] <- "ERROR"
  utils::write.csv(r, f, row.names = FALSE)
  expect_identical(st(), c("not made", "failed"))
})

test_that("the two lists: the run's good reports chosen, in tflspec's order; the others not choosable", {
  rows <- data.frame(output_id = c("DM", "AE", "VS"), number = c("Table 14.1.1", "Table 14.3.1", "Table 14.3.4"),
                     title = c("Demographics", "Adverse Events", "Vital Signs"),
                     section = c("14.1", "14.3", "14.3"), state = c("ok", "failed", "ok"), in_set = TRUE,
                     stringsAsFactors = FALSE)
  h <- as.character(.combine_panes(rows, sets = list(Safety = c("AE", "VS"))))
  right <- sub(".*id=\"cmb_right\"", "", h)
  left <- sub("id=\"cmb_right\".*", "", h)
  expect_true(regexpr("data-id=\"DM\"", right) < regexpr("data-id=\"VS\"", right))
  expect_false(grepl("data-id=\"AE\"", right))
  expect_match(left, "rp-cmb-item disabled\" data-id=\"AE\"")
  expect_match(left, "failed in the run", fixed = TRUE)
  # the set and the section pickers, the filter's text
  expect_match(h, "<option value=\"Safety\">Safety</option>", fixed = TRUE)
  expect_match(h, "<option value=\"14.3\">14.3</option>", fixed = TRUE)
  expect_match(h, "data-text=\"dm table 14.1.1 demographics 14.1\"", fixed = TRUE)
  expect_match(h, "rpCmb", fixed = TRUE)
  # each list its own filter
  expect_match(left, "id=\"cmb_q\"", fixed = TRUE)
  expect_match(sub(".*id=\"cmb_count\"", "", h), "id=\"cmb_rq\"", fixed = TRUE)
  # a field of the options: its label on its left
  f <- as.character(.combine_field("batch_combine_book_page", "Format", "Page {AUTO_PAGE}", "15rem"))
  expect_true(regexpr("<label for=\"batch_combine_book_page\"", f) < regexpr("<input id=\"batch_combine_book_page\"", f))
})

test_that("the Runs tab's dialog: what is kept is shown with it, no SPEC read and no process; Combine sends the right list's order", {
  local_home()
  s <- cb_study("CB4")
  for (id in c("DM", "VS", "AE")) writeLines("x <- 1", file.path(s$path, "programs", "tfl", paste0(id, ".R")))
  b <- "20260101_100000_report"
  fake_run(s$path, b, ids = c("DM", "VS", "AE"), status = c("OK", "OK", "Error"),
           files = list("output/tfl/DM.rtf" = cb_rtf("Demographics"),
                        "output/tfl/VS.rtf" = cb_rtf("Vital Signs")))
  # a report the run was asked for and left out
  cat("Not run  : AE\n", file = file.path(s$path, "runs", b, "batch.txt"), append = TRUE)
  s <- open_study(s$path)
  .spec_titles(s$path)
  said <- list()
  testthat::local_mocked_bindings(showNotification = function(ui, ..., type = "default") {
    said[[length(said) + 1L]] <<- list(text = paste(as.character(ui), collapse = ""), type = type)
    invisible("id")
  }, .package = "shiny")
  # (the combining has ended when the app first looks, as a slow machine has
  # it: the app takes the result itself, whenever it comes)
  start <- .combine_bg_start
  result <- .combine_bg_result
  taken <- list()
  testthat::local_mocked_bindings(.combine_bg_start = function(...) {
    key <- start(...)
    .combine_jobs[[key]]$px$wait(180000)
    key
  }, .combine_bg_result = function(key) {
    r <- result(key)
    if (!is.null(r)) taken[[length(taken) + 1L]] <<- r
    r
  })
  shown <- NULL
  local_mocked_bindings(showModal = function(ui, session) shown <<- as.character(ui), .package = "shiny")
  jobs <- 0L
  job <- .combine_job
  local_mocked_bindings(.combine_job = function(...) {
    jobs <<- jobs + 1L
    job(...)
  })
  shiny::testServer(server_for("CB4"), {
    expect_identical(cb_readings(session$setInputs(batch_combine = 1)), 0L)
    expect_identical(jobs, 0L)
    h <- paste(shown, collapse = "")
    expect_no_match(h, "id=\"batch_combine_ok\"[^>]*disabled")
    expect_match(h, "class=\"rp-cmb-room\"", fixed = TRUE)
    expect_match(h, "id=\"cmb_right\"", fixed = TRUE)
    expect_match(h, "AE", fixed = TRUE)
    # (the made-up run keeps no copy of its SPEC: said above the lists)
    expect_match(h, "no copy of its SPEC", fixed = TRUE)
    # the order the page sends
    session$setInputs(batch_combine_ids = list(ids = list("VS", "DM")))
    expect_length(taken, 1L)
    expect_null(taken[[1L]]$error)
    expect_identical(taken[[1L]]$included$output_id, c("VS", "DM"))
    expect_match(said[[length(said)]]$text, "2 reports in combined.rtf. 1 report(s) left out of the run: AE.", fixed = TRUE)
    expect_identical(said[[length(said)]]$type, "warning")
    # (and the job forgotten)
    expect_length(grep(paste0(" ", b, "$"), ls(.combine_jobs)), 0L)
  })
  expect_true(grepl("batch_combine", paste(as.character(app_ui()), collapse = "")))
})

test_that("the Runs tab's dialog with nothing kept: Combine can't be pressed till the lists are there; one process reads the SPEC", {
  # (covr writes what each process ran into the library: the package counts as
  # changed then, and what was kept is rightly made again)
  skip_on_covr()
  local_home()
  s <- cb_run("CB8")
  shown <- NULL
  local_mocked_bindings(showModal = function(ui, session) shown <<- as.character(ui), .package = "shiny")
  jobs <- character()
  job <- .combine_job
  local_mocked_bindings(.combine_job = function(key, ...) {
    jobs <<- c(jobs, key)
    job(key, ...)
  })
  # (held as if a run had just started and its titles were still being made)
  go <- withr::local_tempfile()
  hold <- withr::local_tempfile(lines = sprintf("while (!file.exists(%s)) Sys.sleep(0.05)",
                                                deparse(normalizePath(go, "/", mustWork = FALSE))))
  withr::with_envvar(c(R_PROFILE = hold), .spec_titles_ahead(s$path))
  shiny::testServer(server_for("CB8"), {
    session$setInputs(batch_combine = 1)
    expect_match(paste(shown, collapse = ""), "id=\"batch_combine_ok\"[^>]*disabled")
    # (its styles and the lists' room are there from the start: nothing moves when they come)
    expect_match(paste(shown, collapse = ""), "<style>[^<]*[.]rp-cmb-opts")
    expect_match(paste(shown, collapse = ""), "rp-cmb-room[^>]*id=\"batch_combine_list\"")
    expect_match(paste(as.character(output$batch_combine_list$html), collapse = ""), "spinner-border")
    expect_length(jobs, 1L)
    # (closed meanwhile: its result is no one's; pressed again, the same process is waited for)
    expect_match(paste(shown, collapse = ""), "batch_combine_closed", fixed = TRUE)
    session$setInputs(batch_combine_closed = 1)
    expect_null(output$batch_combine_list)
    session$setInputs(batch_combine = 2)
    expect_length(jobs, 1L)
    file.create(go)
    .combine_jobs[[jobs]]$px$wait(180000)
    session$elapse(1000)
    h <- paste(as.character(output$batch_combine_list$html), collapse = "")
    expect_match(h, "id=\"cmb_right\"", fixed = TRUE)
    expect_match(h, "disabled = false", fixed = TRUE)
    expect_length(jobs, 1L)
  })
})

test_that("a table whose analysis failed in the run is \"failed\" here as it is an error in the report list, and so is a figure that reads its ARD", {
  local_home()
  p <- new_planner()
  p <- add_output(p, "T-1", type = "table")
  p <- add_output(p, "T-2", type = "table")
  p <- add_output(p, "F-1", type = "figure")
  for (id in c("T-1", "T-2")) {
    p <- set_ard_rows(p, "analyses", id, data.frame(analysis_id = "N", method = "categorical", data = "adsl"))
  }
  p <- set_fig_ard_source(p, "F-1", "table:T-1")
  s <- new_study("CBE", planner = p)
  for (d in c("tfl", "ard")) for (id in c("T-1", "T-2", "F-1")) {
    writeLines("x <- 1", file.path(s$path, "programs", d, paste0(id, ".R")))
  }
  # the run as the runner leaves it: every report's program ended well, T-1's
  # ARD has the condition of an analysis that failed (its ard row: ERROR)
  add_ard <- function(dir, ids, status) {
    f <- file.path(dir, "run.csv")
    r <- utils::read.csv(f, colClasses = "character")
    a <- r[rep(1L, length(ids)), ]
    a$part <- "ard"
    a$program <- file.path("programs", "ard", paste0(ids, ".R"))
    a$output_id <- ids
    a$status <- status
    a$note <- ifelse(status == "OK", "", "a made-up failure")
    a$md5 <- unname(tools::md5sum(file.path(s$path, a$program)))
    utils::write.csv(rbind(a, r), f, row.names = FALSE)
  }
  run <- function(b, finished) fake_run(s$path, b, ids = c("T-1", "T-2", "F-1"), finished = finished, files = list(
    "output/tfl/T-1.rtf" = cb_rtf("One"), "output/tfl/T-2.rtf" = cb_rtf("Two"), "output/tfl/F-1.rtf" = cb_rtf("Three")))
  now <- Sys.time()
  b1 <- "20260101_100000_all"
  add_ard(run(b1, now + 2), c("T-1", "T-2"), c("ERROR", "OK"))
  st <- function(b) {
    r <- combine_batch_reports(open_study(s$path), b)
    stats::setNames(r$state, r$output_id)[c("T-1", "T-2", "F-1")]
  }
  expect_identical(unname(st(b1)), c("failed", "ok", "failed"))
  # combined with none named: the good one alone, the others said
  res <- combine_batch(open_study(s$path), b1)
  expect_identical(res$included$output_id, "T-2")
  # the report list says the same of the same run
  s2 <- open_study(s$path)
  d <- study_status(s2)
  err <- d$output_id[d$status == "error"]
  expect_true(all(c("T-1", "F-1") %in% err))
  expect_identical(d$error[d$output_id == "F-1"], "a made-up failure")
  l <- .report_rows(s2$planner, .ard_status(s2, "run"), .report_run_light(s2))
  expect_identical(l$state[match(c("T-1", "F-1"), l$output_id)], c("error", "error"))
  # a run of the reports alone, after it: the ARD they print is that one
  b2 <- "20260101_110000_report"
  run(b2, now + 60)
  expect_identical(unname(st(b2)), c("failed", "ok", "failed"))
  # the first run is not judged by a later one
  b3 <- "20260101_120000_all"
  add_ard(run(b3, now + 120), c("T-1", "T-2"), c("OK", "ERROR"))
  expect_identical(unname(st(b3)), c("ok", "failed", "ok"))
  expect_identical(unname(st(b1)), c("failed", "ok", "failed"))
})
