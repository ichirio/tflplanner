# Nothing one subject alone has goes to the AI (6-6-4-3-2): whole requests as
# they are sent -- the first, the repair of a bad draft, the review of what was
# built, the mending of one report -- to the stand-in transport, searched for
# every word of the data that one subject has.  A made-up study: a free text few
# have, a rare category, an event one subject had, a factor with 320 levels,
# results in AVALC, a figure and a table by subject.  Each such word made here
# has "zqx" in it; those the sample data have themselves are looked for too.

whole_data <- function(d) {
  f <- function(n) file.path(d, "adam", paste0(n, ".xpt"))
  rd <- function(n) as.data.frame(haven::read_xpt(f(n)))
  sl <- rd("adsl")
  saf <- which(sl$SAFFL == "Y")
  sl$RACE[saf[7]] <- "ZQX ISLANDER"
  sl$DTHCAUSP <- ""
  sl$DTHCAUSP[saf[c(5, 9)]] <- c("Drowned in zqx lake", "Fell off zqx ladder")
  attr(sl$DTHCAUSP, "label") <- "Specify Cause of Death"
  # (no label says so, and a running number stands beside it)
  sl$OCCUR <- ""
  sl$OCCUR[saf[1:4]] <- paste("zqx words", 1:4)
  sl$OCCURN <- NA_real_
  sl$OCCURN[saf[1:4]] <- 1:4
  haven::write_xpt(sl, f("adsl"))
  ae <- rd("adae")
  i <- which(ae$TRTEMFL == "Y")[c(3, 40)]
  ae$AEDECOD[i[1]] <- "Zqx sock allergy"
  ae$AETERM <- paste("zqx term", match(ae$USUBJID, unique(ae$USUBJID)))
  haven::write_xpt(ae, f("adae"))
  lb <- rd("adlb")
  lb$AVALC <- "Normal"
  one <- !duplicated(lb$USUBJID)
  lb$AVALC[which(one)[1:9]] <- c("zqx hemolysed", "917.35 zqx", paste("zqx result", 1:7))
  haven::write_xpt(lb, f("adlb"))
  # (two notes a subject: 320 levels)
  note <- data.frame(USUBJID = rep(sl$USUBJID, each = 2)[1:320])
  note$NOTE <- factor(sprintf("zqx note %03d", 1:320))
  saveRDS(note, file.path(d, "adam", "adnote.rds"))
  list(sl, ae, lb, note)
}

# The words of the data that one subject alone has, found without the package's rule
# (AVISIT has its code, AVISITN: the visits are the study's, also a late one that one subject reached)
whole_words <- function(data) {
  of <- function(d, k) unlist(lapply(setdiff(names(d), c("USUBJID", "SUBJID", "AVISIT")), function(v) {
    x <- as.character(d[[v]])
    if (is.numeric(d[[v]]) || inherits(d[[v]], "Date")) return(NULL)
    n <- tapply(d$USUBJID, x, function(u) length(unique(u)))
    names(n)[if (k == 1L) n == 1L else n > 1L]
  }), use.names = FALSE)
  w <- setdiff(unlist(lapply(data, of, 1L)), unlist(lapply(data, of, 2L)))
  w[nchar(w) >= 6L & grepl("[A-Za-z]{4}", w)]
}

whole_figure <- function() {
  c("spec_version: 3", "id: F-14-2-2", "kind: figure", "label: Best Change by Subject",
    "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
    "analysis:",
    "  - {id: BEST, method: continuous, dataset: ADLB, population: SAF, where: !r 'PARAMCD == \"ALT\" & AVISITN == 1', by: [TRT01A, USUBJID], variables: [CHG], statistics: [mean]}",
    "content:",
    "  - ggplot:",
    "      data: !r 'dplyr::mutate(ard_stats(ard, \"BEST\", stats = \"mean\"), n = dplyr::row_number(), who = paste(\"zqx man of\", n))'",
    "      mapping: {x: n, \"y\": mean, fill: who}",
    "  - geom_col: {}",
    "  - labs: {subtitle: \"One bar a subject\"}",
    "  - rtfplot: {render_dpi: 60}")
}
whole_table <- function() {
  c("spec_version: 3", "id: T-14-3-5", "kind: table", "label: Mean ALT of Each Subject",
    "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
    "analysis:",
    "  - {id: M, method: continuous, dataset: ADLB, population: SAF, where: !r 'PARAMCD == \"ALT\" & ABLFL == \"Y\"', by: [TRT01A, USUBJID], variables: [AVAL], statistics: [mean]}",
    "content:",
    "  - table_plan: {cols: TRT01A, rows: {subject: USUBJID}}",
    "  - plan_cells: {continuous: {Mean: '{mean:.1f}'}}")
}

test_that("whole requests -- first, repair, review, mending -- hold nothing one subject alone has", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("ggplot2")
  d <- api_study()
  local_api_run_home()
  data <- whole_data(d)
  y <- yaml::read_yaml(file.path(d, "study.yml"))
  y$ai$review <- NULL
  write_study_yml(d, y)
  book <- system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner")
  suppressMessages(utils::capture.output(tfl_ai_prepare(d, book, adam = "adam", quiet = TRUE, size = 3L, unit = "toc", overwrite = TRUE)))
  # (as in api_study(): the good drafts name no set)
  toc <- file.path(d, "spec", "toc.yml")
  writeLines(grep("^    population: ", readLines(toc, encoding = "UTF-8"), value = TRUE, invert = TRUE), toc)
  good <- api_study_cache$good
  # (a code list that lacks the rare category: the build stops and names it)
  race <- sub("codelists:\n", "codelists:\n  RACE:\n    - value: WHITE\n      label: White\n", good[["T-14-1-1"]], fixed = TRUE)
  same <- api_reply("<questions></questions><summary>nothing differs</summary>")
  one <- function(id, yml) api_reply(draft_reply(id, paste(yml, collapse = "\n")))
  seen <- local_api_mock(list(
    `demographics-1` = list(one("T-14-1-1", race), one("T-14-1-1", good[["T-14-1-1"]]), same),
    `ae-1` = list(one("T-14-3-1", good[["T-14-3-1"]]), same),
    `labs-1` = list(one("T-14-3-5", whole_table()), same),
    `figure-1` = list(one("F-14-2-2", whole_figure()), same)))
  res <- suppressWarnings(suppressMessages(tfl_ai_api_run(d, requests = c("demographics-1", "ae-1", "labs-1", "figure-1"),
                                                          connection = "claude")))
  # each was built and reviewed: what is searched is there
  expect_identical(res$status, rep("ok", 4L))
  expect_identical(res$rounds, c(3L, 2L, 2L, 2L))
  texts <- function(x) if (is.list(x)) unlist(lapply(x, texts), use.names = FALSE) else if (is.character(x)) x
  body <- function(i) paste(texts(seen$bodies[[i]]), collapse = "\n")
  expect_length(seen$bodies, 9L)
  expect_match(body(2), "RACE has values its code list does not", fixed = TRUE)
  expect_match(body(3), "Race, n (%)", fixed = TRUE)
  expect_match(body(5), "Subjects with at least one TEAE", fixed = TRUE)
  # a category one subject has: its row stays, its name does not
  expect_match(body(3), "(one subject's value) | ", fixed = TRUE)
  expect_match(body(5), "(one subject's value) | ", fixed = TRUE)
  # a table and a figure by subject: counts, no row, no picture, no axis value
  expect_match(body(7), .ai_rows_hidden, fixed = TRUE)
  expect_match(body(9), .ai_no_picture, fixed = TRUE)
  expect_match(body(9), "y axis: range not given", fixed = TRUE)
  expect_match(body(9), "labels of the data not shown", fixed = TRUE)
  type <- function(x) if (is.list(x)) c(if (is.character(x$type)) x$type, unlist(lapply(x, type)))
  expect_false("image" %in% unlist(lapply(seen$bodies, type)))

  # the mending of one report: the check's sentence on a wrong value
  n <- length(seen$bodies)
  f <- file.path(d, "ai", "spec", "outputs", "T-14-3-1.yml")
  writeLines(sub("TRTEMFL == \"Y\"", "TRTEMFL == \"Y\" & AETERM == \"COVID-19\"", readLines(f), fixed = TRUE), f)
  testthat::local_mocked_bindings(.ai_api_job_spawn = function(log, study_dir) list(get_pid = function() NA_integer_),
                                  .record_run = function(...) NULL)
  tfl_ai_api_study_connection_set(d, "claude")
  j <- suppressMessages(tfl_ai_api_start(d, fix = "T-14-3-1"))
  suppressWarnings(suppressMessages(.ai_api_job_main(j$log_dir)))
  expect_gt(length(seen$bodies), n)
  expect_match(body(n + 1L), "have no \"COVID-19\". The values there are ", fixed = TRUE)

  # what the study's own files say -- the shell, the drafts, the prompts -- is no finding
  own <- list.files(file.path(d, "ai"), "[.](md|ya?ml)$", recursive = TRUE, full.names = TRUE)
  own <- own[!grepl("adam_summary|status|/repairs/|/output/|/[.]backup/|/api/", own)]
  own <- paste(unlist(lapply(own, readLines, warn = FALSE, encoding = "UTF-8")), collapse = "\n")
  expect_no_match(own, "zqx words|zqx term|sock allergy", ignore.case = TRUE)
  words <- whole_words(data)
  expect_gt(sum(grepl("zqx", words, ignore.case = TRUE)), 340L)
  words <- words[!vapply(words, grepl, NA, x = own, fixed = TRUE)]
  for (i in seq_along(seen$bodies)) {
    text <- body(i)
    expect_identical(words[vapply(words, grepl, NA, x = text, fixed = TRUE, ignore.case = FALSE)], character(), info = paste("body", i))
    # (the figure's draft is the AI's own text: it has the word it writes)
    expect_no_match(gsub("paste(\"zqx man of\", n)", "", text, fixed = TRUE), "zqx", ignore.case = TRUE)
  }
  # and what an agent reads under ai/: the status, the repairs, the facts, the build log
  files <- list.files(file.path(d, "ai"), recursive = TRUE, full.names = TRUE)
  files <- files[!grepl("[.](rtf|png|rds|xlsx)$|/spec/outputs/|/[.]backup/|/api/|F-14-2-2[.]R$", files)]
  for (p in files) {
    x <- paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    expect_no_match(gsub("paste(\"zqx man of\", n)", "", x, fixed = TRUE), "zqx", ignore.case = TRUE, info = basename(p))
  }
})

# The files a change replaced are kept in ai/.backup/ (an old ADaM summary there
# may list one person's values): made-up copies of every file a request may
# hold, each with a word of its own, and a picture.
backup_files <- function(d) {
  files <- c("adam_summary.md", "AGENTS.md", "agent_prompt.md", "decisions.md", "defaults.md", "questions-end.md", "study_facts.md",
             "templates.md", "instructions-table.md", "instructions-figure.md", "status.md", "progress.md", "knowledge/index.md",
             "docs/sap.md", "requests/index.md", "requests/demographics-1.md", "requests/figure-1.md", "repairs/demographics-1.md",
             "spec/outputs/T-14-1-1.yml", "spec/outputs/F-14-2-2.yml", "output/T-14-1-1.R", "output/F-14-2-2-facts.txt")
  for (at in c("20260101-000000", "20991231-235959", "20991231-235959-demographics-1", "20991231-235959-figure-1")) {
    for (f in file.path(d, "ai", ".backup", at, c(file.path("ai", files), files))) {
      dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
      writeLines(paste("# qkzbackup", basename(f)), f)
    }
    png <- file.path(d, "ai", ".backup", at, "ai", "output", "F-14-2-2.png")
    writeBin(charToRaw("qkzbackup picture"), png)
  }
}

test_that("no request, repair, review, mending or question holds a file of ai/.backup/", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("ggplot2")
  d <- ask_study()
  local_api_run_home()
  y <- yaml::read_yaml(file.path(d, "study.yml"))
  y$ai$review <- NULL
  write_study_yml(d, y)
  backup_files(d)
  # (the search finds what does go out: a word in the live decisions)
  cat("qkzlive\n", file = file.path(d, "ai", "decisions.md"), append = TRUE)
  texts <- function(x) if (is.list(x)) unlist(lapply(x, texts), use.names = FALSE) else if (is.character(x)) x
  of <- function(bodies) vapply(bodies, function(b) paste(texts(b), collapse = "\n"), "")
  # (a figure of summaries: its picture is sent)
  fig <- sub("by: [TRT01A, USUBJID]", "by: [TRT01A]", whole_figure(), fixed = TRUE)
  fig <- sub("One bar a subject", "One bar an arm", sub("qx man of", "arm", fig, fixed = TRUE), fixed = TRUE)
  fig <- paste(sub("by Subject", "by Arm", fig, fixed = TRUE), collapse = "\n")
  same <- api_reply("<questions></questions><summary>nothing differs</summary>")
  seen <- local_api_mock(list(
    `demographics-1` = list(api_reply(draft_reply("T-14-1-1", bad_yml("T-14-1-1"))),
                            api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])), same),
    `figure-1` = list(api_reply(draft_reply("F-14-2-2", fig)), same)))
  run <- function() suppressWarnings(suppressMessages(
    tfl_ai_api_run(d, requests = c("demographics-1", "figure-1"), connection = "claude")))
  expect_identical(run()$status, rep("ok", 2L))
  # the first, the repair, the review; the figure's first and its review, with the picture
  expect_length(seen$bodies, 5L)
  type <- function(x) if (is.list(x)) c(if (is.character(x$type)) x$type, unlist(lapply(x, type)))
  expect_true("image" %in% unlist(lapply(seen$bodies, type)))
  # sent once more, with the drafts there; the mending of one report
  run()
  testthat::local_mocked_bindings(.ai_api_job_spawn = function(log, study_dir) list(get_pid = function() NA_integer_),
                                  .record_run = function(...) NULL)
  tfl_ai_api_study_connection_set(d, "claude")
  for (id in c("T-14-1-1", "F-14-2-2")) {
    n <- length(seen$bodies)
    f <- file.path(d, "ai", "spec", "outputs", paste0(id, ".yml"))
    writeLines(sub("method: continuous", "method: nonsense_method", readLines(f, encoding = "UTF-8"), fixed = TRUE), f)
    j <- suppressMessages(tfl_ai_api_start(d, fix = id, instruction = "Look again."))
    suppressWarnings(suppressMessages(.ai_api_job_main(j$log_dir)))
    expect_gt(length(seen$bodies), n)
  }
  # a question to the AI
  asked <- ask_mock(list(api_reply("It is so.")))
  put_question(d, ask_question)
  tfl_ai_api_ask(d, "demographics-1:Q1", connection = "claude")
  expect_length(asked$bodies, 1L)
  # (a question takes the request, not the decisions)
  expect_true(all(grepl("qkzlive", of(seen$bodies), fixed = TRUE)))
  expect_match(of(asked$bodies), "=== FILE: requests/demographics-1.md ===", fixed = TRUE)
  sent <- of(c(seen$bodies, asked$bodies))
  for (w in c("qkzbackup", jsonlite::base64_enc(charToRaw("qkzbackup picture")))) {
    expect_identical(which(grepl(w, sent, fixed = TRUE)), integer(), info = w)
  }
  # nor what is written for an agent: the requests made anew, the files made again, the build
  suppressMessages(tfl_ai_refresh_agents(d))
  book <- system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner")
  suppressMessages(utils::capture.output(tfl_ai_prepare(d, book, adam = "adam", quiet = TRUE, size = 3L, unit = "toc", overwrite = TRUE)))
  suppressWarnings(suppressMessages(tfl_ai_run(d, rtf = FALSE)))
  files <- c(list.files(file.path(d, "ai"), recursive = TRUE, full.names = TRUE), list.files(file.path(d, "spec"), recursive = TRUE, full.names = TRUE))
  has <- vapply(files, function(f) length(grepRaw("qkzbackup", readBin(f, "raw", file.size(f)), fixed = TRUE)) > 0L, NA)
  expect_identical(basename(files[has]), character())
})

# A report that stops with a text that names a subject: the repair, the mending,
# ai/status.md and the logs of the send say how many, not who -- for ids with
# letters and for ids that are only numbers
test_that("a stop that names subjects reaches the AI, and the files under ai/, without them", {
  skip_on_cran()
  skip_if_not_installed("haven")
  local_api_run_home()
  texts <- function(x) if (is.list(x)) unlist(lapply(x, texts), use.names = FALSE) else if (is.character(x)) x
  for (kind in c("number", "text")) {
    d <- api_study()
    f <- file.path(d, "adam", "adsl.xpt")
    was <- unique(haven::read_xpt(f)$USUBJID)
    now <- if (kind == "number") as.character(1000 + seq_along(was)) else sprintf("DMY-001-205-%04d", seq_along(was))
    for (f in list.files(file.path(d, "adam"), full.names = TRUE)) {
      x <- as.data.frame(haven::read_xpt(f))
      x$USUBJID <- now[match(x$USUBJID, was)]
      if (!is.null(x$SUBJID)) x$SUBJID <- sub("^.*-", "", x$USUBJID)
      # (two records of the best response for two subjects)
      if (basename(f) == "adrs.xpt") x <- rbind(x, x[x$PARAMCD == "BOR", ][1:2, ])
      haven::write_xpt(x, f)
    }
    series <- list.files(d, "^page_standard.yml$", recursive = TRUE, full.names = TRUE)
    file.copy(list.files(file.path(tflspec::tfl_series_dir("tflspec_v1"), "templates"), full.names = TRUE), dirname(series[1L]))
    yml <- c("spec_version: 3", "id: T-14-2-1", "kind: table", "label: Objective Response",
             "template: {name: tflspec_v1/t_response, population: ITT, param: BOR, by: TRT01P}")
    seen <- local_api_mock(list(`efficacy-1` = list(api_reply(draft_reply("T-14-2-1", paste(yml, collapse = "\n"))))))
    suppressWarnings(suppressMessages(tfl_ai_api_run(d, requests = "efficacy-1", connection = "claude")))
    sent <- vapply(seen$bodies, function(b) paste(texts(b), collapse = "\n"), "")
    expect_gt(length(sent), 1L)
    expect_match(sent[2L], "2 subjects have more than one record of BOR (the first: <subject>)", fixed = TRUE)
    # the mending, with a text of each kind the check's screen may hold
    tfl_ai_api_study_connection_set(d, "claude")
    who <- now[1:3]
    said <- paste0("subjects ", who[1L], ", ", who[2L], " and ", who[3L], " have no baseline\n  cell        : rowlabel = '", who[1L], "', column 'A'")
    x <- tfl_ai_api_start(d, fix = "T-14-2-1", findings = said, dry_run = TRUE)$text
    expect_match(x, "subjects <3 subjects> have no baseline", fixed = TRUE)
    expect_match(x, "rowlabel = '<subject>', column 'A'", fixed = TRUE)
    files <- list.files(file.path(d, "ai"), "[.](md|txt|yml|log|csv|json)$", recursive = TRUE, full.names = TRUE)
    wrote <- vapply(files, function(p) paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), "")
    expect_match(wrote[basename(files) == "status.md"], "(the first: <subject>)", fixed = TRUE)
    rx <- if (kind == "number") "(?<![0-9A-Za-z.,])1(00[1-9]|0[1-9][0-9]|1[0-9][0-9]|200)(?![0-9A-Za-z])" else "DMY-001-205-[0-9]{4}"
    expect_identical(which(grepl(rx, c(sent, x), perl = TRUE)), integer(), info = kind)
    expect_identical(basename(files[grepl(rx, wrote, perl = TRUE)]), character(), info = kind)
  }
})
