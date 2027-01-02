# tfl_ai_prepare(unit = "toc", size = 3L) and tfl_ai_run(): the study folder as a
# coding agent's work: the drafts checked and built, the status written

agent_study <- function(root, adam_inside = FALSE) {
  ad <- if (adam_inside) file.path(root, "study", "adam") else file.path(root, "adam")
  dir.create(ad, recursive = TRUE, showWarnings = FALSE)
  for (x in c("adsl", "adae", "adrs", "adlb", "adtte")) {
    df <- getExportedValue("tflspec", x)
    for (v in names(df)) if (is.factor(df[[v]])) df[[v]] <- as.character(df[[v]])
    haven::write_xpt(df, file.path(ad, paste0(x, ".xpt")))
  }
  normalizePath(ad, winslash = "/")
}
ex_book <- function() system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner")

test_that("the agent's files: AGENTS.md, run.R, decisions; toc.yml; the paths; the first message", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  ad <- agent_study(root)
  copy_init_series(d)
  r <- tfl_ai_prepare(unit = "toc", d, ex_book(), adam = ad, quiet = TRUE)
  expect_false("mode" %in% names(r))
  # the default: one report a request, named after the report
  expect_identical(r$requests$request, c("T-14-1-1", "T-14-3-1", "T-14-3-5", "T-14-2-1", "F-14-2-2"))
  have <- c("AGENTS.md", ".github/copilot-instructions.md", "run.R",
            "ai/decisions.md", "spec/toc.yml")
  expect_true(all(have %in% r$files))
  expect_true(all(file.exists(file.path(d, have))))
  expect_true(dir.exists(file.path(d, "ai", "spec", "outputs")))
  expect_false(dir.exists(file.path(d, "ai", "answers")))
  expect_false(file.exists(file.path(d, "ai", "requests", "00-instructions.md")))
  ag <- readLines(file.path(d, "ai", "AGENTS.md"), encoding = "UTF-8")
  expect_identical(readLines(file.path(d, ".github", "copilot-instructions.md"), encoding = "UTF-8"), readLines(file.path(d, "AGENTS.md"), encoding = "UTF-8"))
  for (k in c("<!-- tflspec route: spec -->", "`decisions.md`", "questions-end.md",
              "`spec/outputs/<id>.yml`")) {
    expect_true(any(grepl(k, ag, fixed = TRUE)), info = k)
  }
  # the agent builds each request and checks it itself (#512, #598), from the
  # study folder, as deep as the kind's level: figures 3, tables 2, listings 1
  expect_true("## Build and check: each report, yourself" %in% ag)
  # (the agent's workspace is ai/: it runs ../run.R from there, and the
  # `../` rule has that one exception; the person's command stays run.R)
  expect_true(any(grepl("`Rscript ../run.R <request>`, run from this folder (`ai/`", ag, fixed = TRUE)))
  expect_true(any(grepl("Run only `Rscript ../run.R <request>`", ag, fixed = TRUE)))
  expect_true(any(grepl("except to run `../run.R` as *Build and check* says", ag, fixed = TRUE)))
  expect_true(any(grepl("run.R rewrites each draft in a normal form after a build", ag, fixed = TRUE)))
  expect_false(any(grepl("`Rscript run.R <request>` from the study folder", ag, fixed = TRUE)))
  # (the rule "run only run.R" is said once, in Never; not twice)
  expect_identical(sum(grepl("only `Rscript ../run.R <request>`", ag, fixed = TRUE)), 1L)
  expect_false(any(grepl("Before it, write", ag, fixed = TRUE)))
  # (building on: the agent runs run.R for a request, so nothing says it runs nothing)
  expect_true(.ai_build_on(d))
  expect_false(any(grepl("You cannot run the check yourself", ag, fixed = TRUE)))
  expect_true(any(grepl("You build and check each request yourself", ag, fixed = TRUE)))
  expect_match(.ai_agent_prompt("s", build = TRUE), "run only `Rscript ../run.R <request>`", fixed = TRUE)
  expect_false(grepl("run nothing", .ai_agent_prompt("s", build = TRUE), fixed = TRUE))
  hd <- paste(.ai_agent_request_head("T-14-1-1", "T-14-1-1", build = TRUE), collapse = " ")
  expect_match(hd, "run only `Rscript ../run.R T-14-1-1`", fixed = TRUE)
  expect_false(grepl("run nothing", hd, fixed = TRUE))
  expect_match(paste(readLines(file.path(d, "run.R")), collapse = " "),
               "the agent runs it only for a request it built", fixed = TRUE)
  expect_identical(which(ag == "## Build and check: each report, yourself") < which(ag == "## Before you stop"),
                   TRUE)
  expect_true("- Figures: level **3** -- the check, the program, the facts and the output." %in% ag)
  expect_true(any(startsWith(ag, "- Tables: level **2** -- the check, the program and the facts (and the pages")))
  expect_true("- Listings: level **1** -- the check and the program." %in% ag)
  # study.yml's ai: review, kind by kind (the others as before); none: the
  # person's check
  sy <- readLines(file.path(d, "study.yml"), encoding = "UTF-8")
  y <- yaml::read_yaml(file.path(d, "study.yml"))
  y$ai$review <- list(listing = "none", table = 3L)
  write_study_yml(d, y)
  .ai_agent_files(d, overwrite = TRUE)
  ag1 <- readLines(file.path(d, "ai", "AGENTS.md"), encoding = "UTF-8")
  expect_true("- Figures: level **3** -- the check, the program, the facts and the output." %in% ag1)
  expect_true("- Tables: level **3** -- the check, the program, the facts and the output." %in% ag1)
  expect_true("- Listings: not built by you (the person runs the check)." %in% ag1)
  y$ai$review <- "none"
  write_study_yml(d, y)
  .ai_agent_files(d, overwrite = TRUE)
  ag0 <- readLines(file.path(d, "ai", "AGENTS.md"), encoding = "UTF-8")
  expect_false("## Build and check: each report, yourself" %in% ag0)
  expect_true(any(grepl("Do not run `run.R`.", ag0, fixed = TRUE)))
  # (review none everywhere: the agent runs nothing -- the old text everywhere)
  expect_true(any(grepl("You cannot run the check yourself", ag0, fixed = TRUE)))
  expect_false(.ai_build_on(d))
  expect_match(.ai_agent_prompt("s", build = FALSE), "run nothing, install nothing", fixed = TRUE)
  expect_match(paste(.ai_agent_request_head("r1", "T-1", build = FALSE), collapse = " "),
               "run nothing", fixed = TRUE)
  expect_match(paste(readLines(file.path(d, "run.R")), collapse = " "), "the person runs it; the agent does not",
               fixed = TRUE)
  expect_false(any(grepl("{{", readLines(file.path(d, "run.R")), fixed = TRUE)))
  # review none: nothing sends the agent to build, check or run ../run.R, and the
  # batch posts nothing from ai/defaults.md (only run.R writes it)
  expect_false(any(grepl("Build and check", ag0, fixed = TRUE)))
  expect_false(any(grepl("../run.R", ag0, fixed = TRUE)))
  expect_false(any(grepl("build and check", ag0, fixed = TRUE)))
  expect_false(any(grepl("{{", ag0, fixed = TRUE)))
  expect_true(any(grepl("no list of the defaults you chose yourself", ag0, fixed = TRUE)))
  expect_true(any(grepl("Do not build or check them", ag0, fixed = TRUE)))
  for (run in c("one", "batch")) {
    p0 <- .ai_agent_prompt("s", run = run, build = FALSE)
    expect_false(grepl("build", p0, fixed = TRUE), info = run)
    expect_match(.ai_agent_prompt("s", run = run, build = TRUE), "build and check", fixed = TRUE)
  }
  # (review on: the defaults of ai/defaults.md are posted, and ai/reference/ is
  # a common file only when the study has one)
  y$ai$review <- NULL
  write_study_yml(d, y)
  .ai_agent_files(d, overwrite = TRUE)
  ag2 <- readLines(file.path(d, "ai", "AGENTS.md"), encoding = "UTF-8")
  expect_true(any(grepl("Build and check only the reworked requests", ag2, fixed = TRUE)))
  expect_true(any(grepl("from the first section of", ag2, fixed = TRUE)))
  expect_true(any(grepl("`study_facts.md` and", ag2, fixed = TRUE)))
  expect_false(any(grepl("reference/", ag2, fixed = TRUE)))
  dir.create(file.path(d, "ai", "reference"))
  writeLines("# conventions", file.path(d, "ai", "reference", "conventions.md"))
  .ai_agent_files(d, overwrite = TRUE)
  ag3 <- readLines(file.path(d, "ai", "AGENTS.md"), encoding = "UTF-8")
  expect_true(any(grepl("`study_facts.md`, `reference/` and", ag3, fixed = TRUE)))
  unlink(file.path(d, "ai", "reference"), recursive = TRUE)
  y$ai$review <- "none"
  write_study_yml(d, y)
  y$ai$review <- list(table = 4L)
  write_study_yml(d, y)
  expect_error(.ai_agent_files(d, overwrite = TRUE), "table is 0 to 3, or none; not 4")
  write_study_yml(d, sy)
  .ai_agent_files(d, overwrite = TRUE)
  expect_false(any(grepl("{{", ag, fixed = TRUE)))
  # the first message: the first two requests, then a stop
  expect_true(is.character(r$agent_prompt) && length(r$agent_prompt) == 1L)
  expect_match(r$agent_prompt, "Process each request on its own", fixed = TRUE)
  expect_match(r$agent_prompt, "ask me here, in English,", fixed = TRUE)
  expect_match(r$agent_prompt, "write its drafts", fixed = TRUE)
  rq1 <- paste(readLines(file.path(d, r$requests$file[1L]), encoding = "UTF-8"), collapse = " ")
  expect_match(rq1, "run only `Rscript ../run.R T-14-1-1`", fixed = TRUE)
  expect_match(r$agent_prompt, "review each draft against the list under \"Before you stop\"", fixed = TRUE)
  ag <- paste(readLines(file.path(d, "ai", "AGENTS.md"), encoding = "UTF-8"), collapse = "\n")
  expect_match(ag, "## Before you stop", fixed = TRUE)
  expect_match(ag, "defines a derived timepoint or population", fixed = TRUE)
  # one message: go on from progress.md, one request then the menu
  expect_match(r$agent_prompt, "Go on from progress.md", fixed = TRUE)
  expect_match(r$agent_prompt, "\"continue\" or c", fixed = TRUE)
  expect_identical(readLines(file.path(d, "ai", "agent_prompt.md"), warn = FALSE), r$agent_prompt)
  # the common instructions in ai/, the study folder's own AGENTS.md pointing to them
  root_ag <- readLines(file.path(d, "AGENTS.md"), warn = FALSE, encoding = "UTF-8")
  expect_true(any(grepl("Read `ai/AGENTS.md` first", root_ag, fixed = TRUE)))
  expect_identical(root_ag, readLines(file.path(d, ".github", "copilot-instructions.md"), warn = FALSE, encoding = "UTF-8"))
  ai_ag <- readLines(file.path(d, "ai", "AGENTS.md"), warn = FALSE, encoding = "UTF-8")
  expect_true(any(grepl("## Stopping and going on", ai_ag, fixed = TRUE)))
  expect_false(any(grepl("{{", ai_ag, fixed = TRUE)))
  # each request starts with the agent's head
  req1 <- readLines(file.path(d, r$requests$file[1L]), encoding = "UTF-8")
  expect_identical(req1[1L], "<!-- tflspec: agent -->")
  expect_match(req1[2L], "> **For the agent**", fixed = TRUE)
  expect_match(req1[2L], sprintf("`spec/outputs/%s.yml`", r$requests$request[1L]), fixed = TRUE)
  expect_identical(r$agent_files, character())
  for (f in c("ai/instructions-table.md", "ai/instructions-figure.md", "ai/templates.md")) {
    expect_true(file.exists(file.path(d, f)), info = f)
  }
  expect_identical(tfl_ai_requests(d)$chars, r$requests$chars)
  # tflplanner's places, and its TOC
  st <- yaml::read_yaml(file.path(d, "study.yml"))
  expect_identical(st$settings$output_path, "output/tfl")
  expect_identical(st$settings$program_dir, "programs/tfl")
  toc <- yaml::read_yaml(file.path(d, "spec", "toc.yml"))$outputs
  expect_identical(vapply(toc, `[[`, "", "id"), r$toc$toc_id)
  expect_identical(toc[[1L]]$section, "14.1")
  expect_true(all(vapply(toc, function(e) !is.null(e$population), NA)))
  expect_true(any(grepl("VS Code", r$next_steps, fixed = TRUE)))
  expect_length(r$hint, 0L)
})

test_that("the ADaM inside the study folder is fine", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  agent_study(root, adam_inside = TRUE)
  copy_init_series(d)
  r <- tfl_ai_prepare(unit = "toc", d, ex_book(), adam = "adam", quiet = TRUE, size = 3L)
  expect_length(r$hint, 0L)
  expect_true(file.exists(file.path(d, "ai", "AGENTS.md")))
})

test_that("tfl_ai_run(): the RTFs, ai/status.md; a second prepare keeps the decisions", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  ad <- agent_study(root)
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, ex_book(), adam = ad, quiet = TRUE, size = 3L)
  ai_drafts_from_fixtures(d)
  res <- suppressMessages(tfl_ai_run(d))
  rp <- res$reports
  expect_true(all(file.exists(file.path(d, rp$rtf))))
  # (a new study: the AI's drafts and their RTF apart, ai/)
  expect_true(all(startsWith(rp$rtf, "ai/output/tfl/")))
  status <- readLines(file.path(d, "ai", "status.md"), encoding = "UTF-8")
  expect_true(any(grepl("5 of 5 reports have an RTF", status, fixed = TRUE)))
  # a second prepare keeps the decisions
  writeLines(c(readLines(file.path(d, "ai", "decisions.md")), "- Q1 (T-14-1-1): TRT01P"),
             file.path(d, "ai", "decisions.md"))
  dec <- readLines(file.path(d, "ai", "decisions.md"))
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, ex_book(), adam = ad, quiet = TRUE, size = 3L, overwrite = TRUE)
  expect_identical(readLines(file.path(d, "ai", "decisions.md")), dec)
})

test_that("tfl_ai_run() keeps ai/progress.md: built, failed; a checked row stays unless the build failed", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  ad <- agent_study(root)
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, ex_book(), adam = ad, quiet = TRUE, size = 3L)
  ai_drafts_from_fixtures(d)
  pf <- file.path(d, "ai", "progress.md")
  pg0 <- readLines(pf, encoding = "UTF-8")
  at <- function(x, q) which(startsWith(x, paste0("| ", q, " |")))
  # one request run: its row built, the others still todo, the form kept
  suppressMessages(tfl_ai_run(d, rtf = FALSE, requests = "demographics-1"))
  pg <- readLines(pf, encoding = "UTF-8")
  i <- at(pg, "demographics-1")
  expect_length(i, 1L)
  expect_identical(pg[i], sub("| todo |", "| built |", pg0[i], fixed = TRUE))
  expect_identical(pg[-i], pg0[-i])
  # a checked row stays when the request is built again
  writeLines(sub("| built |", "| checked |", pg, fixed = TRUE), pf)
  suppressMessages(tfl_ai_run(d, rtf = FALSE, requests = "demographics-1", rebuild = TRUE))
  expect_match(readLines(pf, encoding = "UTF-8")[i], "| checked |", fixed = TRUE)
  # a build that fails: failed, even from checked; the other columns stay
  j <- at(pg0, "ae-1")
  file.remove(file.path(ad, "adae.xpt"))
  suppressMessages(tfl_ai_run(d, rtf = FALSE, requests = "ae-1"))
  pg2 <- readLines(pf, encoding = "UTF-8")
  expect_identical(pg2[j], sub("| todo |", "| failed |", pg0[j], fixed = TRUE))
  expect_match(pg2[i], "| checked |", fixed = TRUE)
  writeLines(sub("| failed |", "| checked |", pg2, fixed = TRUE), pf)
  suppressMessages(tfl_ai_run(d, rtf = FALSE, requests = "ae-1"))
  expect_match(readLines(pf, encoding = "UTF-8")[j], "| failed |", fixed = TRUE)
})

test_that("tfl_ai_run(): a report built again only when it changed; one request's; a build's repair", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
  skip_if_not_installed("ggsurvfit")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  ad <- agent_study(root, adam_inside = TRUE)
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, ex_book(), adam = "adam", quiet = TRUE, size = 3L)
  ai_drafts_from_fixtures(d)
  built <- function(res) stats::setNames(res$reports$built, res$reports$output_id)
  r1 <- suppressMessages(tfl_ai_run(d))
  expect_true(all(built(r1) == "built"))
  expect_true(file.exists(file.path(d, "ai", "built.csv")))
  rtf <- file.path(d, r1$reports$rtf)
  t1 <- file.mtime(rtf)
  # nothing changed: every report kept, its RTF as it was
  r2 <- suppressMessages(tfl_ai_run(d))
  expect_true(all(built(r2) == "kept"))
  expect_identical(r2$reports$rtf, r1$reports$rtf)
  expect_identical(file.mtime(rtf), t1)
  # one draft changed: its report alone
  a <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  writeLines(sub("label: Demographic and Baseline Characteristics",
                 "label: Demographic and Baseline Characteristics (ITT)", readLines(a, encoding = "UTF-8"),
                 fixed = TRUE), a, useBytes = TRUE)
  r3 <- suppressMessages(tfl_ai_run(d))
  dm <- r3$reports$request == "demographics-1"
  expect_true(all(r3$reports$built[dm] == "built"))
  expect_true(all(r3$reports$built[!dm] == "kept"))
  # what every report is made with changed: the page standard of the study's
  # copy of its series, then the study's rounding -- all made again, once
  f <- list.files(file.path(d, "spec", "series"), "^page_standard[.]yml$", recursive = TRUE, full.names = TRUE)[1L]
  lines <- readLines(f, encoding = "UTF-8")
  at <- grep("^ *margin[a-z_]*:", lines)[1L]
  expect_false(is.na(at))
  writeLines(append(lines, "# changed by the test", at), f, useBytes = TRUE)
  expect_true(all(built(suppressMessages(tfl_ai_run(d))) == "built"))
  expect_true(all(built(suppressMessages(tfl_ai_run(d))) == "kept"))
  o <- file.path(d, "spec", "options.yml")
  was <- tflspec::tfl_read_study_spec(d)$options$rounding
  lines <- readLines(o, encoding = "UTF-8")
  at <- grep("^ *rounding:", lines)[1L]
  expect_false(is.na(at))
  lines[at] <- sub("rounding:.*", if (identical(was, "sas")) "rounding: r" else "rounding: sas", lines[at])
  writeLines(lines, o, useBytes = TRUE)
  expect_true(all(built(suppressMessages(tfl_ai_run(d))) == "built"))
  expect_true(all(built(suppressMessages(tfl_ai_run(d))) == "kept"))
  # one request asked for: its reports, the others as the last run left them
  r4 <- suppressMessages(tfl_ai_run(d, requests = "ae-1", rebuild = TRUE))
  ae <- r4$reports$request == "ae-1"
  expect_true(all(r4$reports$built[ae] == "built"))
  expect_true(all(r4$reports$built[!ae] == "kept"))
  expect_true(all(!is.na(r4$reports$rtf)))
  status <- readLines(file.path(d, "ai", "status.md"), encoding = "UTF-8")
  expect_true(any(grepl("5 of 5 reports have an RTF", status, fixed = TRUE)))
  # (the name asked for is in no file of the study: said as a value; those there are, named)
  expect_error(tfl_ai_run(d, requests = "ae-9"), "no request (a value); the requests are demographics-1, ae-1", fixed = TRUE)
  # a report whose build fails (its data gone): a repair says why
  file.remove(file.path(d, "adam", "adae.xpt"))
  r5 <- suppressMessages(tfl_ai_run(d))
  bad <- r5$reports$request == "ae-1"
  expect_true(all(!is.na(r5$reports$rtf_problem[bad])))
  bf <- file.path(d, "ai", "repairs", "ae-1-build.md")
  rp <- readLines(bf, encoding = "UTF-8")
  expect_true("## Could not be built" %in% rp)
  expect_true(any(grepl("Rscript ../run.R ae-1", rp, fixed = TRUE)))
  expect_false(file.exists(file.path(d, "ai", "repairs", "ae-1.md")))   # (the checks passed)
  # a collect in between (a screen's reload) leaves it for the agent to read
  suppressMessages(tfl_ai_collect_answers(d))
  expect_identical(readLines(bf, encoding = "UTF-8"), rp)
  # (the ADaM changed: every other report built again, and fine)
  expect_true(all(r5$reports$built[!bad] == "built"))
  # its RTF of the last run that built it: gone, not listed
  expect_false(any(file.exists(rtf[r1$reports$request == "ae-1"])))
  expect_true(all(is.na(r5$reports$rtf[bad])))
  # a run of another request: ae-1 still as its last build left it
  r5b <- suppressMessages(tfl_ai_run(d, requests = "demographics-1"))
  expect_identical(r5b$reports$rtf_problem[bad], r5$reports$rtf_problem[bad])
  status <- readLines(file.path(d, "ai", "status.md"), encoding = "UTF-8")
  nx <- grep("^- ae-1: ", status, value = TRUE)
  expect_match(nx, "could not be built", fixed = TRUE)
  expect_match(nx, "ai/repairs/ae-1-build.md", fixed = TRUE)
  expect_true(file.exists(bf))
  # the data back: the request's reports built, its build repair gone
  ad2 <- agent_study(file.path(root, "again"))
  file.copy(file.path(ad2, "adae.xpt"), file.path(d, "adam", "adae.xpt"))
  r6 <- suppressMessages(tfl_ai_run(d, requests = "ae-1"))
  expect_true(all(is.na(r6$reports$rtf_problem)))
  expect_false(file.exists(bf))
})

test_that("a study copied elsewhere: its answers checked and built against its own files; an agent's next steps", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
  skip_if_not_installed("ggsurvfit")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  agent_study(root, adam_inside = TRUE)
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, ex_book(), adam = "adam", quiet = TRUE, size = 3L)
  # the requests keep no path of this PC
  ctx <- readRDS(file.path(d, "ai", "requests", "_contexts.rds"))
  sd <- unlist(lapply(ctx, function(x) x$context$study_dir))
  expect_true(all(sd == "."))
  # copied to another place, the first one gone
  d2 <- file.path(root, "elsewhere", "study")
  dir.create(dirname(d2), recursive = TRUE)
  file.copy(d, dirname(d2), recursive = TRUE)
  unlink(d, recursive = TRUE)
  # the agent's wording, not a chat's
  ix <- paste(readLines(file.path(d2, "ai", "requests", "index.md"), encoding = "UTF-8"), collapse = "\n")
  expect_match(ix, "`spec/outputs/<id>.yml`", fixed = TRUE)
  expect_false(grepl("new chat", ix, fixed = TRUE))
  r0 <- suppressMessages(tfl_ai_collect_answers(d2))
  expect_match(r0$next_steps[["ae-1"]], "ask the agent for requests/ae-1.md", fixed = TRUE)
  expect_false(any(grepl("chat", r0$next_steps, fixed = TRUE)))
  # answered there: checked against its own study files, built
  ai_drafts_from_fixtures(d2)
  res <- suppressMessages(tfl_ai_run(d2))
  expect_true(all(res$reports$status %in% c("ok", "warning")))
  expect_true(all(file.exists(file.path(d2, res$reports$rtf))))
  expect_false(dir.exists(d))
})

test_that("mode = \"agent\": a study with its ADaM and workbook inside it names no path of this PC", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  ad <- agent_study(root, adam_inside = TRUE)            # given whole
  dir.create(file.path(d, "shells"), recursive = TRUE, showWarnings = FALSE)
  book <- file.path(d, "shells", "toc.xlsx")
  file.copy(ex_book(), book)
  copy_init_series(d)
  r <- tfl_ai_prepare(unit = "toc", d, book, adam = ad, quiet = TRUE, size = 3L,
                      agent_reads = c("workbook", "adam"))
  expect_identical(r$agent_files, c("shells/toc.xlsx", "adam"))
  here <- normalizePath(root, winslash = "/")
  files <- list.files(d, recursive = TRUE, all.files = TRUE, pattern = "[.](md|yml|R)$")
  for (f in files) {
    txt <- paste(readLines(file.path(d, f), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    expect_false(grepl(tolower(here), tolower(txt), fixed = TRUE), info = f)
  }
  expect_false(grepl(tolower(here), tolower(r$agent_prompt), fixed = TRUE))
  # the workbook and the ADaM, from the study folder
  ae <- paste(readLines(file.path(d, "ai", "requests", "ae-1.md"), encoding = "UTF-8"), collapse = "\n")
  expect_match(ae, "shells/toc.xlsx", fixed = TRUE)
  dy <- yaml::read_yaml(file.path(d, "spec", "data.yml"))
  expect_true(all(startsWith(vapply(dy$datasets, `[[`, "", "path"), "adam/")))
  # one outside the study: whole, as it must be
  d2 <- file.path(root, "study2")
  copy_init_series(d2)
  r2 <- tfl_ai_prepare(unit = "toc", d2, ex_book(), adam = ad, quiet = TRUE, size = 3L)
  dy2 <- yaml::read_yaml(file.path(d2, "spec", "data.yml"))
  expect_true(all(startsWith(tolower(vapply(dy2$datasets, `[[`, "", "path")), tolower(ad))))
})

test_that("tfl_ai_run(): a request not built yet says so, after a run of another", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  agent_study(root, adam_inside = TRUE)
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, ex_book(), adam = "adam", quiet = TRUE, size = 3L)
  ai_drafts_from_fixtures(d, only = c("demographics-1", "ae-1"))
  r <- suppressMessages(tfl_ai_run(d, requests = "demographics-1"))
  ae <- r$reports$request == "ae-1"
  expect_true(all(is.na(r$reports$built[ae])))
  status <- readLines(file.path(d, "ai", "status.md"), encoding = "UTF-8")
  nx <- grep("^- ae-1: ", status, value = TRUE)
  expect_match(nx, "not built yet: run `Rscript run.R ae-1`", fixed = TRUE)
  expect_false(grepl("the report files are written", nx, fixed = TRUE))
  # (an ai/built.csv of an older tflspec, no problem column: read as built)
  f <- file.path(d, "ai", "built.csv")
  b <- utils::read.csv(f, colClasses = "character")
  utils::write.csv(b[setdiff(names(b), "problem")], f, row.names = FALSE)
  expect_true(all(is.na(.ai_built_read(d)$problem)))
})

test_that("a report not built for a missing package: no repair of the answer, the step says to install it", {
  expect_identical(.ai_missing_package(c("there is no package called 'cards'",
                                         "The figure's code needs the dplyr package: install it.",
                                         "object 'x' not found", NA)),
                   c("cards", "dplyr", NA, NA))
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  dir.create(file.path(d, "ai"), recursive = TRUE)
  r <- data.frame(request = c("a", "b"), output_id = c("T-1", "T-2"), status = "ok",
                  built = NA_character_, rtf = NA_character_,
                  rtf_problem = c("there is no package called 'cards'", "object 'x' not found"),
                  stringsAsFactors = FALSE)
  .ai_build_repairs(d, r)
  expect_false(file.exists(.ai_build_repair_file(d, "a")))
  expect_true(file.exists(.ai_build_repair_file(d, "b")))
})

test_that("the AI's drafts apart: run.R builds them into ai/output; tfl_ai_adopt() copies them; the adopted are not written over", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  ad <- agent_study(root)
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, ex_book(), adam = ad, quiet = TRUE, size = 3L)
  expect_identical(tfl_ai_migrate(d), character())
  expect_true(dir.exists(file.path(d, "ai", "spec", "outputs")))
  ai_drafts_from_fixtures(d)
  rp <- suppressMessages(tfl_ai_run(d))$reports
  expect_true(all(startsWith(rp$rtf, "ai/output/tfl/")))
  expect_true(all(file.exists(file.path(d, rp$rtf))))
  expect_true(all(startsWith(rp$file, "ai/spec/outputs/")))
  expect_length(list.files(file.path(d, "spec", "outputs")), 0L)
  id <- rp$output_id[1L]
  expect_identical(tfl_ai_adopt(d, id)$status, "adopted")
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  expect_true(file.exists(f))
  expect_identical(tfl_ai_adopt(d, id)$status, "same")
  # a person changes the adopted file: a new round leaves it; adopting again asks
  writeLines(c(readLines(f), "# changed by hand"), f)
  suppressMessages(tfl_ai_run(d, rebuild = TRUE))
  expect_true(any(grepl("changed by hand", readLines(f), fixed = TRUE)))
  expect_message(a2 <- tfl_ai_adopt(d, id), "left as the study has them")
  expect_identical(a2$status, "kept")
  expect_identical(tfl_ai_adopt(d, id, overwrite = TRUE)$status, "adopted")
  expect_false(any(grepl("changed by hand", readLines(f), fixed = TRUE)))
  expect_identical(tfl_ai_adopt(d, "NOPE")$status, "no draft")
  log <- utils::read.csv(file.path(d, "ai", "adopted.csv"), stringsAsFactors = FALSE)
  expect_identical(log$output_id, id)
})

test_that("tfl_ai_migrate(): a study's AI reports copied apart and recorded as adopted", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  ad <- agent_study(root)
  # (a study of the form before: its drafts in spec/outputs)
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, ex_book(), adam = ad, quiet = TRUE, size = 3L,
                 area = FALSE)
  made <- ai_drafts_from_fixtures(d)
  suppressMessages(tfl_ai_collect_answers(d))
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
  file.copy(file.path(d, "ai", "spec", "outputs", paste0(made, ".yml")),
            file.path(d, "spec", "outputs"))
  unlink(file.path(d, "ai", "spec"), recursive = TRUE)
  ids <- tfl_ai_migrate(d)
  expect_setequal(ids, made)
  expect_true(all(file.exists(file.path(d, "ai", "spec", "outputs", paste0(made, ".yml")))))
  log <- utils::read.csv(file.path(d, "ai", "adopted.csv"), stringsAsFactors = FALSE)
  expect_setequal(log$output_id, made)
  expect_error(tfl_ai_adopt(file.path(root, "nowhere")), "keeps the AI's drafts in spec/outputs")
})

test_that("mode = \"agent\": what the agent may open -- agent_reads, references", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  ad <- agent_study(root)
  sap <- file.path(root, "sap.txt")
  writeLines("The primary analysis set is the FAS.", sap)
  copy_init_series(d)
  r <- tfl_ai_prepare(unit = "toc", d, ex_book(), adam = ad, quiet = TRUE,
                      agent_reads = "adam", docs = sap)
  # the reference copied into the study folder; the ADaM allowed, the workbook not
  expect_true(file.exists(file.path(d, "ai", "docs", "sap.txt")))
  expect_identical(r$agent_files[2L], "ai/docs/sap.txt")
  expect_length(r$agent_files, 2L)
  ag <- paste(readLines(file.path(d, "ai", "AGENTS.md"), encoding = "UTF-8"), collapse = "\n")
  expect_match(ag, "`docs/sap.txt`", fixed = TRUE)
  expect_match(ag, "- the ADaM in `", fixed = TRUE)
  expect_false(grepl("- the TOC / SHELL workbook", ag, fixed = TRUE))
  expect_match(ag, "Run a command only to read the files listed", fixed = TRUE)
  # any tool the PC has, not R alone; at most 3 reads a request
  expect_match(ag, "PowerShell, Python, R", fixed = TRUE)
  expect_match(ag, "At most 3 times for a request", fixed = TRUE)
  expect_false(grepl("{{", ag, fixed = TRUE))
  expect_match(r$agent_prompt, "install nothing", fixed = TRUE)
  req1 <- readLines(file.path(d, r$requests$file[1L]), encoding = "UTF-8")
  # what it does not take
  expect_error(tfl_ai_prepare(unit = "toc", file.path(root, "s2"), ex_book(), adam = ad,
                              quiet = TRUE, agent_reads = "sas"),
               "agent_reads = ): \"sas\"", fixed = TRUE)
  expect_error(tfl_ai_prepare(unit = "toc", file.path(root, "s3"), ex_book(), adam = ad,
                              quiet = TRUE, docs = file.path(root, "none.pdf")),
               "docs = ): no file", fixed = TRUE)
  expect_error(tfl_ai_prepare(unit = "toc", file.path(root, "s4"), ex_book(), adam = ad,
                              quiet = TRUE, agent_max_reads = "a"),
               "agent_max_reads = ): one number", fixed = TRUE)
})

test_that("what every report's build depends on names the packages' versions", {
  withr::local_dir(withr::local_tempdir())
  k <- .ai_built_common(list(data = list(datasets = list())))
  v <- function(p) if (requireNamespace(p, quietly = TRUE)) format(utils::packageVersion(p)) else "-"
  for (p in c("tflspec", "rtfreporter", "cards", "cardx", "ggplot2")) {
    expect_true(grepl(paste0("|", p, "|", v(p), "|"), paste0(k, "|"), fixed = TRUE), label = p)
  }
})

test_that("tfl_ai_prepare(adam_spec = ) writes the requests, the spec's codes in the summary (#513)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("openxlsx")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  ad <- agent_study(root)
  xl <- file.path(root, "spec.xlsx")
  openxlsx::write.xlsx(list(
    Datasets = data.frame(Dataset = "ADSL", Description = "Subject-Level Analysis Dataset"),
    Variables = data.frame(Order = 1:2, Dataset = "ADSL", Variable = c("SEX", "AGE"),
                           Label = c("Sex", "Age"), Codelist = c("CL.SEX", NA),
                           `Significant Digits` = c(NA, 0), check.names = FALSE),
    Codelists = data.frame(ID = "CL.SEX", Name = "Sex", Order = 1:2, Term = c("M", "F"),
                           `Decoded Value` = c("Male", "Female"), check.names = FALSE)), xl)
  copy_init_series(d)
  r <- tfl_ai_prepare(unit = "toc", d, ex_book(), adam = ad, adam_spec = xl, quiet = TRUE)
  expect_true(nrow(r$requests) > 0L)
  s <- paste(readLines(file.path(d, "ai", "adam_summary.md"), warn = FALSE), collapse = "\n")
  expect_match(s, "M = Male | F = Female", fixed = TRUE)
  expect_match(s, "digits 0", fixed = TRUE)
})

test_that("tfl_ai_prepare(define = ) writes the requests, the define's codes and digits in the summary (#513)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("xml2")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  ad <- agent_study(root)
  copy_init_series(d)
  r <- tfl_ai_prepare(unit = "toc", d, ex_book(), adam = ad, quiet = TRUE,
                      define = test_path("fixtures", "define", "define-vl.xml"))
  expect_true(nrow(r$requests) > 0L)
  s <- paste(readLines(file.path(d, "ai", "adam_summary.md"), warn = FALSE), collapse = "\n")
  expect_match(s, "M = Male | F = Female", fixed = TRUE)
  expect_match(s, "digits 2, format 8.2", fixed = TRUE)
  expect_match(s, "## Value level (define.xml)", fixed = TRUE)
})

test_that("tfl_ai_refresh_agents(): AGENTS.md again after study.yml's ai: changes", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  ad <- agent_study(root)
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, ex_book(), adam = ad, quiet = TRUE, agent_reads = "adam")
  expect_true(file.exists(file.path(d, "ai", "agent_inputs.yml")))
  y <- yaml::read_yaml(file.path(d, "study.yml"))
  y$ai$review <- list(table = 3L)
  write_study_yml(d, y)
  w <- tfl_ai_refresh_agents(d)
  expect_true(any(grepl("AGENTS.md$", w)))
  ag <- readLines(file.path(d, "ai", "AGENTS.md"), encoding = "UTF-8")
  expect_true("- Tables: level **3** -- the check, the program, the facts and the output." %in% ag)
  # (what prepare was given -- the ADaM read -- is still there)
  expect_true(any(grepl("the ADaM in", ag, fixed = TRUE)))
  # no record: the defaults, and it says so
  file.remove(file.path(d, "ai", "agent_inputs.yml"))
  expect_message(tfl_ai_refresh_agents(d), "no ai/agent_inputs.yml")
})

test_that("ai: run is one or batch; AGENTS.md holds both ways and the menu; the old setting is gone", {
  agents_for <- function(run, per_chat = 0L) {
    d <- withr::local_tempdir(.local_envir = parent.frame())
    write_study_yml(d, c("study_id: X", "ai:", paste0("  run: ", run),
                 paste0("  requests_per_chat: ", per_chat)))
    .ai_agent_files(d, overwrite = TRUE)
    paste(readLines(file.path(d, "ai", "AGENTS.md"), warn = FALSE, encoding = "UTF-8"),
          collapse = "\n")
  }
  old <- paste0("ask_", "when")
  flat <- function(x) gsub("[[:space:]]+", " ", x)
  for (run in c("one", "batch")) {
    x <- agents_for(run)
    # the one-request way, the batch way and the menu: always
    expect_match(flat(x), "do not write the report until the person answers", fixed = TRUE)
    expect_match(x, "**three times at most**", fixed = TRUE)
    expect_match(x, "Do not ask now: take your default, note the question, go on.", fixed = TRUE)
    expect_match(x, "## Batch <k>: <requests>", fixed = TRUE)
    expect_match(x, "What next?", fixed = TRUE)
    expect_match(x, "c = the next request", fixed = TRUE)
    expect_match(x, "a = all the rest together", fixed = TRUE)
    expect_match(x, "## When you are stuck", fixed = TRUE)
    expect_match(x, "## Many requests: one at a time", fixed = TRUE)
    expect_match(x, "| request | reports | status | batch | questions |", fixed = TRUE)
    expect_match(x, "Start every request by reading `progress.md` and that request", fixed = TRUE)
    expect_match(flat(x), "one at a time, in the order of `progress.md`", fixed = TRUE)
    expect_false(grepl("{{", x, fixed = TRUE))
    expect_false(grepl(old, x, fixed = TRUE))
    # the new-chat sentence only with requests_per_chat > 0
    expect_false(grepl("Open a new chat", x, fixed = TRUE))
  }
  expect_match(agents_for("one", 10L), "After 10 requests in this chat", fixed = TRUE)
  expect_match(agents_for("one", 10L), "Open a new chat and give it agent_prompt.md", fixed = TRUE)
  # a bad value errors
  expect_error(tflspec:::.ai_run("later"), "study.yml ai: run is one or batch; not later")
  expect_error(tflspec:::.ai_requests_per_chat(-1), "requests_per_chat is a whole number")
  expect_error(tflspec:::.ai_requests_per_chat(1.5), "requests_per_chat is a whole number")
  expect_identical(tflspec:::.ai_requests_per_chat(10), 10L)
  # the old setting appears nowhere in inst/ (R/ and inst/ checked by hand with grep)
  src <- system.file("ai", "agent", package = "tflplanner")
  for (f in list.files(src, full.names = TRUE)) {
    expect_false(any(grepl(old, readLines(f, warn = FALSE, encoding = "UTF-8"), fixed = TRUE)), info = f)
  }
})

test_that("ai: run reaches agent_prompt.md; requests_per_chat and ai/progress.md; a bad value errors", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  ad <- agent_study(root)
  copy_init_series(d)
  r <- tfl_ai_prepare(unit = "toc", d, ex_book(), adam = ad, quiet = TRUE)
  rd <- function(f) readLines(file.path(d, "ai", f), encoding = "UTF-8", warn = FALSE)
  y <- yaml::read_yaml(file.path(d, "study.yml"))
  expect_null(y$ai$run)
  # the default, one: the prompt starts with one request, and says the menu's keys
  p1 <- paste(rd("agent_prompt.md"), collapse = "\n")
  expect_match(p1, "Start with ONE request", fixed = TRUE)
  expect_match(p1, "c (the next request), a number", fixed = TRUE)
  expect_match(p1, "Go on from progress.md: the first request not done.", fixed = TRUE)
  expect_false(grepl("Start with a batch", p1, fixed = TRUE))
  ag0 <- rd("AGENTS.md")
  expect_false(any(grepl("{{", ag0, fixed = TRUE)))
  expect_false(any(grepl("Open a new chat", ag0, fixed = TRUE)))
  expect_true(any(grepl("What next?", ag0, fixed = TRUE)))
  # progress.md: the initial table, every request todo, the batch column
  pg <- rd("progress.md")
  expect_true(any(grepl("| request | reports | status | batch | questions |", pg, fixed = TRUE)))
  rows <- pg[grepl("| todo |", pg, fixed = TRUE)]
  expect_identical(length(rows), nrow(r$requests))
  expect_true(all(startsWith(rows, paste0("| ", r$requests$request, " |"))))
  # not written over by a second prepare
  writeLines(sub("| todo |", "| built |", pg, fixed = TRUE), file.path(d, "ai", "progress.md"))
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, ex_book(), adam = ad, quiet = TRUE, overwrite = TRUE)
  expect_true(any(grepl("| built |", rd("progress.md"), fixed = TRUE)))
  # batch: the prompt batches all; AGENTS.md still holds both ways
  y$ai$run <- "batch"
  y$ai$requests_per_chat <- 10L
  write_study_yml(d, y)
  tfl_ai_refresh_agents(d)
  p2 <- paste(rd("agent_prompt.md"), collapse = "\n")
  expect_match(p2, "Start with a batch of ALL the requests", fixed = TRUE)
  expect_false(grepl("Start with ONE request", p2, fixed = TRUE))
  ag <- rd("AGENTS.md")
  expect_false(any(grepl("{{", ag, fixed = TRUE)))
  expect_true(any(grepl("What next?", ag, fixed = TRUE)))
  expect_true(any(grepl("Open a new chat and give it agent_prompt.md", ag, fixed = TRUE)))
  # a request's decisions block: may apply, judged by the report
  y$ai$run <- "sometimes"
  write_study_yml(d, y)
  expect_error(tfl_ai_refresh_agents(d), "ai: run is one or batch; not sometimes")
  y$ai$run <- "one"
  y$ai$requests_per_chat <- -2L
  write_study_yml(d, y)
  expect_error(tfl_ai_refresh_agents(d), "requests_per_chat is a whole number")
})

test_that("tfl_ai_run(): the SPEC checks with the data before the build -- a warning in the status and the repair, still built (6-4-3-3, 6-4-3-4)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  ad <- agent_study(root)
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, ex_book(), adam = ad, quiet = TRUE, size = 3L)
  ai_drafts_from_fixtures(d, only = "demographics-1")
  f <- file.path(d, "ai", "repairs", "demographics-1-check.md")
  # the stored draft's SPEC warnings (the TOC's set, a header N): said, no repair
  res <- suppressMessages(tfl_ai_run(d, rtf = FALSE, requests = "demographics-1"))
  r <- res$reports[res$reports$output_id == "T-14-1-1", ]
  expect_identical(r$status, "warning")
  expect_false(r$repair_warn)
  expect_false(file.exists(f))
  # (the stored draft without the checks' other warnings: no TOC analysis set
  # its data do not name, no header N its template does not count)
  toc <- file.path(d, "spec", "toc.yml")
  writeLines(grep("^    population: ", readLines(toc, encoding = "UTF-8"), value = TRUE, invert = TRUE), toc)
  dr <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  writeLines(gsub("(N={n})", "(all)", readLines(dr, encoding = "UTF-8"), fixed = TRUE), dr)
  # (fictional data: one subject's ADSL record twice)
  sl <- haven::read_xpt(file.path(ad, "adsl.xpt"))
  k <- which(sl$SAFFL %in% "Y")[1L]
  haven::write_xpt(rbind(sl, sl[k, ]), file.path(ad, "adsl.xpt"))
  res <- suppressMessages(tfl_ai_run(d, rtf = FALSE, requests = "demographics-1"))
  r <- res$reports[res$reports$output_id == "T-14-1-1", ]
  expect_identical(r$status, "warning")
  expect_match(r$problems_text, "n counts records, not subjects", fixed = TRUE)
  expect_identical(r$built, "built")
  expect_true(r$repair_warn)
  expect_identical(res$next_kind[["demographics-1"]], "check_problems")
  txt <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
  expect_match(txt, "fix the\n  draft", fixed = TRUE)
  expect_match(txt, "leave the draft as it is and write a question for the statistician", fixed = TRUE)
  expect_match(txt, "- T-14-1-1: ard, analysis AGE: n counts records", fixed = TRUE)
  # the data as they were: no warning, the repair gone
  haven::write_xpt(sl, file.path(ad, "adsl.xpt"))
  res <- suppressMessages(tfl_ai_run(d, rtf = FALSE, requests = "demographics-1"))
  expect_identical(res$reports$status[res$reports$output_id == "T-14-1-1"], "ok")
  expect_false(file.exists(f))
})

test_that("tfl_ai_run() reads the study's reports once for its checks and builds, not once a report", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
  skip_if(is.null(get0(".outputs_once_open", envir = asNamespace("tflspec"), inherits = FALSE)),
          "this tflspec has no keep of the reports")
  root <- withr::local_tempdir()
  d <- file.path(root, "study")
  ad <- agent_study(root)
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, ex_book(), adam = ad, quiet = TRUE, size = 3L)
  ai_drafts_from_fixtures(d)
  # (the first run writes the tables' widths into their files)
  suppressMessages(tfl_ai_run(d, rtf = FALSE))
  read <- get(".read_outputs_files", envir = asNamespace("tflspec"))
  n <- 0L
  local_mocked_bindings(.read_outputs_files = function(...) {
    n <<- n + 1L
    read(...)
  }, .package = "tflspec")
  # every report built, then one request's
  res <- suppressMessages(tfl_ai_run(d, rtf = FALSE, rebuild = TRUE))
  n_all <- n
  built_all <- sum(res$reports$built %in% "built")
  one <- res$reports$request[res$reports$built %in% "built"][1L]
  n <- 0L
  res1 <- suppressMessages(tfl_ai_run(d, rtf = FALSE, rebuild = TRUE, requests = one))
  built_one <- sum(res1$reports$built %in% "built")
  expect_gt(built_all, built_one)
  # (the reads do not grow with the reports built: before, each report read
  # the folder several times)
  expect_lt(n_all - n, built_all - built_one)
  expect_false(isTRUE(get(".outputs_once", envir = asNamespace("tflspec"))$on))
})
