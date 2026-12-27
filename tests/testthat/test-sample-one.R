# The one sample study: the finished answer of the AI sample's study
# (inst/sample/DMY-001-SAMPLE).  Its reports are read from the SPEC: no list of
# ids is kept here.  (`create_sample_study()` alone is the tests' fixture,
# SAMPLE-01, see helper-sample01.R.)

one_sample <- function() system.file("sample", "DMY-001-SAMPLE", package = "tflplanner")

# the shipped results, unpacked (once a session)
one_sample_results <- local({
  d <- NULL
  function() {
    if (is.null(d) || !dir.exists(d)) {
      d <<- tempfile("sample-results")
      dir.create(d)
      utils::unzip(file.path(one_sample(), "results.zip"), exdir = d)
    }
    d
  }
})

# the ids of the shipped SPEC's table of contents
one_sample_ids <- function() {
  toc <- yaml::read_yaml(file.path(one_sample(), "spec", "toc.yml"))$outputs
  vapply(toc, function(o) as.character(o$id), "")
}

# a made sample study in a home of its own
one_sample_made <- function(env = parent.frame(), run = TRUE, ...) {
  home <- withr::local_tempdir(.local_envir = env)
  old <- options(tflplanner.home = home)
  withr::defer(options(old), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(tflplanner::create_sample_study(run = run, ...))
}

test_that("the sample is the finished study: SPEC and data, its reports the TOC's", {
  skip_on_cran()
  s <- one_sample_made(run = FALSE)
  expect_identical(s$meta$study_id, "DMY-001-SAMPLE")
  ids <- one_sample_ids()
  expect_gt(length(ids), 0L)
  expect_setequal(s$planner$outputs$output_id, ids)
  expect_setequal(sub("[.]yml$", "", list.files(file.path(s$path, "spec", "outputs"))), ids)
  expect_true(file.exists(file.path(s$path, "DMY-001-SAMPLE.Rproj")))
  # the data: the AI sample's, written when the study is made, and the finished study's own ADRS and ADPC
  adam <- list.files(file.path(s$path, "data", "adam"))
  expect_setequal(sub("[.].*$", "", adam), c(names(.ai_sample_labels), "adrs", "adpc"))
  # its programs are written, and no report is made yet
  expect_setequal(study_status(s)$program_state, "current")
  expect_setequal(study_status(s)$status, "not run")
  # its review with the data read has no row at all, every rule, every report:
  # the survival tables' own rows (tflspec SR1510, SR1511) and the columns the
  # reports' own data rows make (`tfl_status`, `BTOXGR_GP`, 4-2-2-2) are no finding
  r <- study_review(s, data = "read", lang = "en")
  expect_equal(nrow(r), 0L, info = paste(r$output_id, r$rule, r$message, sep = " ", collapse = "\n"))
  # once only
  expect_error(tflplanner::create_sample_study(run = FALSE), "already registered")
})

test_that("with its results the reports are made and current, and the study opens as made", {
  skip_on_cran()
  s <- one_sample_made()
  st <- study_status(s)
  expect_setequal(st$output_id, one_sample_ids())
  expect_setequal(st$status, "ok")
  expect_setequal(ard_status(s, "run")$state, "built")
  expect_identical(nrow(list_batches(s)), 1L)
  # every report has its RTF in the run, a table its ARD
  expect_true(all(file.exists(st$rtf_path)))
  # a figure's record names the ARD it was made from, as this study defines it (a run writes the same)
  run <- list.files(file.path(s$path, "runs"), full.names = TRUE)
  rec <- utils::read.csv(file.path(run, "output", "tfl", "report_status.csv"), colClasses = "character")
  figs <- st$output_id[st$type == "figure"]
  expect_gt(length(figs), 0L)
  # (a figure with no ARD -- 14.3.6.3, one point a subject -- names none)
  reads <- vapply(figs, function(id) length(.fig_ard_reads(s$planner, id)) > 0L, NA)
  expect_true(any(reads) && any(!reads))
  for (id in figs[reads]) expect_identical(rec$ard[rec$output_id == id], .ard_hash_now(s, id), info = id)
  expect_setequal(rec$ard[rec$output_id %in% figs[!reads]], "")
  expect_setequal(rec$ard[!rec$output_id %in% figs], "")
  # opened again, in another session's way, nothing is to be made again
  s2 <- open_study(s$path)
  expect_setequal(study_status(s2)$status, "ok")
  expect_identical(s2$spec$status, "same")
  # in the app: a report with no preview yet says that it has been run, and
  # opens the run's RTF; not one whose definition was changed since (3-9-2-2)
  got <- character()
  old <- options(tflplanner.open_folder = function(x) got <<- c(got, x))
  on.exit(options(old), add = TRUE)
  testthat::local_mocked_bindings(.is_local_host = function(host) TRUE)
  html <- function(x) paste(as.character(x$html), collapse = "")
  shiny::testServer(server_for(s$meta$study_id), {
    type <- stats::setNames(st$type, st$output_id)
    pane <- c(table = "builder_preview", figure = "tpl_fig_out", listing = "lf_preview_out")
    for (k in names(pane)) {
      id <- names(type)[type == k][1L]
      session$setInputs(nav = "make", target = id, step = "content", content_nav = "content")
      expect_match(html(output[[pane[[k]]]]), "This report has been run", fixed = TRUE, info = k)
      session$setInputs(status_open = id)
      expect_identical(basename(got[length(got)]), basename(st$rtf_path[st$output_id == id]))
    }
    session$setInputs(target = "14.1.3")
    expect_match(html(output$builder_preview), "This report has been run", fixed = TRUE)
    tpl_fill(session, output, "14.1.3", list(population = "FAS"))
    session$setInputs(step = "content")
    expect_match(html(output$builder_preview), "Nothing yet", fixed = TRUE)
  })
})

test_that("a changed SPEC marks that report, and no other, to be made again", {
  skip_on_cran()
  s <- one_sample_made()
  ids <- s$planner$outputs$output_id
  id <- ids[1L]
  f <- file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
  txt <- readLines(f, warn = FALSE, encoding = "UTF-8")
  at <- grep("^label:", txt)[1L]
  expect_false(is.na(at))
  txt[at] <- paste0(txt[at], " (changed)")
  writeLines(txt, f)
  s <- open_study(s$path)
  s <- suppressMessages(save_study(s))
  st <- study_status(s)
  expect_identical(st$status[st$output_id == id], "outdated")
  expect_setequal(st$status[st$output_id != id], "ok")
})

test_that("the sample's data are written once: the AI sample's, not shipped twice", {
  skip_on_cran()
  # nothing of the data in the shipped study ...
  shipped <- list.files(one_sample(), recursive = TRUE)
  expect_true("results.zip" %in% shipped)
  expect_false(any(grepl("(^|/)data/|[.](xpt|rds|sas7bdat)$", shipped) &
                     !grepl("^results/ard/report/", shipped)))
  # ... and the finished study's files are the AI sample's (the same data: a transport
  # file carries the time it was written, so the bytes are not compared)
  s <- one_sample_made(run = FALSE)
  kit <- file.path(withr::local_tempdir(), "kit")
  tfl_ai_sample_study(kit)
  have <- list.files(file.path(s$path, "data", "adam"))
  expect_setequal(have, c(list.files(file.path(kit, "adam")), "adrs.xpt", "adpc.xpt"))
  have <- setdiff(have, c("adrs.xpt", "adpc.xpt"))
  skip_if_not_installed("haven")
  for (f in have) {
    # (haven keeps the file's own times beside the data: no part of them)
    expect_equal(as.data.frame(haven::read_xpt(file.path(s$path, "data", "adam", f))),
                 as.data.frame(haven::read_xpt(file.path(kit, "adam", f))), info = f,
                 ignore_attr = "haven_meta")
  }
})

test_that("nothing shipped holds a path of this PC, a log or a build's own time", {
  skip_on_cran()
  files <- c(list.files(one_sample(), recursive = TRUE, full.names = TRUE),
             list.files(one_sample_results(), recursive = TRUE, full.names = TRUE))  # (the zip unpacked)
  expect_false(any(grepl("(^|/)(logs|runs)/|[.]log$", files)))
  for (f in files) {
    x <- readBin(f, "raw", file.size(f))
    for (pat in c("/home/", "/tmp/", "/Users/", "C:/Users", "C:\\Users")) {
      expect_length(grepRaw(pat, x, fixed = TRUE), 0L)
    }
  }
  # the footer of every result names its program by the mark, where a run prints the full path
  rtf <- list.files(file.path(one_sample_results(), "tfl"), "[.]rtf$", full.names = TRUE)
  expect_gt(length(rtf), 0L)
  for (f in rtf) expect_gt(length(grepRaw("@RUN@/programs/tfl/", readBin(f, "raw", file.size(f)), fixed = TRUE)), 0L)
})

test_that("a study made in a folder with a blank and a Japanese letter holds no mark: its pages name its own programs", {
  skip_on_cran()
  skip_if_not_installed("haven")
  home <- file.path(withr::local_tempdir(), "my home \u8a66\u9a13")
  dir.create(home)
  withr::local_options(tflplanner.home = home)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(tflplanner::create_sample_study())
  files <- list.files(s$path, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  for (f in files) expect_length(grepRaw("@RUN@", readBin(f, "raw", file.size(f)), fixed = TRUE), 0L)
  # the path as rtfreporter writes it (the blank as it is, the Japanese letters escaped), in every page
  id <- s$planner$outputs$output_id[1L]
  info <- report_info(s$planner, id)
  run <- list.files(file.path(s$path, "runs"), full.names = TRUE)
  expect_length(run, 1L)
  rel <- file.path(study_layout()[["programs_tfl"]], info$program)
  expect_true(file.exists(file.path(run, rel)))  # (the program the page names is there)
  want <- .sample_path_rtf(run, rel)
  expect_match(want, "my home ", fixed = TRUE)
  expect_match(want, "\\u", fixed = TRUE)
  page <- list.files(file.path(s$path, "runs"), paste0("^", gsub(".", "[.]", basename(info$file), fixed = TRUE), "$"),
                     recursive = TRUE, full.names = TRUE)
  expect_length(page, 1L)
  expect_gt(length(grepRaw(want, readBin(page, "raw", file.size(page)), fixed = TRUE)), 0L)
})

test_that("the sample's size stays small enough to grow with its reports", {
  skip_on_cran()
  sz <- sum(file.size(list.files(one_sample(), recursive = TRUE, full.names = TRUE)))
  n <- length(one_sample_ids())
  # the results are one zip, about 0.04 MB a report (six figures among them)
  expect_lt(sz, 0.05e6 * n)
  expect_lt(file.size(file.path(one_sample(), "results.zip")), 0.04e6 * n)
})

test_that("no finished answer reaches the AI sample's kit or the folders the AI reads", {
  skip_on_cran()
  home <- withr_tempdir()
  old <- options(tflplanner.home = home)
  on.exit(options(old), add = TRUE)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  made <- suppressMessages(create_ai_sample_study(series = "tflspec_v1"))
  # what the AI reads: the study folder of the AI sample, and the kit it was made from
  kit_dir <- file.path(home, "samples", "ai-sample")
  dirs <- c(made$study$path, kit_dir)
  seen <- unlist(lapply(dirs, list.files, recursive = TRUE, all.files = TRUE, full.names = TRUE))
  answers <- list.files(one_sample(), recursive = TRUE, full.names = TRUE)
  answers <- answers[!grepl("[.]Rproj$", answers)]
  # (a file of the answer by its content)
  md5_seen <- unname(tools::md5sum(seen))
  md5_ans <- unname(tools::md5sum(answers))
  expect_length(intersect(md5_seen, md5_ans), 0L)
  # (a report's SPEC or result by its place and name)
  expect_false(any(grepl("(^|/)results/(ard|tfl)/|results[.]zip$", seen)))
  expect_false(any(grepl("(^|/)spec/outputs/[0-9][^/]*[.]yml$", seen)))
  expect_false(any(grepl("[.]rtf$", seen)))
  # the answers' own text is not in any text file there
  spec_lines <- unlist(lapply(
    list.files(file.path(one_sample(), "spec", "outputs"), full.names = TRUE), readLines, warn = FALSE))
  spec_lines <- unique(spec_lines[nchar(trimws(spec_lines)) > 40L])
  # (a line a report shares with the series' own templates is the series' text, no answer:
  # every study has its copy of the series)
  series <- unlist(lapply(list.files(system.file("series", .sample_series, package = "tflspec"),
                                     recursive = TRUE, full.names = TRUE), readLines, warn = FALSE))
  spec_lines <- setdiff(spec_lines, series)
  txt <- seen[grepl("[.](yml|md|csv|txt|R)$", seen)]
  hits <- vapply(txt, function(f) any(spec_lines %in% readLines(f, warn = FALSE)), NA)
  expect_false(any(hits), info = paste(txt[hits], collapse = ", "))
})

test_that("setup_tflplanner(sample = TRUE) adds the sample once", {
  skip_on_cran()
  home <- withr::local_tempdir()
  withr::local_options(tflplanner.home = home)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies"), sample = TRUE))
  expect_true(dir.exists(file.path(home, "studies", "DMY-001-SAMPLE")))
  expect_message(setup_tflplanner(sample = TRUE), "already there")
})

test_that("setup_tflplanner(sample = TRUE) leaves a SAMPLE-01 folder of an earlier version as it is", {
  skip_on_cran()
  home <- withr::local_tempdir()
  withr::local_options(tflplanner.home = home)
  old <- file.path(home, "studies", "SAMPLE-01")
  dir.create(old, recursive = TRUE)
  writeLines("study_id: SAMPLE-01", file.path(old, "study.yml"))
  writeLines("mine", file.path(old, "my-notes.txt"))
  before <- tools::md5sum(list.files(old, full.names = TRUE))
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies"), sample = TRUE))
  expect_true(dir.exists(file.path(home, "studies", "DMY-001-SAMPLE")))
  expect_identical(tools::md5sum(list.files(old, full.names = TRUE)), before)
})

test_that("every report template of the series has a report in the sample, but the known gaps", {
  skip_on_cran()
  shipped <- sub("[.]yml$", "", list.files(system.file("series", .sample_series, "templates", package = "tflspec"),
                                           "[.]yml$"))
  # (no report templates: the pages and styles a report puts under its own, the series' samples of
  # writing a template, and f_km_fn, f_km's twin by a function)
  shipped <- shipped[!grepl("^(page|style|sample)_", shipped) & shipped != "f_km_fn"]
  expect_gt(length(shipped), 10L)
  used <- unique(unlist(lapply(
    list.files(file.path(one_sample(), "spec", "outputs"), full.names = TRUE),
    function(f) sub("^.*/", "", unlist(yaml::read_yaml(f)$template$name)))))
  # the templates still without a report -- open, to come, no exceptions for good: a new template
  # of the series belongs into the sample, with a report of its own (and a report added for one
  # of these takes it off this list).
  # (the third tier's ready-made tables, SR1450 to SR1458 and SR1512: no report of the sample yet)
  gaps <- c("t_ae_sev_soc_pt", "t_ae_overview", "t_ae_soc_pt", "t_ae_ser_soc_pt", "t_ae_related_soc_pt",
            "t_ae_disc_soc_pt", "t_lab_by_visit", "t_vs_by_visit")
  # (one the installed series does not have yet is no gap)
  gaps <- intersect(gaps, shipped)
  none <- setdiff(shipped, used)
  expect(setequal(none, gaps), paste0(
    "The series' templates without a report in the sample study are not the known ones.  ",
    if (length(setdiff(none, gaps))) paste0(
      "New without a report: ", paste(setdiff(none, gaps), collapse = ", "),
      " -- add a report to the sample study (inst/sample/DMY-001-SAMPLE/spec), or the name to this list.  "),
    if (length(setdiff(gaps, none))) paste0(
      "On the list, but it has a report now (or is no template of the series): ",
      paste(setdiff(gaps, none), collapse = ", "), " -- take the name off this list.")))
})

test_that("the sample has every report of the AI sample's table of contents, and its guide says under which number", {
  skip_on_cran()
  skip_if_not_installed("readxl")
  toc <- as.data.frame(readxl::read_excel(system.file("ai-sample", "toc.xlsx", package = "tflplanner")))
  asked <- as.character(toc[[1L]])
  expect_length(asked, 8L)
  guide <- readLines(file.path(one_sample(), "README.md"), warn = FALSE)
  rows <- strsplit(grep("^[|] *[0-9]", guide, value = TRUE), " *[|] *")
  map <- stats::setNames(lapply(rows, function(r) strsplit(r[3L], ", *")[[1L]]), vapply(rows, `[`, "", 2L))
  expect_setequal(names(map), asked)
  expect_true(all(unlist(map) %in% one_sample_ids()))
  # (a report by its kind too: a table is a table here)
  kind <- function(id) yaml::read_yaml(file.path(one_sample(), "spec", "outputs", paste0(id, ".yml")))$kind
  for (i in seq_along(asked)) {
    expect_setequal(vapply(map[[asked[i]]], kind, ""), tolower(toc[[2L]][i]))
  }
})

test_that("the numbers of two tables are the data's, as values labelled by arm", {
  skip_on_cran()
  ard <- function(id) {
    as.data.frame(readRDS(file.path(one_sample_results(), "ard", "report", paste0(id, ".rds"))))
  }
  by_arm <- function(a) {
    x <- stats::setNames(as.numeric(unlist(a$stat)), as.character(unlist(a$group1_level)))
    x[arms]
  }
  arms <- c("Placebo", "Drug A 10 mg", "Drug A 20 mg")
  d <- .ai_sample_adam()
  saf <- d$adsl[d$adsl$SAFFL == "Y", ]
  # 14.1.3: the subjects of the safety set in each arm (the column headings' N)
  a <- ard("14.1.3")
  a <- a[a$variable == "TRT01A" & a$stat_name == "n", ]
  got <- stats::setNames(as.numeric(unlist(a$stat)), as.character(unlist(a$variable_level)))[arms]
  want <- stats::setNames(as.numeric(table(factor(saf$TRT01A, arms))), arms)
  expect_identical(got, want)
  # 14.3.1.1: the subjects with at least one TEAE in each arm
  a <- ard("14.3.1.1")
  a <- a[a$variable == "ANY" & a$stat_name == "n" & !is.na(a$group1), ]
  ae <- d$adae[d$adae$TRTEMFL == "Y" & d$adae$USUBJID %in% saf$USUBJID, ]
  who <- saf[saf$USUBJID %in% ae$USUBJID, ]
  want <- stats::setNames(as.numeric(table(factor(who$TRT01A, arms))), arms)
  expect_identical(by_arm(a), want)
})

test_that("the listing of deaths has one row for each death, and the counts by group are the data's", {
  skip_on_cran()
    rtf <- file.path(one_sample_results(), "tfl", "16.2.2.rtf")
  txt <- paste(readLines(rtf, warn = FALSE), collapse = "\n")
  got <- regmatches(txt, gregexpr("DMY-001-[0-9]+-[0-9]+", txt))[[1L]]
  d <- .ai_sample_adam()$adsl
  died <- d[d$SAFFL == "Y" & d$DTHFL == "Y", ]
  expect_gt(nrow(died), 0L)
  expect_identical(sort(got), sort(died$USUBJID))  # one row each: none twice, none missing
  by_arm <- table(factor(died$TRT01A[match(got, died$USUBJID)], unique(d$TRT01A)))
  expect_identical(as.integer(by_arm), as.integer(table(factor(died$TRT01A, unique(d$TRT01A)))))
})

test_that("the finished study's ADRS agrees with its ADSL and ADTTE: one record a subject, the responders are DOR's", {
  skip_if_not_installed("haven")
  a <- .ai_sample_adam()
  r <- .sample_adrs(a$adsl)
  fas <- as.character(a$adsl$USUBJID[as.character(a$adsl$FASFL) %in% "Y"])
  expect_setequal(r$USUBJID, fas)
  expect_false(anyDuplicated(r$USUBJID) > 0L)
  dor <- as.character(a$adtte$USUBJID[as.character(a$adtte$PARAMCD) %in% "DOR"])
  expect_setequal(r$USUBJID[r$AVALC %in% c("CR", "PR")], dor)
  pfs <- a$adtte[as.character(a$adtte$PARAMCD) %in% "PFS", ]
  end <- pfs$ADT[match(r$USUBJID, as.character(pfs$USUBJID))]
  expect_false(any(r$ADT > end, na.rm = TRUE))
  death <- a$adsl$DTHDT[match(r$USUBJID, as.character(a$adsl$USUBJID))]
  expect_false(any(r$ADT > death, na.rm = TRUE))
  expect_identical(as.character(r$TRT01P), as.character(a$adsl$TRT01P[match(r$USUBJID, as.character(a$adsl$USUBJID))]))
})

test_that("the finished study's ADPC: the safety set's subjects on Drug A, seven samples each, the same at every call", {
  a <- .ai_sample_adam()
  set.seed(1)
  before <- .Random.seed
  d <- .sample_adpc(a$adsl)
  # (the session's random numbers go on as they were)
  expect_identical(.Random.seed, before)
  expect_identical(d, .sample_adpc(a$adsl))
  on <- as.character(a$adsl$USUBJID[as.character(a$adsl$SAFFL) %in% "Y" &
                                      !as.character(a$adsl$TRT01A) %in% "Placebo"])
  expect_setequal(d$USUBJID, on)
  expect_true(all(table(d$USUBJID) == length(.sample_adpc_times)))
  # below the limit of quantification: no value, the text BLQ and the flag -- every sample before the dose
  blq <- d$BLQFL %in% "Y"
  expect_true(all(blq[d$ATPTN == 0]))
  expect_true(all(is.na(d$AVAL[blq])) && all(d$AVALC[blq] == "BLQ"))
  expect_true(all(d$AVAL[!blq] >= .sample_adpc_lloq))
})

test_that("14.3.1.8: the percentage its title names is the threshold its rows are kept by", {
  # (a title takes no argument's value: the two are written apart in the report's file)
  x <- yaml::read_yaml(file.path(one_sample(), "spec", "outputs", "14.3.1.8.yml"),
                       handlers = list(r = function(v) v))
  expect_match(x$label, paste0("by ", x$template$min_pct, "% or More"), fixed = TRUE)
})
