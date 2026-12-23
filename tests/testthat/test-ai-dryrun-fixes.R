# The fixes from the dry run of the AI flow (tflplanner#1180-#1184): one
# basic test each.

test_that("#1180: a report two requests drafted keeps the row of the one that wrote it last", {
  out <- data.frame(request = c("General", "General", "T-DM", "F-KM", "General"),
                    output_id = c("14.1.1", "14.2.1", "14.1.1", "14.2.1", "14.9"),
                    status = c("error", "error", "ok", "warning", "error"),
                    stringsAsFactors = FALSE)
  study <- withr::local_tempdir()
  # (no API log: the later request)
  one <- .ai_one_row_a_report(out, study)
  expect_identical(one$output_id, c("14.1.1", "14.2.1", "14.9"))
  expect_identical(one$request, c("T-DM", "F-KM", "General"))
  expect_identical(one$status, c("ok", "warning", "error"))
  # (an API log: the request whose round wrote the draft last)
  log <- file.path(study, "ai", "api", "logs", "20261218-225117")
  dir.create(log, recursive = TRUE)
  writeLines("WROTE ai/spec/outputs/14.1.1.yml", file.path(log, "T-DM-round1-files.txt"))
  writeLines(c("WROTE ai/spec/outputs/14.1.1.yml", "WROTE ai/spec/outputs/14.2.1.yml"),
             file.path(log, "General-round2-files.txt"))
  Sys.setFileTime(file.path(log, "T-DM-round1-files.txt"), Sys.time() - 60)
  expect_identical(unname(.ai_api_last_writers(study, c("14.1.1", "14.2.1", "14.9"))),
                   c("General", "General", NA))
  expect_identical(.ai_one_row_a_report(out, study)$request, c("General", "General", "General"))
  # the reasons in the app's words
  expect_identical(.ai_reason_words(.ai_other_error_text("General"), function(x) paste0("<", x, ">")),
                   "<another draft of request General has an error: fix it, then check again>")
  expect_identical(.ai_reason_words(c(NA, "data: no population"), identity), c(NA, "data: no population"))
  expect_match(tr("another draft of request %s has an error: fix it, then check again", "ja"), "ERROR", fixed = TRUE)
})

test_that("#1181: step 4's columns fit the window: fixed widths, a long text cut with its whole on hover", {
  w <- vapply(.ai_list_col_defs(), function(x) as.numeric(sub("%", "", x$width)), 0)
  expect_length(w, 9L)
  expect_lte(sum(w), 100)
  # (#1203 G17: an empty column -- no problem, no RTF -- hidden, its room the title's)
  d <- .ai_list_col_defs(problems = FALSE, rtf = FALSE)
  expect_identical(which(vapply(d, function(x) isFALSE(x$visible), NA)), 8:9)
  w2 <- vapply(d, function(x) as.numeric(sub("%", "", x$width)), 0)
  expect_identical(sum(w2), sum(w))
  expect_identical(w2[3L], w[3L] + w[8L] + w[9L])
  cell <- .ai_clamp_cells(c("a <b> problem", NA, ""))
  expect_identical(cell[1L], "<div class=\"ai-clamp2\" title=\"a &lt;b&gt; problem\">a &lt;b&gt; problem</div>")
  expect_identical(cell[2:3], c("", ""))
})

test_that("#1182: the launcher installs keyring with the app's packages; without it the app starts", {
  # (a package the app starts without, in Suggests)
  expect_false("keyring" %in% .gui_pkgs)
  expect_true("keyring" %in% .gui_soft_pkgs)
  expect_true("httr2" %in% .gui_soft_pkgs)
  expect_false("httr2" %in% .gui_pkgs)
  d <- read.dcf(system.file("DESCRIPTION", package = "tflplanner"), fields = c("Imports", "Suggests"))
  expect_match(d[1, "Suggests"], "keyring")
  expect_match(d[1, "Suggests"], "httr2")
  expect_no_match(d[1, "Imports"], "keyring")
  expect_no_match(d[1, "Imports"], "httr2")
  # the launcher's update installs every one of the app's packages missing
  up <- readLines(system.file("launcher", "update.R", package = "tflplanner"))
  at <- grep("^app_pkgs <- ", up)
  expect_length(at, 1L)
  app_pkgs <- eval(parse(text = paste(up[at + 0:1], collapse = "\n"))[[1L]][[3L]])
  expect_setequal(app_pkgs, c(.gui_pkgs, .gui_soft_pkgs))
  # keyring missing: the app starts
  local_home()
  two_studies()
  testthat::local_mocked_bindings(.pkg_installed = function(pkg) !pkg %in% "keyring")
  expect_s3_class(planner_app("S1"), "shiny.appobj")
})

test_that("httr2 missing: the app starts, and the API send names the package and how to install it", {
  local_home()
  two_studies()
  testthat::local_mocked_bindings(.pkg_installed = function(pkg) !pkg %in% "httr2")
  expect_s3_class(planner_app("S1"), "shiny.appobj")
  err <- tryCatch(.ai_api_http(list(kind = "anthropic"), list()), error = identity)
  expect_s3_class(err, "tflplanner_need_pkg")
  expect_identical(err$packages, "httr2")
  expect_match(conditionMessage(err), "Install the httr2 package: install.packages(\"httr2\")", fixed = TRUE)
})

test_that("#1183: the settings name the real step 2 and say the send is from R", {
  en <- "The API sends for \"2 The agent writes the SPEC\" use this connection. For now they are sent from R: tfl_ai_api_start(), the jobs tfl_ai_api_jobs()."
  ja <- tr(en, "ja")
  expect_false(identical(ja, en))
  expect_match(ja, paste0("\u300c2 ", tr("The agent writes the SPEC", "ja"), "\u300d"), fixed = TRUE)
  expect_match(ja, "tfl_ai_api_start()", fixed = TRUE)
  expect_match(ja, "tfl_ai_api_jobs()", fixed = TRUE)
})

test_that("#1184: the estimate says the shared system blocks apart from the requests' own", {
  body <- function(sys2, user) {
    list(system = list(list(type = "text", text = strrep("s", 350)), list(type = "text", text = sys2)),
         messages = list(list(role = "user", content = list(list(type = "text", text = user)))))
  }
  b <- list(body(strrep("t", 35), strrep("u", 70)), body(strrep("t", 35), strrep("v", 35)),
            body(strrep("f", 70), strrep("w", 35)))
  sp <- .ai_api_estimate_split(b)
  # (system 1 for all three, the table instructions for two, the figure's for one)
  expect_identical(sp$shared, 100L + 10L + 20L)
  expect_identical(sp$shared_reads, 2L * 100L + 10L)
  expect_identical(sp$own, c(20L, 10L, 10L))
  txt <- .ai_api_split_text(sp)
  expect_match(txt, "about 130 tokens", fixed = TRUE)
  expect_match(txt, "about 210 tokens read", fixed = TRUE)
  expect_no_match(txt, "$", fixed = TRUE)
})
