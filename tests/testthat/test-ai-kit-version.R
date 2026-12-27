# The agent's instruction files and the versions that made them (6-2-7-2 to
# 6-2-7-4): made again from the installed version, the old ones backed up;
# made again before run.R's run, the API's send and new requests (inside
# the send: only said)

# a study folder with the agent's files as an older version left them
kit_study <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  writeLines("study_id: XYZ-1", file.path(d, "study.yml"))
  suppressMessages(.ai_agent_files(d, overwrite = TRUE))
  ai <- file.path(d, "ai")
  writeLines("old table instructions", file.path(ai, "instructions-table.md"))
  writeLines("edited by hand", file.path(ai, "AGENTS.md"))
  writeLines("my decision", file.path(ai, "decisions.md"))
  dir.create(file.path(ai, "requests"))
  writeLines("the request", file.path(ai, "requests", "ae-1.md"))
  dir.create(file.path(ai, "spec", "outputs"), recursive = TRUE)
  writeLines("output_id: T-1", file.path(ai, "spec", "outputs", "T-1.yml"))
  writeLines(c("tflplanner: \"0.0.1\"", "tflspec: \"0.0.1\""), file.path(ai, "agent_inputs.yml"))
  d
}

test_that("tfl_ai_refresh_agents() after a version change: all made again, the old ones backed up, the rest kept", {
  d <- kit_study()
  ai <- file.path(d, "ai")
  expect_true(.ai_kit_versions(d)$differ)
  expect_message(w <- tfl_ai_refresh_agents(d), "replaced \\(the old ones are in ai/[.]backup/")
  # made again from the installed version
  expect_false(identical(readLines(file.path(ai, "AGENTS.md")), "edited by hand"))
  # (what is kept there is not for the agent: said in the new one)
  expect_match(paste(readLines(file.path(ai, "AGENTS.md")), collapse = "\n"), "Open nothing under `.backup/`", fixed = TRUE)
  tb <- readLines(file.path(ai, "instructions-table.md"), encoding = "UTF-8")
  expect_true("## The skeleton (what a draft holds)" %in% tb)
  # the old ones in ai/.backup/<stamp>/, named
  bk <- file.path(d, attr(w, "backup"))
  expect_identical(readLines(file.path(bk, "ai", "AGENTS.md")), "edited by hand")
  expect_identical(readLines(file.path(bk, "ai", "instructions-table.md")), "old table instructions")
  expect_true(all(c("ai/AGENTS.md", "ai/instructions-table.md") %in% attr(w, "replaced")))
  # the requests, drafts and decisions as they were
  expect_identical(readLines(file.path(ai, "decisions.md")), "my decision")
  expect_identical(readLines(file.path(ai, "requests", "ae-1.md")), "the request")
  expect_identical(readLines(file.path(ai, "spec", "outputs", "T-1.yml")), "output_id: T-1")
  # the installed versions recorded: no difference now
  expect_false(.ai_kit_versions(d)$differ)
})

test_that("tfl_ai_refresh_agents() leaves the study folder's AGENTS.md, Copilot file and run.R as they are", {
  d <- kit_study()
  root <- file.path(d, c("AGENTS.md", file.path(".github", "copilot-instructions.md"), "run.R"))
  for (f in root) cat("# the study's own line\n", file = f, append = TRUE)
  before <- lapply(root, readLines)
  w <- suppressMessages(tfl_ai_refresh_agents(d))
  expect_identical(lapply(root, readLines), before)
  expect_false(any(c("AGENTS.md", ".github/copilot-instructions.md", "run.R") %in% attr(w, "replaced")))
  # a missing one is written
  unlink(root[1L])
  suppressMessages(tfl_ai_refresh_agents(d))
  expect_true(file.exists(root[1L]))
})

test_that("no tflplanner version recorded counts as different; no agent's files, nothing to say", {
  d <- withr::local_tempdir()
  expect_null(.ai_kit_versions(d))
  writeLines("study_id: XYZ-1", file.path(d, "study.yml"))
  suppressMessages(.ai_agent_files(d, overwrite = TRUE))
  # prepared before any version was recorded
  expect_true(.ai_kit_versions(d)$differ)
  # prepare.yml with the tflspec version alone (an older tflplanner)
  writeLines(c("version: 1", sprintf("tflspec: \"%s\"", packageVersion("tflspec"))),
             file.path(d, "ai", "prepare.yml"))
  v <- .ai_kit_versions(d)
  expect_true(v$differ)
  expect_true(is.na(v$recorded[["tflplanner"]]))
  # the strip's text: no version known; what stays
  expect_match(.ai_kit_text(v, function(x) tr(x, "en")),
               "(made by: unknown / installed: tflplanner ", fixed = TRUE)
  ja <- .ai_kit_text(v, function(x) tr(x, "ja"))
  expect_match(ja, "\u4f5c\u3063\u305f\u7248\u304c\u5206\u304b\u308a\u307e\u305b\u3093")
  expect_match(ja, "\u300c\u66f4\u65b0\u300d\u3067\u4f5c\u308a\u76f4\u3057\u307e\u3059")
})

test_that("6-2-7-4: run.R's run makes the files again first, one line naming the backup", {
  d <- kit_study()
  ai <- file.path(d, "ai")
  msgs <- capture_messages(try(tfl_ai_run(d, rtf = FALSE), silent = TRUE))
  line <- grep("AI instruction files remade for tflplanner", msgs, value = TRUE, fixed = TRUE)
  expect_length(line, 1L)
  expect_match(line, sprintf("tflplanner %s / tflspec %s; the old ones are in ai/.backup/",
                             packageVersion("tflplanner"), packageVersion("tflspec")), fixed = TRUE)
  bk <- list.dirs(file.path(ai, ".backup"), recursive = FALSE)
  expect_length(bk, 1L)
  expect_identical(readLines(file.path(bk, "ai", "AGENTS.md")), "edited by hand")
  expect_false(.ai_kit_versions(d)$differ)
  # the requests, drafts and decisions as they were
  expect_identical(readLines(file.path(ai, "decisions.md")), "my decision")
  expect_identical(readLines(file.path(ai, "requests", "ae-1.md")), "the request")
  expect_identical(readLines(file.path(ai, "spec", "outputs", "T-1.yml")), "output_id: T-1")
})

test_that("6-2-7-4: inside the API's send, the run says the difference and changes no file", {
  d <- kit_study()
  snap <- .ai_kit_snapshot(d)
  note <- .ai_kit_note(d)
  expect_match(note, "(made by: tflplanner 0.0.1, tflspec 0.0.1 / installed: tflplanner ", fixed = TRUE)
  expect_match(note, sprintf("tfl_ai_refresh_agents(\"%s\") makes them again.",
                             normalizePath(d, winslash = "/")), fixed = TRUE)
  withr::local_options(tflplanner.ai_kit_keep = TRUE)
  expect_message(try(tfl_ai_run(d, rtf = FALSE), silent = TRUE), "tfl_ai_refresh_agents(", fixed = TRUE)
  expect_identical(.ai_kit_snapshot(d), snap)
  expect_false(dir.exists(file.path(d, "ai", ".backup")))
})
