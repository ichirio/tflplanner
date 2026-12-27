# 6-2-7-3 (1), (2): the app makes instruction files of another version again
# in an R process of its own (R/ai_kit_bg.R); a wait for it collects the
# result once

test_that("6-2-7-3: made again in the background, the backup named; nothing when the versions are the same", {
  skip_on_cran()
  d <- withr::local_tempdir()
  writeLines("study_id: XYZ-1", file.path(d, "study.yml"))
  suppressMessages(.ai_agent_files(d, overwrite = TRUE))
  ai <- file.path(d, "ai")
  writeLines("edited by hand", file.path(ai, "AGENTS.md"))
  writeLines("my decision", file.path(ai, "decisions.md"))
  writeLines(c("tflplanner: \"0.0.1\"", "tflspec: \"0.0.1\""), file.path(ai, "agent_inputs.yml"))
  px <- .ai_kit_refresh_bg(d)
  expect_false(is.null(px))
  expect_true(.ai_kit_bg_state(d) %in% c("running", "done"))
  # a second start while it runs: none
  expect_null(.ai_kit_refresh_bg(d))
  res <- .ai_kit_bg_wait(d)
  expect_null(.ai_kit_bg_state(d))
  expect_true(res$remade)
  expect_true("ai/AGENTS.md" %in% res$replaced)
  expect_identical(readLines(file.path(d, res$backup, "ai", "AGENTS.md")), "edited by hand")
  # (no checksums recorded: not known whether it was edited, so not said)
  expect_length(res$edited, 0L)
  expect_match(.ai_kit_bg_line(res, function(x) tr(x, "en")),
               sprintf("files replaced (the old ones are in %s).", res$backup), fixed = TRUE)
  expect_false(identical(readLines(file.path(ai, "AGENTS.md")), "edited by hand"))
  expect_identical(readLines(file.path(ai, "decisions.md")), "my decision")
  expect_identical(yaml::read_yaml(file.path(ai, "agent_inputs.yml"))$tflplanner,
                   as.character(packageVersion("tflplanner")))
  # the same versions now: nothing started, nothing to wait for
  expect_null(.ai_kit_refresh_bg(d))
  expect_null(.ai_kit_bg_wait(d))
  expect_null(.ai_kit_bg_line(list(remade = FALSE)))
})

test_that("6-2-7-3: a file edited by hand is told from one the package's new version changed, by the checksums kept", {
  skip_on_cran()
  d <- withr::local_tempdir()
  writeLines("study_id: XYZ-1", file.path(d, "study.yml"))
  suppressMessages(.ai_agent_files(d, overwrite = TRUE))
  suppressMessages(tfl_ai_refresh_agents(d))
  ai <- file.path(d, "ai")
  inp <- file.path(ai, "agent_inputs.yml")
  older <- function(keeps = TRUE) {
    x <- yaml::read_yaml(inp)
    x$tflplanner <- "0.0.1"
    # (an older version that keeps the checksums; `keeps = FALSE`: one from before them)
    if (keeps) x$kit_md5$made_by <- .ai_kit_made_by(x)
    yaml::write_yaml(x, inp)
  }
  expect_true(all(c("ai/AGENTS.md", "ai/agent_prompt.md") %in% names(yaml::read_yaml(inp)$kit_md5)))
  # the package's file changed with a version (its text and its record both older), and one saved
  # again with other line ends: replaced, but edited by nobody
  writeLines("an older version's text", file.path(ai, "AGENTS.md"))
  .ai_kit_record(d)
  older()
  prompt <- file.path(ai, "agent_prompt.md")
  writeBin(charToRaw(paste0(paste(readLines(prompt), collapse = "\r\n"), "\r\n\r\n")), prompt)
  res <- .ai_kit_bg_main(d)
  expect_true(all(c("ai/AGENTS.md", "ai/agent_prompt.md") %in% res$replaced))
  expect_length(res$edited, 0L)
  expect_match(.ai_kit_bg_line(res, function(x) tr(x, "en")), "files replaced", fixed = TRUE)
  # one line of one's own in AGENTS.md: named, with the backup and where such a line belongs
  cat("My own line\n", file = file.path(ai, "AGENTS.md"), append = TRUE)
  older()
  res <- .ai_kit_bg_main(d)
  expect_identical(res$edited, "ai/AGENTS.md")
  for (l in c("en", "ja")) {
    line <- .ai_kit_bg_line(res, function(x) tr(x, l))
    for (x in c("ai/AGENTS.md", res$backup, "ai/decisions.md")) expect_match(line, x, fixed = TRUE)
  }
  expect_true("My own line" %in% readLines(file.path(d, res$backup, "ai", "AGENTS.md")))
  # the next version: it is not said again
  older()
  expect_length(.ai_kit_bg_main(d)$edited, 0L)
  # the study opened with an older version in between, which wrote the file: no person's edit
  writeLines("the older version's text", file.path(ai, "AGENTS.md"))
  older(keeps = FALSE)
  res <- .ai_kit_bg_main(d)
  expect_true("ai/AGENTS.md" %in% res$replaced)
  expect_length(res$edited, 0L)
})
