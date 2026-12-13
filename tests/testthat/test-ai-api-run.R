# The AI API's request loop (spec 6-6-1, 6-6-4, 6-6-5, 6-6-6).  No request
# leaves the PC: every reply comes from the mock transport (option
# tflplanner.ai_api_transport), the key is a fictional string, the
# keyring is mocked.  The check (tfl_ai_run()) is real.

fake_key <- "sk-fictional-loop-9999"

# A prepared study (two table requests, review none), built once; each test a copy
api_study_cache <- new.env()
api_study <- function(env = parent.frame()) {
  if (is.null(api_study_cache$root)) {
    root <- tempfile("ai-api-run")
    d <- file.path(root, "study")
    ad <- file.path(d, "adam")
    dir.create(ad, recursive = TRUE)
    for (x in c("adsl", "adae", "adrs", "adlb", "adtte")) {
      df <- getExportedValue("tflspec", x)
      for (v in names(df)) if (is.factor(df[[v]])) df[[v]] <- as.character(df[[v]])
      haven::write_xpt(df, file.path(ad, paste0(x, ".xpt")))
    }
    copy_init_series(d)
    book <- system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner")
    tfl_ai_prepare(unit = "toc", d, book, adam = "adam", quiet = TRUE, size = 3L)
    y <- yaml::read_yaml(file.path(d, "study.yml"))
    y$ai$review <- "none"
    write_study_yml(d, y)
    # the good drafts, as text, from the stored answers
    scratch <- file.path(tempfile("ai-api-drafts"), "study")
    dir.create(scratch, recursive = TRUE)
    file.copy(list.files(d, full.names = TRUE, all.files = TRUE, no.. = TRUE), scratch, recursive = TRUE)
    ai_drafts_from_fixtures(scratch, only = c("demographics-1", "ae-1"))
    rd <- function(id) paste(readLines(file.path(scratch, "ai", "spec", "outputs", paste0(id, ".yml")),
                                       encoding = "UTF-8"), collapse = "\n")
    api_study_cache$good <- list(`T-14-1-1` = rd("T-14-1-1"), `T-14-3-1` = rd("T-14-3-1"))
    api_study_cache$root <- root
  }
  to <- withr::local_tempdir(.local_envir = env)
  file.copy(file.path(api_study_cache$root, "study"), to, recursive = TRUE)
  file.path(to, "study")
}

local_api_run_home <- function(env = parent.frame()) {
  withr::local_options(tflplanner.home = withr::local_tempdir(.local_envir = env), .local_envir = env)
  withr::local_envvar(c(ANTHROPIC_API_KEY = fake_key, ANTHROPIC_AUTH_TOKEN = NA), .local_envir = env)
  testthat::local_mocked_bindings(.ai_api_keyring_get = function(name) NULL, .env = env)
  tfl_ai_api_connection_save("claude", "anthropic", model = "claude-sonnet-5-5")
}

# A reply of text blocks (after a thinking block), its usage
api_reply <- function(text, stop_reason = "end_turn", ...) {
  list(status = 200L, body = list(
    model = "claude-sonnet-5-5", stop_reason = stop_reason, ...,
    content = list(list(type = "thinking", thinking = "", signature = "sig-1"),
                   list(type = "text", text = text)),
    usage = list(input_tokens = 300L, output_tokens = 800L,
                 cache_creation_input_tokens = 20000L, cache_read_input_tokens = 0L)))
}
draft_reply <- function(id, yml, questions = "") {
  sprintf("<file path=\"spec/outputs/%s.yml\">\n%s\n</file>\n<questions>%s</questions>\n<summary>done</summary>",
          id, yml, questions)
}
bad_yml <- function(id) sub("method: continuous", "method: nonsense_method", api_study_cache$good[[id]], fixed = TRUE)

# The mock: replies queued by request (read from the batch line); the
# bodies kept; count_tokens answered
local_api_mock <- function(replies, env = parent.frame()) {
  seen <- new.env()
  seen$bodies <- list()
  seen$calls <- character()
  seen$n <- list()
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) {
    if (identical(connection$call, "count_tokens")) {
      seen$calls <- c(seen$calls, "count_tokens")
      return(list(status = 200L, body = list(input_tokens = 4321L)))
    }
    seen$calls <- c(seen$calls, "messages")
    seen$bodies[[length(seen$bodies) + 1L]] <- body
    seen$beta <- connection$beta
    u1 <- body$messages[[1L]]$content[[1L]]$text
    req <- sub("^.*This run's batch is this one request: ([^ ]+)[.] .*$", "\\1", u1)
    k <- (seen$n[[req]] %||% 0L) + 1L
    seen$n[[req]] <- k
    r <- replies[[req]]
    r[[min(k, length(r))]]
  }, .local_envir = env)
  seen
}

test_that("6-6-1, 6-6-1-1, 6-6-5-2, 6-6-5-3, 6-6-6: a good reply: one round, ok, the draft written, the cost shown", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  seen <- local_api_mock(list(`demographics-1` = list(api_reply(draft_reply(
    "T-14-1-1", api_study_cache$good[["T-14-1-1"]],
    "\nQ1 [demographics-1] T-14-1-1: TRT01A or TRT01P? -- default taken: TRT01A\nQ2 [demographics-1] T-14-1-1: race order? -- default taken: as data\n")))))
  msgs <- capture_messages(res <- tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_s3_class(res, "tfl_ai_api_run")
  expect_identical(res$status, "ok")
  expect_identical(res$rounds, 1L)
  expect_identical(res$n_questions, 2L)
  expect_identical(res$input_tokens, 20300L)
  # (written, then given its widths by the build)
  expect_identical(readLines(file.path(attr(res, "log_dir"), "demographics-1-round1-files.txt")),
                   "WROTE ai/spec/outputs/T-14-1-1.yml")
  expect_true(file.exists(file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")))
  # the body (design section 2): two cached system blocks, the user turn's files
  b <- seen$bodies[[1L]]
  expect_identical(b$model, "claude-sonnet-5-5")
  expect_identical(b$thinking$type, "adaptive")
  expect_identical(b$output_config$effort, "medium")
  expect_identical(b$fallbacks, "default")
  expect_identical(seen$beta, "server-side-fallback-2026-07-01")
  expect_length(b$system, 2L)
  expect_match(b$system[[1L]]$text, "=== FILE: AGENTS.md ===", fixed = TRUE)
  expect_match(b$system[[2L]]$text, "=== FILE: instructions-table.md ===", fixed = TRUE)
  expect_false(is.null(b$system[[1L]]$cache_control))
  u1 <- b$messages[[1L]]$content[[1L]]$text
  for (k in c("=== FILE: agent_prompt.md ===", "=== FILE: decisions.md ===",
              "=== FILE: requests/demographics-1.md ===")) expect_match(u1, k, fixed = TRUE)
  # 6-6-5, 6-6-5-1: the tokens before, no cost; the cost after each round and the total
  expect_true(any(grepl("4,321 tokens (count_tokens)", msgs, fixed = TRUE)))
  expect_false(any(grepl("$", msgs[grepl("tokens (count_tokens)", msgs, fixed = TRUE)], fixed = TRUE)))
  expect_true(any(grepl("round 1: .*\\$0\\.0586", msgs)))
  expect_true(any(grepl("Total cost: $0.0586", msgs, fixed = TRUE)))
  # 6-6-6-2: the questions, per request
  qy <- yaml::read_yaml(file.path(d, "ai", "api", "questions-demographics-1.yml"))
  expect_identical(vapply(qy$questions, `[[`, "", "id"), c("Q1", "Q2"))
})

test_that("6-6-1-2: a bad reply, then a fixed one: 2 rounds, the repair sent after the first turn unchanged", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  first <- api_reply(draft_reply("T-14-1-1", bad_yml("T-14-1-1")))
  seen <- local_api_mock(list(`demographics-1` = list(
    first, api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])))))
  res <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_identical(res$status, "ok")
  expect_identical(res$rounds, 2L)
  m <- seen$bodies[[2L]]$messages
  expect_length(m, 3L)
  # the first assistant turn as it came, its thinking block too
  expect_identical(m[[2L]], list(role = "assistant", content = first$body$content))
  expect_match(m[[3L]]$content[[1L]]$text, "nonsense_method", fixed = TRUE)
  expect_match(m[[3L]]$content[[1L]]$text, "=== FILE: repairs/demographics-1.md ===", fixed = TRUE)
  # (one cache breakpoint in the messages: the last user turn's)
  expect_null(m[[1L]]$content[[1L]]$cache_control)
  expect_false(is.null(m[[3L]]$content[[1L]]$cache_control))
})

test_that("6-6-1-3, 6-6-1-4: always bad: could_not_fix after the repair rounds", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  local_mocked_bindings(.ai_api_repair_rounds = function(study_dir) 1L)
  local_api_mock(list(`demographics-1` = list(api_reply(draft_reply("T-14-1-1", bad_yml("T-14-1-1"))))))
  res <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_identical(res$status, "could_not_fix")
  expect_identical(res$rounds, 2L)
})

test_that("6-6-4-2: the repair rounds are study.yml's ai: repair_rounds, else 2", {
  d <- withr::local_tempdir()
  writeLines(c("study_id: X", "ai:", "  max_rounds: 5"), file.path(d, "study.yml"))
  expect_identical(.ai_api_repair_rounds(d), 2L)
  writeLines(c("study_id: X", "ai:", "  repair_rounds: 1"), file.path(d, "study.yml"))
  expect_identical(.ai_api_repair_rounds(d), 1L)
})

test_that("6-6-1-10: a path the reply may not write is REFUSED and not written", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  txt <- paste(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]]),
               "<file path=\"../evil.txt\">x</file>", "<file path=\"/tmp/abs.txt\">x</file>",
               "<file path=\"run.R\">x</file>", "<file path=\"ai/spec/outputs/T-14-3-1.yml\">x</file>")
  local_api_mock(list(`demographics-1` = list(api_reply(txt))))
  res <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_identical(res$status, "ok")
  log <- readLines(file.path(attr(res, "log_dir"), "demographics-1-round1-files.txt"))
  expect_identical(sum(startsWith(log, "REFUSED ")), 4L)
  expect_true("WROTE ai/spec/outputs/T-14-1-1.yml" %in% log)
  expect_false(file.exists(file.path(dirname(d), "evil.txt")))
  expect_false(file.exists(file.path(d, "ai", "run.R")))
  expect_false(file.exists(file.path(d, "ai", "spec", "outputs", "T-14-3-1.yml")))
})

test_that("6-6-1-11: a refusal stops that request; the next one still runs", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  local_api_mock(list(
    `demographics-1` = list(api_reply("", stop_reason = "refusal", stop_details = list(category = "bio"))),
    `ae-1` = list(api_reply(draft_reply("T-14-3-1", api_study_cache$good[["T-14-3-1"]])))))
  res <- suppressMessages(tfl_ai_api_run(d, requests = c("demographics-1", "ae-1"), connection = "claude"))
  expect_identical(res$status, c("stopped", "ok"))
  expect_identical(res$reason[1L], "refused (bio)")
})

test_that("6-6-1-12: a dry run sends nothing, writes the bodies, shows the estimate", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  withr::local_envvar(ANTHROPIC_API_KEY = NA)
  seen <- local_api_mock(list())
  msgs <- capture_messages(res <- tfl_ai_api_run(d, connection = "claude", dry_run = TRUE))
  expect_length(seen$calls, 0L)
  expect_true(all(res$status == "dry_run"))
  expect_true(any(grepl("an estimate: characters / 3.5", msgs, fixed = TRUE)))
  fs <- list.files(attr(res, "log_dir"))
  expect_true(all(paste0(res$request, "-round1-request.json") %in% fs))
  # with a key: count_tokens only
  withr::local_envvar(ANTHROPIC_API_KEY = fake_key)
  msgs <- capture_messages(tfl_ai_api_run(d, requests = "ae-1", connection = "claude", dry_run = TRUE))
  expect_identical(unique(seen$calls), "count_tokens")
  expect_true(any(grepl("(count_tokens)", msgs, fixed = TRUE)))
})

test_that("6-6-1-8, 6-6-3-3: the logs: run.csv a row a round, the folder's files, no key in them", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  local_api_mock(list(`demographics-1` = list(
    api_reply(draft_reply("T-14-1-1", bad_yml("T-14-1-1"))),
    api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])))))
  res <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  log <- attr(res, "log_dir")
  expect_match(basename(log), "^[0-9]{8}-[0-9]{6}$")
  expect_identical(dirname(log), file.path(d, "ai", "api", "logs"))
  rc <- utils::read.csv(file.path(log, "run.csv"), stringsAsFactors = FALSE)
  expect_identical(rc$round, 1:2)
  expect_true(all(c("input_tokens", "cache_write_tokens", "cache_read_tokens", "output_tokens",
                    "cost_usd") %in% names(rc)))
  for (n in 1:2) for (s in c("request.json", "reply.json", "reply.txt", "check.md")) {
    expect_true(file.exists(file.path(log, sprintf("demographics-1-round%d-%s", n, s))), info = s)
  }
  expect_true(all(c("questions-demographics-1.yml", "versions.txt") %in% list.files(log)))
  expect_true(any(grepl("^tflspec: ", readLines(file.path(log, "versions.txt")))))
  all_text <- unlist(lapply(list.files(log, full.names = TRUE), readLines, warn = FALSE))
  expect_false(any(grepl(fake_key, all_text, fixed = TRUE)))
})

test_that("6-6-1-5: sent again with requests =, the request starts anew", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  local_mocked_bindings(.ai_api_repair_rounds = function(study_dir) 0L)
  seen <- local_api_mock(list(`demographics-1` = list(
    api_reply(draft_reply("T-14-1-1", bad_yml("T-14-1-1"))),
    api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])))))
  r1 <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_identical(r1$status, "could_not_fix")
  r2 <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_identical(r2$status, "ok")
  expect_length(seen$bodies[[2L]]$messages, 1L)
})

test_that("6-6-4-3: a request that passed is reviewed once, its program sent", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  y <- yaml::read_yaml(file.path(d, "study.yml"))
  y$ai$review <- NULL
  write_study_yml(d, y)
  seen <- local_api_mock(list(`demographics-1` = list(
    api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])),
    api_reply("<questions></questions><summary>nothing differs</summary>"))))
  res <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_identical(res$status, "ok")
  expect_identical(res$rounds, 2L)
  rv <- vapply(seen$bodies[[2L]]$messages[[3L]]$content, function(b) b$text %||% "", "")
  expect_match(rv[1L], "Review them", fixed = TRUE)
  expect_true(any(grepl("=== FILE: output/tfl/T-14-1-1.R ===", rv, fixed = TRUE)))
})

test_that("6-6-1-7: an interrupt stops the run; the logs so far stay", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  local_api_mock(list(`demographics-1` = list(api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])))))
  hook <- getOption("tflplanner.ai_api_transport")
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) {
    if (!identical(connection$call, "count_tokens") && grepl("request: ae-1[.]", body$messages[[1L]]$content[[1L]]$text)) {
      stop(structure(class = c("interrupt", "condition"), list(message = "", call = NULL)))
    }
    hook(connection, body)
  })
  res <- suppressMessages(tfl_ai_api_run(d, requests = c("demographics-1", "ae-1"), connection = "claude"))
  expect_identical(res$status, c("ok", "stopped"))
  expect_identical(res$reason[2L], "interrupted")
  rc <- utils::read.csv(file.path(attr(res, "log_dir"), "run.csv"), stringsAsFactors = FALSE)
  expect_identical(rc$request, "demographics-1")
})

test_that("6-6-2-5: the connection is written into study.yml only when tflspec takes the key", {
  local_api_run_home()
  d <- withr::local_tempdir()
  writeLines(c("study_id: X", "# a comment", "ai:", "  review: none"), file.path(d, "study.yml"))
  local_mocked_bindings(.ai_api_takes_connection = function() FALSE)
  expect_error(.ai_api_study_connection_set(d, "claude"), "does not take")
  local_mocked_bindings(.ai_api_takes_connection = function() TRUE)
  .ai_api_study_connection_set(d, "claude")
  expect_identical(readLines(file.path(d, "study.yml")),
                   c("study_id: X", "# a comment", "ai:", "  connection: claude", "  review: none"))
})
