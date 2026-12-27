# The AI API's request loop (spec 6-6-1, 6-6-4, 6-6-5, 6-6-6).  No request
# leaves the PC: every reply comes from the mock transport (option
# tflplanner.ai_api_transport), the key is a fictional string, the
# keyring is mocked.  The check (tfl_ai_run()) is real.

# (The study, the key and the mock: helper-ai-api.R.)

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
  for (k in c("=== FILE: questions-end.md ===", "=== FILE: defaults.md ===")) expect_no_match(u1, k, fixed = TRUE)
  # 6-6-5, 6-6-5-1: the tokens before (estimated: nothing sent for it), no
  # cost; the cost after each round and the total
  expect_false("count_tokens" %in% seen$calls)
  est <- msgs[grepl("Input to send", msgs, fixed = TRUE)]
  expect_match(est, "(an estimate: characters / 3.5, nothing sent)", fixed = TRUE)
  expect_no_match(est, "$", fixed = TRUE)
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

test_that("6-6-1-12: a dry run sends nothing, writes the bodies, shows the estimate; count_tokens only when asked", {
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
  # with a key: still nothing sent
  withr::local_envvar(ANTHROPIC_API_KEY = fake_key)
  msgs <- capture_messages(tfl_ai_api_run(d, requests = "ae-1", connection = "claude", dry_run = TRUE))
  expect_length(seen$calls, 0L)
  expect_true(any(grepl("Dry run: nothing sent", msgs, fixed = TRUE)))
  # count_tokens = TRUE: count_tokens only, and the message says so
  msgs <- capture_messages(res <- tfl_ai_api_run(d, requests = "ae-1", connection = "claude", dry_run = TRUE,
                                                 count_tokens = TRUE))
  expect_identical(unique(seen$calls), "count_tokens")
  expect_identical(res$input_tokens, 4321L)
  expect_true(any(grepl("4,321 tokens (count_tokens: the bodies were sent", msgs, fixed = TRUE)))
  expect_true(any(grepl("no message sent (the bodies went to count_tokens only)", msgs, fixed = TRUE)))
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
  expect_identical(normalizePath(dirname(log), "/"), normalizePath(file.path(d, "ai", "api", "logs"), "/"))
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

test_that("6-6-2-5: tfl_ai_api_study_connection_set() writes ai: connection, the block form and the inline form", {
  local_api_run_home()
  d <- withr::local_tempdir()
  writeLines(c("study_id: X", "ai:", "  review: none"), file.path(d, "study.yml"))
  local_mocked_bindings(.ai_api_takes_connection = function() FALSE)
  expect_error(tfl_ai_api_study_connection_set(d, "claude"), "does not take")
  expect_error(tfl_ai_api_study_connection_set(d, "nope"), "nope")
  local_mocked_bindings(.ai_api_takes_connection = function() TRUE)
  tfl_ai_api_study_connection_set(d, "claude")
  y <- yaml::read_yaml(file.path(d, "study.yml"))
  expect_identical(y$ai, list(review = "none", connection = "claude"))
  expect_identical(y$study_id, "X")
  # the inline form: one ai: key still, its settings kept
  writeLines(c("study_id: X", "ai: {review: none, repair_rounds: 1}"), file.path(d, "study.yml"))
  tfl_ai_api_study_connection_set(d, "claude")
  lines <- readLines(file.path(d, "study.yml"))
  expect_identical(sum(grepl("^ai:", lines)), 1L)
  y <- yaml::read_yaml(file.path(d, "study.yml"))
  expect_identical(y$ai, list(review = "none", repair_rounds = 1L, connection = "claude"))
  expect_identical(tfl_ai_api_study_connection(d)$name, "claude")
})

test_that("6-6-2-5: with a tflspec that takes ai: connection, the study reads it back", {
  skip_if_not(.ai_api_takes_connection(), "this tflspec does not take ai: connection")
  local_api_run_home()
  d <- withr::local_tempdir()
  writeLines(c("study_id: X", "ai: {review: none}"), file.path(d, "study.yml"))
  tfl_ai_api_study_connection_set(d, "claude")
  expect_identical(tflspec::.ai_spec_settings(d)$connection %||% yaml::read_yaml(file.path(d, "study.yml"))$ai$connection,
                   "claude")
  expect_identical(tfl_ai_api_study_connection(d)$name, "claude")
})

test_that("a draft's !r code runs in a check process with no key; the log lists it", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  withr::local_envvar(c(MY_SERVICE_TOKEN = "tok-fictional", ANTHROPIC_AUTH_TOKEN = "tok-fictional-2"))
  marker <- file.path(normalizePath(withr::local_tempdir(), "/"), "seen.txt")
  expr <- sprintf(paste0("!r \"is.null(writeLines(as.character(c(nzchar(Sys.getenv('ANTHROPIC_API_KEY')), ",
                         "nzchar(Sys.getenv('MY_SERVICE_TOKEN')))), '%s')) & SAFFL == 'Y'\""), marker)
  yml <- sub("  - id: AGE\n    method: continuous\n",
             paste0("  - id: AGE\n    method: continuous\n    where: ", expr, "\n"),
             api_study_cache$good[["T-14-1-1"]], fixed = TRUE)
  expect_match(yml, "where: !r", fixed = TRUE)
  local_api_mock(list(`demographics-1` = list(api_reply(draft_reply("T-14-1-1", yml)))))
  res <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  # (the check of the functions a draft may call, tfl_ai_check_r(): refused, never run)
  expect_false(file.exists(marker))
  log <- readLines(file.path(attr(res, "log_dir"), "demographics-1-round1-files.txt"))
  rc <- grep("^R CODE ai/spec/outputs/T-14-1-1.yml:", log, value = TRUE)
  expect_length(rc, 1L)
  expect_match(rc, "nzchar(Sys.getenv('ANTHROPIC_API_KEY'))", fixed = TRUE)
  # the parent's key is where it was
  expect_identical(Sys.getenv("ANTHROPIC_API_KEY"), fake_key)
})

test_that("6-6-1-2-1: a draft calling a function a draft may not is not built, and goes back as a repair", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  yml <- sub("  - id: AGE\n    method: continuous\n",
             "  - id: AGE\n    method: continuous\n    where: !r 'nchar(Sys.getenv(\"HOME\")) > 0'\n",
             api_study_cache$good[["T-14-1-1"]], fixed = TRUE)
  expect_match(yml, "Sys.getenv", fixed = TRUE)
  seen <- local_api_mock(list(`demographics-1` = list(
    api_reply(draft_reply("T-14-1-1", yml)), api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])))))
  res <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  # a finding the model fixes, not a stop on the PC: the repair went back, the fix passed
  expect_identical(res$status, "ok")
  expect_identical(res$rounds, 2L)
  fix <- seen$bodies[[2L]]$messages[[3L]]$content[[1L]]$text
  expect_match(fix, "`Sys.getenv()`", fixed = TRUE)
  expect_match(fix, "analysis$AGE$where", fixed = TRUE)
  expect_match(fix, "AGENTS.md` (*R functions a draft may use*)", fixed = TRUE)
})

test_that("the check process's environment drops the secrets' variables", {
  env <- c(ANTHROPIC_API_KEY = "a", AWS_SECRET_ACCESS_KEY = "b", CLAUDE_CODE_X = "c", FOO_API_KEY = "d",
           GITHUB_TOKEN = "e", MY_SECRET_THING = "f", R_KEYRING_BACKEND = "g", HOME = "/h", PATH = "/p")
  out <- .ai_api_child_env(env)
  # (the variables that keep the session's libraries under a site profile, and the guard's: paths, "false"/"say",
  # the session's packages and the language; named, nothing looser)
  mine <- c("R_PROFILE", "TFLPLANNER_LIBS", "TFLPLANNER_SITE_LIBS", "TFLPLANNER_SITE_PROFILE",
            "TFLPLANNER_SESSION_PKGS", "TFLPLANNER_GUARD", "TFLPLANNER_GUARD_FILE", "TFLPLANNER_GUARD_LANG")
  expect_setequal(names(out), c("R_LIBS", mine, "HOME", "PATH"))
  expect_identical(unname(out[["TFLPLANNER_SITE_LIBS"]]), "false")
  expect_identical(unname(out[["TFLPLANNER_GUARD"]]), "say")
  expect_false(any(grepl("[\r\n]", out[intersect(c("R_LIBS", mine), names(out))])))
})

test_that("6-6-6-4: decisions.md is merged: request 1's decision is in request 2's first message, both kept", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  dec <- function(line) sprintf("<file path=\"decisions.md\">\n# Decisions\n\n%s\n</file>\n", line)
  seen <- local_api_mock(list(
    `demographics-1` = list(api_reply(paste0(
      dec("- D1 [all] treatment_var.SAF: TRT01A (default, Q1)"),
      draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])))),
    `ae-1` = list(api_reply(paste0(
      # (its own D1, a whole file of the old content: request 1's line dropped)
      dec("- D1 [ADAE] teae.where: TRTEMFL == \"Y\" (default, Q1)"),
      draft_reply("T-14-3-1", api_study_cache$good[["T-14-3-1"]]))))))
  res <- suppressMessages(tfl_ai_api_run(d, requests = c("demographics-1", "ae-1"), connection = "claude"))
  expect_identical(res$status, c("ok", "ok"))
  u2 <- seen$bodies[[2L]]$messages[[1L]]$content[[1L]]$text
  expect_match(u2, "treatment_var.SAF: TRT01A", fixed = TRUE)
  # (defaults.md: the check of request 1 wrote it)
  expect_match(u2, "=== FILE: defaults.md ===", fixed = TRUE)
  dd <- tfl_ai_decisions_read(d)
  expect_identical(dd$topic[!is.na(dd$topic)], c("treatment_var.SAF", "teae.where"))
  expect_identical(anyDuplicated(dd$id[!is.na(dd$id)]), 0L)
})

test_that("6-6-5-2: fallback models and Bedrock ids are priced; usage.iterations priced each; no price: at least", {
  u <- c(input = 1e6, output = 0, cache_write = 0, cache_read = 0)
  expect_identical(.ai_api_cost("claude-opus-4-8", u), 5)
  expect_identical(.ai_api_cost("claude-sonnet-5", u), 2)
  expect_identical(.ai_api_cost("claude-sonnet-5-5", u), 2)
  for (p in c("anthropic.", "us.anthropic.", "global.anthropic.")) {
    expect_identical(.ai_api_cost(paste0(p, "claude-opus-5-5"), u), 4)
  }
  # (bedrock-runtime: a region-prefixed profile ID, or an ARN of one)
  for (m in c("jp.anthropic.claude-sonnet-5-5", "au.anthropic.claude-sonnet-5-5", "eu.anthropic.claude-sonnet-5-5",
              "arn:aws:bedrock:us-east-1:123456789012:inference-profile/jp.anthropic.claude-sonnet-5-5")) {
    expect_identical(.ai_api_cost(m, u), 2)
  }
  res <- list(model = "claude-opus-4-8", usage = list(
    input_tokens = 1000000L, output_tokens = 0L,
    iterations = list(list(type = "message", input_tokens = 1000000L, output_tokens = 0L),
                      list(type = "fallback_message", model = "claude-opus-4-8",
                           input_tokens = 1000000L, output_tokens = 0L))))
  expect_identical(.ai_api_round_cost(res, "claude-opus-5-5"), list(usd = 9, unpriced = 0L))
  expect_identical(.ai_api_usage(res, "claude-opus-5-5")[["input"]], 2000000L)
  expect_identical(.ai_api_round_cost(list(model = "claude-x-1", usage = list(input_tokens = 5L)), "claude-x-1"),
                   list(usd = 0, unpriced = 1L))
  expect_identical(.ai_api_usd(0.5, 1L), "at least $0.5000; some rounds unpriced")
})

test_that("6-6-5-3: a round with no price leaves the total a number: at least", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  r1 <- api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]]))
  r1$body$model <- "claude-unknown-9"
  local_api_mock(list(`demographics-1` = list(r1),
                      `ae-1` = list(api_reply(draft_reply("T-14-3-1", api_study_cache$good[["T-14-3-1"]])))))
  msgs <- capture_messages(res <- tfl_ai_api_run(d, requests = c("demographics-1", "ae-1"), connection = "claude"))
  expect_true(any(grepl("Total cost: at least $0.0586; some rounds unpriced", msgs, fixed = TRUE)))
  expect_false(anyNA(res$cost_usd))
  expect_output(print(res), "at least $0.0586", fixed = TRUE)
  expect_output(print(res[, c("request", "status")]), "Total cost: -")
})

test_that("6-6-1-7: an interrupt during the check: the round's row is in run.csv and the result", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  local_api_mock(list(`demographics-1` = list(api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])))))
  local_mocked_bindings(.ai_api_check = function(study_dir, request, ...) {
    stop(structure(class = c("interrupt", "condition"), list(message = "", call = NULL)))
  })
  res <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_identical(res$status, "stopped")
  expect_identical(res$input_tokens, 20300L)
  expect_gt(res$cost_usd, 0)
  rc <- utils::read.csv(file.path(attr(res, "log_dir"), "run.csv"), stringsAsFactors = FALSE)
  expect_identical(rc$request, "demographics-1")
  expect_identical(rc$input_tokens, 300L)
  expect_true(is.na(rc$check))
})

test_that("6-6-1-13: an error that is not the API's stops that request only; the total still shown", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  local_api_mock(list(`demographics-1` = list(api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]]))),
                      `ae-1` = list(api_reply(draft_reply("T-14-3-1", api_study_cache$good[["T-14-3-1"]])))))
  real <- .ai_api_write_files
  local_mocked_bindings(.ai_api_write_files = function(study_dir, files, ids, ...) {
    if ("T-14-1-1" %in% ids) stop("cannot open file 'x.yml': Permission denied")
    real(study_dir, files, ids)
  })
  msgs <- capture_messages(res <- tfl_ai_api_run(d, requests = c("demographics-1", "ae-1"), connection = "claude"))
  expect_identical(res$status, c("stopped", "ok"))
  expect_match(res$reason[1L], "^error: .*Permission denied")
  expect_identical(res$input_tokens[1L], 20300L)
  expect_true(any(grepl("Total cost: $0.1172", msgs, fixed = TRUE)))
})

test_that("a BLOCKER on T-14-1-10 does not block T-14-1-1", {
  expect_true(.ai_api_names_id("T-14-1-1", "Q1 BLOCKER [x] T-14-1-1: why"))
  expect_true(.ai_api_names_id("T-14-1-1", "for T-14-1-1."))
  expect_false(.ai_api_names_id("T-14-1-1", "Q1 BLOCKER [x] T-14-1-10: why"))
  expect_false(.ai_api_names_id("T-14-1-1", "T-14-1-1.2"))
})

test_that("6-6-1-13: a time-out is its own stage: the reply may have been billed", {
  local_api_run_home()
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) {
    list(status = NA_integer_, error = "Timeout was reached", timeout = TRUE)
  })
  e <- tryCatch(.ai_api_send("claude", list(model = "x"), NULL), error = function(e) e)
  expect_identical(e$stage, "timeout")
  expect_match(conditionMessage(e), "billed", fixed = TRUE)
  expect_no_match(conditionMessage(e), "no network", fixed = TRUE)
})

test_that("max_tokens: 16000 by default, set by the argument", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  seen <- local_api_mock(list(`demographics-1` = list(api_reply("", stop_reason = "max_tokens"))))
  res <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_identical(seen$bodies[[1L]]$max_tokens, 16000L)
  res <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude", max_tokens = 8000))
  expect_identical(seen$bodies[[2L]]$max_tokens, 8000L)
  expect_identical(res$reason, "the reply reached the length limit (max_tokens 8000)")
})

test_that("6-6-4-3: a review left out for want of rounds is said", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  y <- yaml::read_yaml(file.path(d, "study.yml"))
  y$ai$review <- NULL
  write_study_yml(d, y)
  local_mocked_bindings(.ai_api_repair_rounds = function(study_dir) 0L)
  local_api_mock(list(`demographics-1` = list(api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])))))
  res <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_identical(res$status, "ok")
  expect_identical(res$reason, "review not done: study.yml's ai: repair_rounds is 0")
})

test_that("a failure on the PC is not sent back as a repair: the request stops", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  seen <- local_api_mock(list(`demographics-1` = list(api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])))))
  local_mocked_bindings(.ai_api_check = function(study_dir, request, ...) {
    list(res = simpleError("the study could not be read: study.yml: bad indentation"), warnings = character())
  })
  res <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_identical(res$status, "stopped")
  expect_identical(res$rounds, 1L)
  expect_match(res$reason, "the check stopped: the study could not be read", fixed = TRUE)
  expect_length(seen$bodies, 1L)
  # a locked output file in the build: the same
  rows <- data.frame(output_id = "T-14-1-1", request = "demographics-1", status = "ok", built = NA_character_,
                     rtf_problem = "cannot open file 'output/t.rtf': Permission denied", first = NA_character_,
                     stringsAsFactors = FALSE)
  v <- .ai_api_verdict(list(res = list(reports = rows, next_kind = list())), "demographics-1", list())
  expect_identical(v$kind, "pc")
})

test_that("6-6-1-10: questions-end.md is merged, its lines kept", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "ai"))
  writeLines(c("# Questions", "- Q1 [ae-1] T-14-3-1: TRTEMFL?"), file.path(d, "ai", "questions-end.md"))
  expect_identical(.ai_api_merge(d, "questions-end.md", "# Questions\n- Q1 [demographics-1] T-14-1-1: TRT01A?"), 1L)
  expect_identical(readLines(file.path(d, "ai", "questions-end.md")),
                   c("# Questions", "- Q1 [ae-1] T-14-3-1: TRTEMFL?", "- Q1 [demographics-1] T-14-1-1: TRT01A?"))
})

# The study given documents as tfl_ai_prepare(docs = ) keeps them: placed in
# ai/docs/ as text, listed in ai/agent_inputs.yml
api_study_docs <- function(d, files) {
  p <- .ai_docs_place(d, files)
  .ai_agent_inputs_write(d, templates = TRUE, adam = "adam", book = NULL, reads = character(),
                         docs = p$refs, docs_from = p$from, max_reads = 3L)
}

test_that("6-6-1-15, 6-6-1-15-1: the study's documents go with every request, named with their tokens before sending", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("xml2")
  d <- api_study()
  local_api_run_home()
  src <- withr::local_tempdir()
  writeLines(c("<html><body><h1>5.2 Analysis sets</h1>",
               "<p>Efficacy is analysed in the FAS.</p></body></html>"), file.path(src, "sap.html"))
  writeLines("Visit windows: Week 4 is Day 15 to 42.", file.path(src, "guide.md"))
  api_study_docs(d, file.path(src, c("sap.html", "guide.md")))
  seen <- local_api_mock(list())
  msgs <- capture_messages(res <- tfl_ai_api_run(d, connection = "claude", dry_run = TRUE))
  expect_length(seen$calls, 0L)
  expect_gt(nrow(res), 1L)
  body <- lapply(file.path(attr(res, "log_dir"), paste0(res$request, "-round1-request.json")),
                 jsonlite::fromJSON, simplifyVector = FALSE)
  s1 <- unique(vapply(body, function(b) b$system[[1L]]$text, ""))
  # the same cached block for every request, the text of each document in it
  expect_length(s1, 1L)
  expect_false(is.null(body[[1L]]$system[[1L]]$cache_control))
  expect_match(s1, "=== FILE: docs/sap.md ===", fixed = TRUE)
  expect_match(s1, "Efficacy is analysed in the FAS.", fixed = TRUE)
  expect_match(s1, "=== FILE: docs/guide.md ===\nVisit windows: Week 4 is Day 15 to 42.", fixed = TRUE)
  expect_no_match(s1, "No document", fixed = TRUE)
  expect_match(body[[1L]]$system[[2L]]$text, "=== FILE: instructions-", fixed = TRUE)
  say <- msgs[startsWith(msgs, "Documents sent with every request: ")]
  expect_length(say, 1L)
  expect_match(say, "docs/sap\\.md \\(about [0-9,]+ tokens\\), docs/guide\\.md \\(about [0-9,]+ tokens\\)")
  expect_no_match(say, "$", fixed = TRUE)
  expect_false(any(grepl("documents are large", msgs, fixed = TRUE)))
  # large documents: a warning, still sent
  local_mocked_bindings(.ai_api_docs_large = 10L)
  msgs <- capture_messages(tfl_ai_api_run(d, requests = "ae-1", connection = "claude", dry_run = TRUE))
  expect_true(any(grepl("Warning: the documents are large (about ", msgs, fixed = TRUE)))
})

test_that("6-6-1-15: no document, or one that cannot be sent, is said to the model and to the person", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  msgs <- capture_messages(.ai_api_docs_say(.ai_api_docs(d)))
  expect_match(msgs, "Documents sent with every request: none", fixed = TRUE)
  expect_match(.ai_api_system(d, "table")[[1L]]$text, "No document (a SAP, a data guide) was given", fixed = TRUE)
  # one taken away after the study was prepared
  src <- withr::local_tempdir()
  writeLines("The FAS.", file.path(src, "sap.md"))
  api_study_docs(d, file.path(src, "sap.md"))
  unlink(file.path(d, "ai", "docs", "sap.md"))
  msgs <- capture_messages(.ai_api_docs_say(.ai_api_docs(d)))
  expect_true(any(grepl("Warning: not sent, the file is not there or is no text: ai/docs/sap.md", msgs, fixed = TRUE)))
  expect_match(.ai_api_system(d, "table")[[1L]]$text,
               "Not in this conversation, though AGENTS.md may name them: docs/sap.md", fixed = TRUE)
})

test_that("6-4-3-3, 6-4-3-4: a data check's warning reaches the verdict and the repair; a reply that leaves it with a question ends the loop", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  # (fictional data: one subject's ADSL record twice)
  sl <- haven::read_xpt(file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(rbind(sl, sl[which(sl$SAFFL %in% "Y")[1L], ]), file.path(d, "adam", "adsl.xpt"))
  ask <- api_reply(paste0("<questions>\nQ1 [demographics-1] T-14-1-1: ADSL has a subject twice; ",
                          "is that the data's error? -- default taken: the draft as it is\n",
                          "</questions>\n<summary>left as it is</summary>"))
  seen <- local_api_mock(list(`demographics-1` = list(
    api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])), ask, ask)))
  res <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "claude"))
  expect_identical(res$status, "warning")
  expect_identical(res$rounds, 2L)
  expect_length(seen$bodies, 2L)
  sent <- seen$bodies[[2L]]$messages[[3L]]$content[[1L]]$text
  expect_match(sent, "=== FILE: repairs/demographics-1-check.md ===", fixed = TRUE)
  expect_match(sent, "n counts records, not subjects", fixed = TRUE)
  expect_match(sent, "write a question for the statistician", fixed = TRUE)
})

test_that("6-6-2-7: a whole run on a bedrock_runtime connection: the address, the body without model, a repair round, the cost, the dry run's estimate", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("httr2")
  d <- api_study()
  local_api_run_home()
  withr::local_envvar(AWS_BEARER_TOKEN_BEDROCK = "bedrock-fictional-key")
  tfl_ai_api_connection_save("rt", "bedrock_runtime", model = "jp.anthropic.claude-sonnet-5-5", region = "ap-northeast-1")
  replies <- list(api_reply(draft_reply("T-14-1-1", bad_yml("T-14-1-1"))),
                  api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])))
  reqs <- list()
  httr2::local_mocked_responses(function(req) {
    reqs[[length(reqs) + 1L]] <<- req
    httr2::response_json(200L, body = replies[[min(length(reqs), 2L)]]$body)
  })
  dry <- capture_messages(tfl_ai_api_run(d, requests = "demographics-1", connection = "rt", dry_run = TRUE))
  expect_length(reqs, 0L)
  expect_match(dry[grepl("Input to send", dry, fixed = TRUE)], "an estimate: characters / 3.5, nothing sent", fixed = TRUE)
  res <- suppressMessages(tfl_ai_api_run(d, requests = "demographics-1", connection = "rt"))
  expect_identical(res$status, "ok")
  expect_identical(res$rounds, 2L)
  expect_length(reqs, 2L)
  for (r in reqs) {
    expect_identical(r$url, "https://bedrock-runtime.ap-northeast-1.amazonaws.com/model/jp.anthropic.claude-sonnet-5-5/invoke")
    b <- r$body$data
    expect_identical(b$anthropic_version, "bedrock-2023-05-31")
    expect_null(b$model)
    expect_null(b$fallbacks)
    expect_identical(b$thinking$type, "adaptive")
    expect_false(is.null(b$system[[1L]]$cache_control))
    expect_null(httr2::req_get_headers(r, redacted = "reveal")$`anthropic-version`)
  }
  expect_length(reqs[[2L]]$body$data$messages, 3L)
  # the cost is the Sonnet 5.5 price of the replies' usage, not "unknown"
  expect_false(is.na(res$cost_usd))
  expect_gt(res$cost_usd, 0)
})
