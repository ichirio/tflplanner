# The AI connections, the settings' stores and the API's mock run
# (R/ai_store.R, R/ai_connect.R)

local_stores <- function(env = parent.frame()) {
  d <- tempfile("aistores")
  dir.create(d)
  withr::defer(unlink(d, recursive = TRUE), envir = env)
  st <- list(secret = .ai_secret_mock(found = "MY_KEY_VAR"),
             person = .ai_person_file(file.path(d, "person", "ai-connections.yml")),
             study = .ai_study_yml(), company = list(kind = "none", get = function(key) NULL))
  withr::local_options(tflplanner.ai_stores = st, .local_envir = env)
  list(dir = d, stores = st)
}

test_that("the stores come from one entrance, and a server can swap them", {
  s <- local_stores()
  expect_identical(.ai_stores()$secret$kind, "mock")
  expect_named(.ai_stores(), c("secret", "person", "study", "company"))
  withr::local_options(tflplanner.ai_stores = NULL, tflplanner.ai_secret = NULL)
  expect_identical(.ai_stores()$secret$kind, "mock")
})

test_that("the mock secret store tells only whether a key is there, and never reads one", {
  s <- local_stores()$stores$secret
  expect_true(s$has("MY_KEY_VAR"))
  expect_false(s$has("OTHER_VAR"))
  expect_error(s$get("MY_KEY_VAR"), "nothing")
})

test_that("the PC's secret store falls back to an environment variable without keyring", {
  skip_if(requireNamespace("keyring", quietly = TRUE))
  s <- .ai_secret_pc()
  expect_identical(s$kind, "env")
  withr::local_envvar(TFLP_TEST_NOT_A_KEY = "x")
  expect_true(s$has("TFLP_TEST_NOT_A_KEY"))
  expect_false(s$has("TFLP_TEST_UNSET_VAR"))
  expect_error(s$set("TFLP_TEST_NOT_A_KEY", "y"), "outside the app")
})

test_that("connections are written per person, never with a key", {
  s <- local_stores()
  c1 <- .ai_conn_new("Bedrock", "bedrock")
  c2 <- .ai_conn_new("Copilot", "vscode_copilot")
  .ai_conns_write(list(c1, c2))
  got <- .ai_conns()
  expect_identical(vapply(got, function(c) c$name, ""), c("Bedrock", "Copilot"))
  expect_identical(got[[2]]$instructions, ".github/copilot-instructions.md")
  # a field of a secret is dropped; a value like a key is refused
  bad <- c1
  bad$api_key <- "abc"
  .ai_conns_write(list(bad))
  expect_null(.ai_conns()[[1]]$api_key)
  bad <- c1
  bad$endpoint <- "sk-ant-api03-fake"
  expect_error(.ai_conns_write(list(bad)), "never written")
  txt <- readLines(s$stores$person$where())
  expect_false(any(grepl("sk-ant|api_key", txt)))
})

test_that("the study keeps the connection's name, its study.yml untouched", {
  s <- local_stores()
  d <- file.path(s$dir, "study")
  dir.create(d)
  writeLines(c("study_id: X", "ai:", "  run: one"), file.path(d, "study.yml"))
  expect_identical(.ai_study_conn(d), "")
  .ai_stores()$study$set(d, "connection", "Bedrock")
  expect_identical(.ai_study_conn(d), "Bedrock")
  # (tflspec's study.yml does not take ai: connection yet)
  expect_identical(readLines(file.path(d, "study.yml")), c("study_id: X", "ai:", "  run: one"))
  expect_error(.ai_stores()$study$set(d, "connection", "sk-ant-xyz"), "never written")
})

test_that("a kind decides the group and its fields", {
  expect_identical(.ai_kind_group("bedrock"), "api")
  expect_identical(.ai_kind_group("codex"), "agent")
  expect_true("region" %in% .ai_kind_fields("bedrock"))
  expect_false("region" %in% .ai_kind_fields("anthropic"))
  expect_identical(.ai_kind_instructions("claude_app"), "CLAUDE.md")
  expect_setequal(.ai_kinds()$id[.ai_kinds()$tested & .ai_kinds()$group == "api"], c("anthropic", "bedrock"))
})

test_that("the mock run sends, checks, sends again at most max_rounds times, and adds up the cost", {
  req <- data.frame(request = c("T-DM", "T-AE", "T-LB", "F-KM", "L-SAE"),
                    outputs = c("14.1.1, 14.1.2", "14.3.1.1", "14.3.4.1", "14.2.1", "16.2.7.1"),
                    chars = c(7000, 6000, 6500, 5000, 5500), stringsAsFactors = FALSE)
  conn <- .ai_conn_new("A", "anthropic")
  st <- .ai_run_new(req, conn)
  st <- .ai_run_step(st)
  expect_identical(st$reqs$status[1], "sending")
  st <- .ai_run_all(st)
  expect_false(st$running)
  expect_true(all(st$reqs$status %in% c("ok", "warning", "error")))
  expect_true(all(st$reqs$round <= conn$max_rounds + 1L))
  expect_gt(sum(st$reqs$cost), 0)
  s <- .ai_run_sum(st)
  expect_identical(s$done, 5L)
  # the first request writes the cache, the others read it
  expect_gt(st$reqs$cache[2], 0)
  co <- .ai_run_collected(st)
  expect_setequal(co$reports$output_id, c("14.1.1", "14.1.2", "14.3.1.1", "14.3.4.1", "14.2.1", "16.2.7.1"))
  expect_true(all(co$checks$reports$level %in% c("OK", "WARNING", "ERROR")))
})

test_that("a stop asked ends the run after the reply in hand", {
  req <- data.frame(request = c("T-DM", "T-AE", "F-KM"), outputs = c("1", "2", "3"), chars = 5000,
                    stringsAsFactors = FALSE)
  st <- .ai_run_new(req, .ai_conn_new("A", "anthropic"))
  for (i in 1:3) st <- .ai_run_step(st)
  st$stop_asked <- TRUE
  st <- .ai_run_all(st)
  expect_true(any(st$reqs$status == "stopped"))
})

test_that("only the answers that differ from the default send their requests again", {
  qs <- data.frame(request = c("A", "B", "C"), output_id = c("1", "2", "3"), question = "q",
                   default = c("SAF", "ITT", "Yes"), keep = c(FALSE, TRUE, FALSE),
                   answer = c("FAS", "", "Yes"), stringsAsFactors = FALSE)
  expect_identical(.ai_changed_requests(qs), "A")
  d <- tempfile("dec")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  .ai_decisions_write(d, qs)
  expect_match(paste(readLines(file.path(d, "ai", "decisions.md")), collapse = "\n"), "answer: FAS")
})

test_that("the estimate grows with the rounds and is 0 for nothing", {
  conn <- .ai_conn_new("A", "anthropic")
  expect_identical(.ai_estimate(numeric(), conn)$n, 0L)
  e <- .ai_estimate(c(9000, 9000), conn)
  expect_gt(e$high, e$low)
  expect_equal(.ai_prices_of(conn)[["input"]], 4)
})

test_that("an agent's pointer file says to read the kit, and is not written over", {
  d <- tempfile("agent")
  dir.create(file.path(d, "ai"), recursive = TRUE)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  conn <- .ai_conn_new("C", "vscode_copilot")
  expect_false(.ai_agent_files(d, conn)$kit)
  writeLines("kit", file.path(d, "ai", "AGENTS.md"))
  expect_false(.ai_agent_files(d, conn)$pointer)
  expect_true(.ai_pointer_write(d, conn))
  expect_true(.ai_agent_files(d, conn)$pointer)
  expect_false(.ai_pointer_write(d, conn))
  expect_match(readLines(file.path(d, ".github", "copilot-instructions.md")), "ai/AGENTS.md")
})
