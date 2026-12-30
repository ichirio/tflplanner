# The AWS keys of a "sigv4" connection in the OS keyring (6-6-3-1-1 .. 6-6-3-1-3, 6-6-3-2,
# 6-6-3-4-1; expired keys 6-6-2-4-1, 6-6-1-13-1):
# three made-up values as one set, the keyring a fake with Windows' limit of
# 2,560 bytes an entry, the transport the mock.  No real key, keyring,
# address or request.

local_aws_home <- function(env = parent.frame()) {
  withr::local_options(tflplanner.home = withr::local_tempdir(.local_envir = env), .local_envir = env)
  withr::local_envvar(c(AWS_ACCESS_KEY_ID = NA, AWS_SECRET_ACCESS_KEY = NA, AWS_SESSION_TOKEN = NA),
                      .local_envir = env)
  tfl_ai_api_connection_save("aws", "bedrock_runtime", model = "jp.anthropic.claude-sonnet-5-5",
                             region = "ap-northeast-1", auth = "sigv4")
}

test_that("6-6-3-1, 6-6-3-1-1: the three values are one set in the keyring, a long token in parts under Windows' limit", {
  local_aws_home()
  ring <- local_fake_ring()
  for (n in c(900L, 2000L, 4000L)) {
    k <- fake_aws(n)
    .ai_api_key_store("aws", k)
    expect_lte(max(nchar(unlist(ring$stored), "bytes")), 2560L)
    sec <- .ai_api_secret("aws")
    expect_identical(sec$where, "keyring")
    expect_identical(sec$value, k, info = n)
  }
  expect_setequal(names(ring$stored), c("aws#aws", "aws#aws-token-1", "aws#aws-token-2"))
  # a shorter set replaces the longer one as a whole: no part of it stays
  k <- fake_aws(900L)
  .ai_api_key_store("aws", k)
  expect_setequal(names(ring$stored), c("aws#aws", "aws#aws-token-1"))
  expect_identical(.ai_api_secret("aws")$value, k)
  # long-term keys have no token
  .ai_api_key_store("aws", list(id = "AKIAFICTIONAL0000TEST", secret = k$secret, token = ""))
  expect_identical(names(ring$stored), "aws#aws")
  expect_null(.ai_api_secret("aws")$value$token)
  expect_identical(tfl_ai_api_key_where("aws"), "keyring")
})

test_that("6-6-3-2: all three come from one place, the keyring first; never some from each", {
  local_aws_home()
  ring <- local_fake_ring()
  withr::local_envvar(c(AWS_ACCESS_KEY_ID = "ENVFICTIONALID", AWS_SECRET_ACCESS_KEY = "env-fictional-secret",
                        AWS_SESSION_TOKEN = "env-fictional-token"))
  expect_identical(.ai_api_secret("aws"), list(value = list(id = "ENVFICTIONALID", secret = "env-fictional-secret",
                                                            token = "env-fictional-token"), where = "env"))
  # a keyring set without a token: the environment's token is not added
  .ai_api_key_store("aws", list(id = "AKIAFICTIONAL0000TEST", secret = "ring-fictional-secret", token = NULL))
  sec <- .ai_api_secret("aws")
  expect_identical(sec$where, "keyring")
  expect_identical(sec$value, list(id = "AKIAFICTIONAL0000TEST", secret = "ring-fictional-secret", token = NULL))
  # a set with a part missing is no set: the environment's, whole
  k <- fake_aws(4000L)
  .ai_api_key_store("aws", k)
  ring$stored[["aws#aws-token-2"]] <- NULL
  expect_identical(.ai_api_secret("aws")$where, "env")
  expect_identical(.ai_api_secret("aws")$value$token, "env-fictional-token")
})

test_that("6-6-3-1-2: a temporary key (ASIA) without its session token is not saved; a save empties the last test", {
  local_aws_home()
  ring <- local_fake_ring()
  expect_error(.ai_api_key_store("aws", list(id = "ASIAFICTIONAL0000TEST", secret = "s3cret-fictional", token = "")),
               class = "tflplanner_aws_token_needed")
  expect_length(ring$stored, 0L)
  expect_error(.ai_api_key_store("aws", list(id = "", secret = "x", token = "")), "access key ID")
  .ai_api_last_test_set("aws", error = list(stage = "auth", status = 403L))
  expect_false(is.null(.ai_api_settings_read()[["aws"]]$last_test))
  .ai_api_key_store("aws", fake_aws())
  expect_null(.ai_api_settings_read()[["aws"]]$last_test)
})

test_that("6-6-3-1-1: a keyring that refuses: nothing is kept, and the message holds no value", {
  local_aws_home()
  ring <- local_fake_ring()
  .ai_api_key_store("aws", fake_aws(900L))
  k <- fake_aws(4000L)
  ring$fail_on <- "aws#aws-token-2"
  e <- tryCatch(.ai_api_key_store("aws", k), error = function(e) conditionMessage(e))
  expect_match(e, "were not saved", fixed = TRUE)
  for (v in c(unlist(k), substr(k$token, 2001L, 2100L))) expect_no_match(e, v, fixed = TRUE)
  expect_length(ring$stored, 0L)
  expect_identical(.ai_api_secret("aws")$where, "none")
})

test_that("6-6-3-1-1: tfl_ai_api_key_set() asks for the three with hidden input, and needs an interactive session", {
  local_aws_home()
  ring <- local_fake_ring()
  expect_identical(names(formals(tfl_ai_api_key_set)), "name")
  k <- fake_aws()
  asked <- character()
  testthat::local_mocked_bindings(.need_pkg = function(...) invisible())
  # (not interactive: said, nothing asked)
  testthat::local_mocked_bindings(.ai_api_interactive = function() FALSE)
  expect_error(tfl_ai_api_key_set("aws"), "interactive R session", fixed = TRUE)
  testthat::local_mocked_bindings(
    .ai_api_interactive = function() TRUE,
    .ai_api_ask_hidden = function(prompt) {
      asked <<- c(asked, prompt)
      k[[length(asked)]]
    })
  tfl_ai_api_key_set("aws")
  expect_length(asked, 3L)
  expect_identical(.ai_api_secret("aws")$value, k)
  for (v in unlist(k)) expect_no_match(paste(asked, collapse = " "), v, fixed = TRUE)
})

test_that("6-6-2-4-1: expired AWS keys are said as expired, not as auth refused; new keys are read at the next request", {
  local_aws_home()
  ring <- local_fake_ring()
  k <- fake_aws()
  .ai_api_key_store("aws", k)
  seen <- list()
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) {
    v <- .ai_api_secret(connection)$value
    seen[[length(seen) + 1L]] <<- v$id
    if (identical(v$id, k$id)) {
      return(list(status = 403L, body = list(message = "The security token included in the request is expired",
                                             `__type` = "ExpiredTokenException")))
    }
    list(status = 200L, body = list(model = "m", content = list(list(type = "text", text = "OK")),
                                    usage = list(input_tokens = 1L, output_tokens = 1L)))
  })
  e <- tryCatch(tfl_ai_api_connection_test("aws"), error = function(e) e)
  expect_s3_class(e, "tflplanner_ai_api_error")
  expect_identical(e$stage, "expired")
  expect_match(conditionMessage(e), "the AWS keys have expired", fixed = TRUE)
  expect_match(conditionMessage(e), "AWS access portal", fixed = TRUE)
  for (v in unlist(k)) expect_no_match(conditionMessage(e), v, fixed = TRUE)
  # new keys saved: the very next request signs with them
  .ai_api_key_store("aws", list(id = "ASIAFICTIONALNEW0TEST", secret = "new-fictional-secret", token = "new-fictional-token"))
  expect_true(tfl_ai_api_connection_test("aws")$auth_ok)
  expect_identical(unlist(seen), c(k$id, "ASIAFICTIONALNEW0TEST"))
  # the screen's words, in Japanese too
  ja <- function(x) tr(x, "ja")
  expect_identical(.ai_settings_stage("expired", ja), "AWS のキーの有効期限が切れています")
})

test_that("6-6-3-3, 6-6-1-13-1: a run and a job with the keyring's AWS keys leave the values in no file, option or message", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_aws_home()
  ring <- local_fake_ring()
  k <- fake_aws(4000L)
  .ai_api_key_store("aws", k)
  testthat::local_mocked_bindings(
    .ai_api_job_spawn = function(log, study_dir) list(get_pid = function() NA_integer_),
    .record_run = function(...) NULL)
  # the first request's keys have expired: the job stops there, the rest is not tried
  mock <- local_api_mock(list(
    `demographics-1` = list(list(status = 403L, body = paste0(
      "ExpiredTokenException: The security token included in the request is expired (", k$token, ")"))),
    `ae-1` = list(api_reply(draft_reply("T-14-3-1", api_study_cache$good[["T-14-3-1"]])))))
  msgs <- capture_messages({
    j <- tfl_ai_api_start(d, requests = c("demographics-1", "ae-1"), connection = "aws")
    .ai_api_job_main(j$log_dir)
  })
  st <- jsonlite::read_json(file.path(j$log_dir, "job.json"))
  expect_identical(st$status, list(`demographics-1` = "stopped", `ae-1` = "stopped"))
  # the job keeps why, for the screen (the token AWS's text held is not in it: the search below)
  expect_identical(st$why$kind, "expired")
  jl <- tfl_ai_api_jobs(d)
  expect_identical(jl$why[jl$job == basename(j$log_dir)], "expired")
  expect_identical(sum(mock$calls == "messages"), 1L)
  expect_true(any(grepl("the AWS keys have expired", msgs, fixed = TRUE)))
  # the rest goes on once new keys are in
  j2 <- suppressMessages(tfl_ai_api_start(d, connection = "aws", rest = TRUE))
  expect_setequal(j2$requests, c("demographics-1", "ae-1"))
  # the values, and any piece of the token a part holds, are nowhere
  vals <- c(k$id, k$secret, substr(k$token, 1L, 40L), substr(k$token, 2001L, 2040L), substr(k$token, 3900L, 4000L))
  files <- unique(c(list.files(d, recursive = TRUE, full.names = TRUE, all.files = TRUE),
                    list.files(j$log_dir, recursive = TRUE, full.names = TRUE, all.files = TRUE),
                    list.files(j2$log_dir, recursive = TRUE, full.names = TRUE, all.files = TRUE),
                    list.files(tflplanner_home(), recursive = TRUE, full.names = TRUE, all.files = TRUE)))
  expect_true(all(c("job-in.rds", "job.json", "versions.txt") %in% basename(files)))
  expect_true(any(grepl("-request[.]json$", files)))
  for (f in files) {
    raw <- readBin(f, "raw", file.size(f))
    # (an .rds is read as the R object it holds, a text file as its bytes)
    txt <- if (grepl("[.]rds$", f)) paste(utils::capture.output(dput(readRDS(f))), collapse = "\n") else
      rawToChar(raw[raw != as.raw(0L)])
    for (v in vals) expect_false(grepl(v, txt, fixed = TRUE, useBytes = TRUE), info = f)
  }
  opts <- paste(utils::capture.output(dput(options()[grepl("^(tflplanner|tflspec|rtfreporter)[.]", names(options()))])),
                collapse = "\n")
  for (v in vals) {
    expect_false(grepl(v, opts, fixed = TRUE))
    expect_false(any(grepl(v, msgs, fixed = TRUE)))
  }
})

test_that("6-6-3-1-3: no keyring entry without a connection: deleting a connection, or saving it with another auth, deletes its key", {
  local_aws_home()
  ring <- local_fake_ring()
  tfl_ai_api_connection_save("b", "bedrock", region = "us-east-1")
  .ai_api_key_store("b", "bearer-fictional-token")
  .ai_api_key_store("aws", fake_aws(4000L))
  expect_length(ring$stored, 4L)
  tfl_ai_api_connection_delete("aws")
  expect_identical(names(ring$stored), "b")
  # the same name again: no key
  tfl_ai_api_connection_save("aws", "bedrock_runtime", model = "jp.anthropic.claude-sonnet-5-5",
                             region = "ap-northeast-1", auth = "sigv4")
  expect_identical(tfl_ai_api_key_where("aws"), "none")
  # saved again as it is: the key stays; with another auth: gone
  tfl_ai_api_connection_save("b", "bedrock", region = "us-east-1")
  expect_identical(tfl_ai_api_key_where("b"), "keyring")
  tfl_ai_api_connection_save("b", "bedrock", region = "us-east-1", auth = "sigv4")
  expect_length(ring$stored, 0L)
  # a broken set (a part beyond the head's count) goes too
  .ai_api_key_store("aws", fake_aws(900L))
  ring$stored[["aws#aws-token-2"]] <- "left-over"
  tfl_ai_api_connection_delete("aws")
  expect_length(ring$stored, 0L)
})
