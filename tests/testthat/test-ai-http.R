# The API's transport (R/ai_http.R) and the live run (R/ai_api_run.R):
# SigV4 against AWS's published test vectors, the request of each provider,
# the AWS credential chain's order, errors and redaction, and one run end to
# end against a local stand-in server (ai-mock-server.R).  Nothing is sent
# to an AI; every key here is made up.

aws_ex <- list(access_key_id = "AKIDEXAMPLE", secret_access_key = "wJalrXUtnFEMI/K7MDENG+bPxRfiCYEXAMPLEKEY",
               session_token = "")
t_ex <- as.POSIXct("2015-08-30 12:36:00", tz = "UTC")
sig_of <- function(h) sub("^.*Signature=", "", h[["Authorization"]])

test_that("SigV4 gives AWS's published signatures (aws-c-auth v4 suite)", {
  # get-vanilla
  h <- .ai_sigv4("GET", "https://example.amazonaws.com/", character(), raw(), aws_ex, "us-east-1", "service", t_ex)
  expect_identical(attr(h, "canonical"), paste(
    "GET", "/", "", "host:example.amazonaws.com", "x-amz-date:20150830T123600Z", "", "host;x-amz-date",
    "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855", sep = "\n"))
  expect_identical(sig_of(h), "5fa00fa31553b73ebf1942676e86291e8372ff2a2260956d9b8aae1d763fbf31")
  # get-vanilla-with-session-token
  tok <- aws_ex
  tok$session_token <- "6e86291e8372ff2a2260956d9b8aae1d763fbf315fa00fa31553b73ebf194267"
  h <- .ai_sigv4("GET", "https://example.amazonaws.com/", character(), raw(), tok, "us-east-1", "service", t_ex)
  expect_identical(sig_of(h), "07ec1639c89043aa0e3e2de82b96708f198cceab042d4a97044c66dd9f74e7f8")
  expect_identical(h[["x-amz-security-token"]], tok$session_token)
  # post-x-www-form-urlencoded (a body signed)
  body <- charToRaw("Param1=value1")
  h <- .ai_sigv4("POST", "https://example.amazonaws.com/",
                 c(`Content-Type` = "application/x-www-form-urlencoded", `Content-Length` = "13",
                   `x-amz-content-sha256` = .ai_sha256_hex(body)), body, aws_ex, "us-east-1", "service", t_ex)
  expect_identical(sig_of(h), "d3875051da38690788ef43de4db0d8f280229d82040bfac253562e56c3f20e0b")
})

test_that("the path is encoded once on the wire and twice when signed", {
  conn <- list(kind = "bedrock", region = "us-west-2",
               model = "arn:aws:bedrock:us-west-2:123456789012:inference-profile/global.anthropic.claude-opus-5-5")
  u <- .ai_url(conn, "us-west-2")
  expect_match(u, "/model/arn%3Aaws%3Abedrock%3Aus-west-2%3A123456789012%3Ainference-profile%2Fglobal", fixed = TRUE)
  h <- .ai_sigv4("POST", u, character(), raw(), aws_ex, "us-west-2", "bedrock", t_ex)
  expect_match(attr(h, "canonical"), "/model/arn%253Aaws%253Abedrock", fixed = TRUE)
})

key_store <- function(value = "sk-ant-test-0123456789abcdef") {
  list(kind = "test", has = function(ref) TRUE, get = function(ref) value)
}

test_that("Anthropic: the Messages API's URL, headers and body", {
  conn <- .ai_conn_new("A", "anthropic")
  conn$model <- "claude-sonnet-5-5"
  sys <- list(.ai_block("kit", cache = TRUE))
  req <- .ai_http_req(conn, .ai_body(conn, sys, list(list(role = "user", content = list(.ai_block("hi"))))),
                      key_store())
  expect_identical(req$url, "https://api.anthropic.com/v1/messages")
  expect_identical(req$headers[["x-api-key"]], "sk-ant-test-0123456789abcdef")
  expect_identical(req$headers[["anthropic-version"]], "2023-06-01")
  b <- jsonlite::fromJSON(rawToChar(req$body), simplifyVector = FALSE)
  expect_identical(b$model, "claude-sonnet-5-5")
  expect_null(b$anthropic_version)
  expect_identical(b$thinking$type, "adaptive")
  expect_identical(b$output_config$effort, "medium")
  expect_identical(b$system[[1]]$cache_control$type, "ephemeral")
  # a gateway's base URL
  conn$endpoint <- "https://gw.example.com/anthropic/"
  expect_identical(.ai_url(conn), "https://gw.example.com/anthropic/v1/messages")
})

test_that("Bedrock: InvokeModel's URL, body without model, signed for service bedrock", {
  conn <- .ai_conn_new("B", "bedrock")
  conn$region <- "ap-northeast-1"
  conn$model <- "global.anthropic.claude-sonnet-5-5"
  aws <- function(conn) c(aws_ex, source = "test")
  req <- .ai_http_req(conn, .ai_body(conn, NULL, list(list(role = "user", content = list(.ai_block("hi"))))),
                      key_store(), aws = aws, time = t_ex)
  expect_identical(req$url, paste0("https://bedrock-runtime.ap-northeast-1.amazonaws.com/model/",
                                   "global.anthropic.claude-sonnet-5-5/invoke"))
  b <- jsonlite::fromJSON(rawToChar(req$body), simplifyVector = FALSE)
  expect_identical(b$anthropic_version, "bedrock-2023-05-31")
  expect_null(b$model)
  expect_null(b$cache_control)
  expect_match(req$headers[["Authorization"]],
               "^AWS4-HMAC-SHA256 Credential=AKIDEXAMPLE/20150830/ap-northeast-1/bedrock/aws4_request, ")
  expect_match(req$headers[["Authorization"]], "SignedHeaders=accept;content-type;host;x-amz-date,", fixed = TRUE)
  expect_identical(req$headers[["x-amz-date"]], "20150830T123600Z")
  expect_false("x-api-key" %in% names(req$headers))
  # the Bedrock API key: Bearer, nothing signed
  conn$auth <- "api_key"
  expect_identical(.ai_key_ref(conn), "AWS_BEARER_TOKEN_BEDROCK")
  req <- .ai_http_req(conn, .ai_body(conn, NULL, list()), key_store("ABSKbedrocktoken0123456789"))
  expect_identical(req$headers[["Authorization"]], "Bearer ABSKbedrocktoken0123456789")
  expect_false("x-amz-date" %in% names(req$headers))
  # no region: an error, not a request
  conn$region <- ""
  withr::local_envvar(AWS_REGION = NA, AWS_DEFAULT_REGION = NA, AWS_CONFIG_FILE = tempfile())
  expect_error(.ai_http_req(conn, .ai_body(conn, NULL, list()), key_store()), "region")
})

aws_env <- function(...) {
  v <- c(...)
  function(name) if (name %in% names(v)) v[[name]] else ""
}
no_http <- function(url, method = "GET", headers = character(), timeout = 2) list(status = 404L, body = "")

test_that("AWS credentials come in AWS's order", {
  d <- tempfile("aws")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  cfg <- file.path(d, "config")
  crd <- file.path(d, "credentials")
  writeLines(c("[default]", "aws_access_key_id = AKIDPROFILE", "aws_secret_access_key = s3cr3tprofile",
               "[sso]", "aws_access_key_id = AKIDSSOSTATIC"), crd)
  writeLines(c("[default]", "region = eu-west-1", "[profile proc]", "credential_process = my-tool",
               "[profile ssoonly]", "sso_session = corp", "sso_account_id = 1"), cfg)
  files <- c(AWS_CONFIG_FILE = cfg, AWS_SHARED_CREDENTIALS_FILE = crd)
  # 1 the environment first
  e <- aws_env(files, AWS_ACCESS_KEY_ID = "AKIDENV", AWS_SECRET_ACCESS_KEY = "envsecret", AWS_SESSION_TOKEN = "tok")
  cr <- .ai_aws_credentials(list(), e, no_http)
  expect_identical(cr$access_key_id, "AKIDENV")
  expect_identical(cr$session_token, "tok")
  expect_identical(cr$source, "environment variables")
  # 3 then the profile (a named profile alone, the environment skipped)
  expect_identical(.ai_aws_credentials(list(), aws_env(files), no_http)$source, "profile default")
  run <- function(cmd) list(Version = 1, AccessKeyId = "AKIDPROC", SecretAccessKey = "procsecret")
  cr <- .ai_aws_credentials(list(aws_profile = "proc"), e, no_http, run)
  expect_identical(cr$access_key_id, "AKIDPROC")
  expect_error(.ai_aws_credentials(list(aws_profile = "ssoonly"), e, no_http), "credential_process")
  expect_error(.ai_aws_credentials(list(aws_profile = "nothere"), e, no_http), "No credentials")
  # 4 a container's role, 5 an instance's role (IMDSv2: a token first)
  none <- c(AWS_CONFIG_FILE = file.path(d, "none"), AWS_SHARED_CREDENTIALS_FILE = file.path(d, "none"))
  seen <- character()
  http <- function(url, method = "GET", headers = character(), timeout = 2) {
    seen <<- c(seen, paste(method, url))
    if (grepl("169.254.170.2", url, fixed = TRUE)) {
      return(list(status = 200L, body = '{"AccessKeyId":"AKIDECS","SecretAccessKey":"ecs","Token":"t"}'))
    }
    if (grepl("/api/token$", url)) return(list(status = 200L, body = "imdstoken"))
    if (grepl("security-credentials/$", url)) return(list(status = 200L, body = "my-role"))
    if (grepl("security-credentials/my-role$", url)) {
      expect_identical(headers[["X-aws-ec2-metadata-token"]], "imdstoken")
      return(list(status = 200L, body = '{"AccessKeyId":"AKIDEC2","SecretAccessKey":"ec2","Token":"t2"}'))
    }
    list(status = 404L, body = "")
  }
  cr <- .ai_aws_credentials(list(), aws_env(none, AWS_CONTAINER_CREDENTIALS_RELATIVE_URI = "/v2/creds"), http)
  expect_identical(cr$source, "container role")
  cr <- .ai_aws_credentials(list(), aws_env(none), http)
  expect_identical(cr$source, "instance role")
  expect_identical(seen[length(seen) - 2L], "PUT http://169.254.169.254/latest/api/token")
  expect_error(.ai_aws_credentials(list(), aws_env(none, AWS_EC2_METADATA_DISABLED = "true"), http),
               "No AWS credentials")
  # the region: the connection's, the environment's, the profile's
  expect_identical(.ai_aws_region(list(region = "us-east-2"), aws_env(files)), "us-east-2")
  expect_identical(.ai_aws_region(list(), aws_env(files, AWS_REGION = "ap-northeast-1")), "ap-northeast-1")
  expect_identical(.ai_aws_region(list(), aws_env(files)), "eu-west-1")
})

test_that("errors say the status and the message, with no secret", {
  key <- "sk-ant-api03-SECRETSECRETSECRET"
  res <- list(status = 401L, body = sprintf(
    '{"type":"error","error":{"type":"authentication_error","message":"invalid x-api-key %s"}}', key))
  r <- .ai_reply(res, key)
  expect_false(r$ok)
  expect_match(r$error, "^HTTP 401 authentication_error: invalid x-api-key")
  expect_false(grepl("SECRET", r$error))
  # Bedrock's shape
  r <- .ai_reply(list(status = 403L, body = '{"message":"The security token included in the request is invalid."}',
                      headers = list(`x-amzn-errortype` = "UnrecognizedClientException:http://internal")))
  expect_identical(r$error, "HTTP 403 UnrecognizedClientException: The security token included in the request is invalid.")
  # what looks like a key is taken out even when it was not given
  x <- .ai_redact(c("Authorization: AWS4-HMAC-SHA256 Credential=AKIAABCDEFGHIJKLMNOP/x, Signature=0123456789abcdef0123",
                    "Bearer ABSKzzzzzzzzzzzz", "key sk-ant-abc_123", "x-api-key: abcdefgh"))
  expect_false(any(grepl("AKIAABCD|0123456789abcdef|ABSKzz|sk-ant-abc|abcdefgh", x)))
  # an error before sending: no key
  conn <- .ai_conn_new("A", "anthropic")
  r <- .ai_send(conn, NULL, list(), secret = list(has = function(ref) FALSE, get = function(ref) ""))
  expect_false(r$ok)
  expect_match(r$error, "ANTHROPIC_API_KEY is not set")
  # ... in the screen's language: the template translated, then filled
  tr <- function(x) if (identical(x, r$error_fmt)) "KEY %s MISSING" else x
  expect_identical(.ai_error_text(r, tr), "KEY ANTHROPIC_API_KEY MISSING")
  expect_identical(.ai_conn_try(conn, secret = list(has = function(ref) FALSE, get = function(ref) ""), t = tr)$text,
                   "KEY ANTHROPIC_API_KEY MISSING")
  # a refused connection
  r <- .ai_send(conn, NULL, list(), secret = key_store(), perform = function(req) stop("Could not connect"))
  expect_match(r$error, "^No answer: Could not connect")
})

test_that("a reply's files are saved where allowed, and its questions read", {
  d <- tempfile("study")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  txt <- paste0("<file path=\"spec/outputs/14.1.1.yml\">\n```yaml\nid: \"14.1.1\"\nkind: table\n```\n</file>\n",
                "<file path=\"../evil.R\">x</file>\n",
                "<questions>\n- {id: Q1, report: \"14.1.1\", question: \"Which set?\", default: SAF}\n</questions>")
  s <- .ai_reply_save(d, txt)
  expect_identical(s$ids, "14.1.1")
  expect_identical(s$refused, "../evil.R")
  expect_identical(readLines(file.path(d, "ai", "spec", "outputs", "14.1.1.yml")), c("id: \"14.1.1\"", "kind: table"))
  q <- .ai_reply_questions(txt, "T-DM")
  expect_identical(q$question, "Which set?")
  expect_identical(q$default, "SAF")
  expect_null(.ai_reply_questions("<questions>\n[]\n</questions>", "T-DM"))
})

# -- end to end against the local stand-in -------------------------------------------

start_mock_server <- function(dir, env = parent.frame()) {
  skip_if_not_installed("httpuv")
  port <- httpuv::randomPort()
  p <- processx::process$new(file.path(R.home("bin"), "Rscript"),
                             c(test_path("ai-mock-server.R"), port, dir),
                             env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
                             stdout = "|", stderr = "|")
  withr::defer({
    writeLines("", file.path(dir, "stop"))
    p$wait(3000)
    if (p$is_alive()) p$kill()
  }, envir = env)
  t0 <- Sys.time()
  while (!file.exists(file.path(dir, "up"))) {
    if (!p$is_alive() || difftime(Sys.time(), t0, units = "secs") > 30) skip("the stand-in server did not start")
    Sys.sleep(0.1)
  }
  sprintf("http://127.0.0.1:%d", port)
}

reply_json <- function(text, model = "global.anthropic.claude-sonnet-5-5") {
  jsonlite::toJSON(list(id = "msg_1", type = "message", role = "assistant", model = model,
                        content = list(list(type = "thinking", thinking = "", signature = "sig"),
                                       list(type = "text", text = text, citations = NULL)),
                        stop_reason = "end_turn",
                        usage = list(input_tokens = 1000, cache_creation_input_tokens = 20000,
                                     cache_read_input_tokens = 0, output_tokens = 3000)),
                   auto_unbox = TRUE, null = "null")
}

fake_study <- function() {
  d <- tempfile("study")
  ai <- file.path(d, "ai")
  dir.create(file.path(ai, "requests"), recursive = TRUE)
  dir.create(file.path(ai, "docs"))
  writeLines("# AGENTS\nThe kit.", file.path(ai, "AGENTS.md"))
  writeLines("Read AGENTS.md.", file.path(ai, "agent_prompt.md"))
  writeLines("# Table instructions", file.path(ai, "instructions-table.md"))
  writeLines("# Decisions", file.path(ai, "decisions.md"))
  writeLines(c("# T-DM", "- 14.1.1 (sheet); title: Demographics; Type: Table"), file.path(ai, "requests", "T-DM.md"))
  writeBin(charToRaw("%PDF-1.4 fake"), file.path(ai, "docs", "sap.pdf"))
  writeLines("SAP text", file.path(ai, "docs", "notes.md"))
  d
}

test_that("a Bedrock run goes end to end: signed, sent, saved, checked, sent again", {
  srv <- tempfile("srv")
  dir.create(srv)
  base <- start_mock_server(srv)
  draft <- "<file path=\"spec/outputs/14.1.1.yml\">\nid: \"14.1.1\"\nkind: table\n</file>"
  writeLines(reply_json(paste0(draft, "\n<questions>\n- {id: Q1, report: \"14.1.1\", question: \"Which set?\", ",
                               "default: SAF}\n</questions>\n<summary>one</summary>")), file.path(srv, "reply-1.json"))
  writeLines(reply_json(paste0(draft, "\n<questions>\n[]\n</questions>")), file.path(srv, "reply-2.json"))
  d <- fake_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  conn <- utils::modifyList(.ai_conn_new("B", "bedrock"), list(
    region = "ap-northeast-1", endpoint = base, model = "global.anthropic.claude-sonnet-5-5", max_rounds = 2L))
  creds <- list(access_key_id = "AKIDEXAMPLE", secret_access_key = "e2eSECRETe2eSECRETe2e",
                session_token = "e2eTOKENe2eTOKENe2eTOKEN", source = "test")
  withr::local_options(tflplanner.ai_ledger = file.path(d, "ledger.csv"))
  local_mocked_bindings(.ai_aws_credentials = function(...) creds)
  req <- data.frame(request = "T-DM", outputs = "14.1.1", chars = 100, stringsAsFactors = FALSE)
  st <- .ai_run_new(req, conn, d, live = TRUE)
  st$build <- FALSE
  n_check <- 0L
  check <- function(dir, ids, request, build) {
    n_check <<- n_check + 1L
    if (n_check == 1L) list(level = "ERROR", levels = c(`14.1.1` = "ERROR"), fix = "content: fix it") else
      list(level = "OK", levels = c(`14.1.1` = "OK"), fix = "")
  }
  t0 <- Sys.time()
  while (isTRUE(st$running) && difftime(Sys.time(), t0, units = "secs") < 60) {
    st <- .ai_live_step(st, check = check, secret = key_store())
  }
  expect_false(st$running)
  expect_identical(st$reqs$status, "ok")
  expect_identical(st$reqs$round, 2L)
  expect_identical(nrow(st$questions), 1L)
  expect_true(file.exists(file.path(d, "ai", "spec", "outputs", "14.1.1.yml")))
  # what reached the server
  rq <- lapply(1:2, function(k) jsonlite::fromJSON(file.path(srv, sprintf("req-%d.json", k)), simplifyVector = FALSE))
  expect_identical(rq[[1]]$path, "/model/global.anthropic.claude-sonnet-5-5/invoke")
  b1 <- jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(rq[[1]]$body)), simplifyVector = FALSE)
  expect_identical(b1$anthropic_version, "bedrock-2023-05-31")
  expect_null(b1$model)
  expect_identical(b1$system[[1]]$cache_control$type, "ephemeral")
  expect_match(b1$system[[1]]$text, "=== FILE: AGENTS.md ===", fixed = TRUE)
  expect_match(b1$system[[1]]$text, "=== FILE: docs/notes.md ===", fixed = TRUE)
  expect_identical(b1$messages[[1]]$content[[1]]$type, "document")
  expect_identical(b1$messages[[1]]$content[[1]]$source$media_type, "application/pdf")
  expect_match(b1$messages[[1]]$content[[2]]$text, "this one request: T-DM", fixed = TRUE)
  b2 <- jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(rq[[2]]$body)), simplifyVector = FALSE)
  expect_identical(vapply(b2$messages, function(m) m$role, ""), c("user", "assistant", "user"))
  expect_identical(b2$messages[[2]]$content[[1]]$signature, "sig")
  expect_null(b2$messages[[2]]$content[[2]]$citations)
  expect_identical(b2$messages[[3]]$content[[1]]$text, "content: fix it")
  # the signature the server got is the one the request on the wire makes
  h <- rq[[1]]$headers
  expect_identical(h$`x-amz-security-token`, creds$session_token)
  body <- jsonlite::base64_dec(rq[[1]]$body)
  again <- .ai_sigv4("POST", paste0(base, rq[[1]]$path),
                     c(`content-type` = h$`content-type`, accept = h$accept), body, creds, "ap-northeast-1",
                     "bedrock", as.POSIXct(h$`x-amz-date`, format = "%Y%m%dT%H%M%SZ", tz = "UTC"))
  expect_identical(h$authorization, again[["Authorization"]])
  expect_match(h$authorization, "/ap-northeast-1/bedrock/aws4_request", fixed = TRUE)
  # the log, the usage and the ledger hold no secret
  led <- utils::read.csv(file.path(d, "ledger.csv"))
  expect_identical(nrow(led), 2L)
  expect_equal(led$output_tokens, c(3000, 3000))
  files <- list.files(d, recursive = TRUE, full.names = TRUE)
  txt <- unlist(lapply(files[!grepl("[.]pdf$", files)], readLines, warn = FALSE))
  expect_false(any(grepl("e2eSECRET|e2eTOKEN|sk-ant-test", c(txt, st$log))))
})

test_that("an Anthropic run's error is logged redacted, and the run goes on", {
  srv <- tempfile("srv")
  dir.create(srv)
  base <- start_mock_server(srv)
  writeLines('{"type":"error","error":{"type":"authentication_error","message":"bad key sk-ant-test-0123456789abcdef"}}',
             file.path(srv, "reply-1.json"))
  writeLines("401", file.path(srv, "reply-1.status"))
  d <- fake_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  conn <- utils::modifyList(.ai_conn_new("A", "anthropic"), list(endpoint = base, model = "claude-sonnet-5-5"))
  st <- .ai_run_new(data.frame(request = "T-DM", outputs = "14.1.1", chars = 1, stringsAsFactors = FALSE),
                    conn, d, live = TRUE)
  t0 <- Sys.time()
  while (isTRUE(st$running) && difftime(Sys.time(), t0, units = "secs") < 30) {
    st <- .ai_live_step(st, secret = key_store())
  }
  expect_identical(st$reqs$status, "error")
  expect_true(any(grepl("HTTP 401 authentication_error: bad key [redacted]", st$log, fixed = TRUE)))
  rq <- jsonlite::fromJSON(file.path(srv, "req-1.json"), simplifyVector = FALSE)
  expect_identical(rq$path, "/v1/messages")
  expect_identical(rq$headers$`x-api-key`, "sk-ant-test-0123456789abcdef")
  expect_identical(rq$headers$`anthropic-version`, "2023-06-01")
  b <- jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(rq$body)), simplifyVector = FALSE)
  expect_identical(b$model, "claude-sonnet-5-5")
  # the connection's test, through the blocking transport
  writeLines(reply_json("OK", "claude-sonnet-5-5"), file.path(srv, "reply-2.json"))
  r <- .ai_conn_try(conn, secret = key_store())
  expect_true(r$ok)
  expect_match(r$text, "^Connected: reply in")
})

test_that("a report the draft check refuses gets its repair text, even with no fix text from the check", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, .ai_drafts_dir), recursive = TRUE)
  writeLines("id: 14.2.1", file.path(dir, .ai_drafts_dir, "14.2.1.yml"))
  local_mocked_bindings(.ai_check_drafts = function(...) list(
    reports = data.frame(output_id = "14.2.1", level = "OK"), fix = c(`14.1.1` = "other")))
  local_mocked_bindings(tfl_ai_collect_answers = function(...) list(reports = data.frame(
    output_id = "14.2.1", request = "F-KM", status = "error")), .package = "tflspec")
  ck <- .ai_live_check(dir, "14.2.1", "F-KM")
  expect_identical(ck$level, "ERROR")
  expect_match(ck$fix, "refused by the draft check")
})

test_that("a busy service is tried again after a wait; a refused request is not", {
  expect_true(.ai_retryable(list(status = 529L, error_type = "overloaded_error")))
  expect_true(.ai_retryable(list(status = 429L)))
  expect_true(.ai_retryable(list(status = 0L)))
  expect_true(.ai_retryable(list(status = 400L, error_type = "ThrottlingException")))
  expect_false(.ai_retryable(list(status = 400L, error_type = "invalid_request_error")))
  expect_false(.ai_retryable(list(status = 403L, error_type = "AccessDeniedException")))
  expect_identical(.ai_retry_wait(list(retry_after = 7), 1L), 7)
  expect_identical(.ai_retry_wait(list(retry_after = 900), 1L), 120)
  w <- .ai_retry_wait(list(), 3L)
  expect_true(w >= 20 && w <= 24)
  # through curl: Bedrock's throttling (its error type in a header), then
  # Anthropic's overloaded, then the reply
  withr::local_options(tflplanner.ai_retry_base = 0.05, tflplanner.ai_check_child = FALSE)
  srv <- tempfile("srv")
  dir.create(srv)
  base <- start_mock_server(srv)
  writeLines('{"message":"Too many requests, please wait before trying again."}', file.path(srv, "reply-1.json"))
  writeLines("429", file.path(srv, "reply-1.status"))
  writeLines("x-amzn-errortype: ThrottlingException:http://internal.amazon.com/coral/com.amazon.bedrock/",
             file.path(srv, "reply-1.headers"))
  writeLines('{"type":"error","error":{"type":"overloaded_error","message":"Overloaded"}}', file.path(srv, "reply-2.json"))
  writeLines("529", file.path(srv, "reply-2.status"))
  writeLines(reply_json("<file path=\"spec/outputs/14.1.1.yml\">\nid: \"14.1.1\"\n</file>"), file.path(srv, "reply-3.json"))
  d <- fake_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  conn <- utils::modifyList(.ai_conn_new("A", "anthropic"), list(endpoint = base, model = "claude-sonnet-5-5"))
  st <- .ai_run_new(data.frame(request = "T-DM", outputs = "14.1.1", chars = 1, stringsAsFactors = FALSE),
                    conn, d, live = TRUE)
  ok_check <- function(...) list(level = "OK", levels = c(`14.1.1` = "OK"), fix = "")
  t0 <- Sys.time()
  while (isTRUE(st$running) && difftime(Sys.time(), t0, units = "secs") < 30) {
    st <- .ai_live_step(st, secret = key_store(), check = ok_check)
  }
  expect_identical(st$reqs$status, "ok")
  expect_identical(st$reqs$round, 1L)
  expect_true(any(grepl("HTTP 429 ThrottlingException: Too many requests.*trying again in .* [(]1 of 4[)]", st$log)))
  expect_true(any(grepl("HTTP 529 overloaded_error: Overloaded.*[(]2 of 4[)]", st$log)))
  expect_length(list.files(srv, "^req-"), 3L)
})

test_that("each report once: its level and first problem from the same check; counts without repeats", {
  probs <- data.frame(output_id = c("14.2.1", "14.2.1", "14.1.1"), item = c("template.args", "template name", NA),
                      level = c("warning", "error", "warning"), message = c("w1", "'km' is not a template", "w2"))
  f <- .ai_check_first(probs)
  expect_identical(unname(f[["14.2.1"]]), "template name: 'km' is not a template")
  expect_identical(unname(f[["14.1.1"]]), "w2")
  expect_identical(.ai_check_first(NULL), character())
  req <- data.frame(request = c("General", "T-DM", "F-KM"), outputs = c("14.1.1, 14.2.1", "14.1.1", "14.2.1"),
                    n = c(2L, 1L, 1L), drafts = c(2L, 1L, 1L), drafted = c("14.1.1, 14.2.1", "14.1.1", "14.2.1"))
  col <- list(reports = data.frame(request = c("General", "General", "T-DM", "F-KM"),
                                   output_id = c("14.1.1", "14.2.1", "14.1.1", "14.2.1"),
                                   status = c("ok", "ok", "ok", "error")))
  n <- .ai_counts(req, col)
  expect_identical(n$reports, 2L)
  expect_identical(n$drafts, 2L)
  expect_identical(n$status[["ok"]], 1L)
  expect_identical(n$status[["error"]], 1L)
})

test_that("a request that names two kinds' instructions gets both", {
  d <- fake_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  ai <- file.path(d, "ai")
  writeLines("# Figure instructions", file.path(ai, "instructions-figure.md"))
  writeLines(c("# G", "Follow `instructions-table.md`.", "and `instructions-figure.md` for 14.2.1."),
             file.path(ai, "requests", "G.md"))
  k <- .ai_request_kind(ai, "G")
  expect_identical(k, c("table", "figure"))
  sys <- .ai_kit_system(d, k)
  expect_length(sys, 2L)
  expect_match(sys[[2L]]$text, "Table instructions")
  expect_match(sys[[2L]]$text, "Figure instructions")
  expect_identical(.ai_request_kind(ai, "T-DM"), "table")
})

test_that("a request is not sent another request's repair text", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, .ai_drafts_dir), recursive = TRUE)
  dir.create(file.path(dir, .ai_repairs_dir), recursive = TRUE)
  writeLines("id: 14.1.1", file.path(dir, .ai_drafts_dir, "14.1.1.yml"))
  writeLines("fix 14.2.1 of the general request", file.path(dir, .ai_repairs_dir, "General.md"))
  local_mocked_bindings(.ai_check_drafts = function(...) list(
    reports = data.frame(output_id = "14.1.1", level = "OK"), fix = character()))
  local_mocked_bindings(tfl_ai_collect_answers = function(...) list(reports = data.frame(
    output_id = c("14.1.1", "14.1.1"), request = c("General", "T-DM"), status = c("error", "ok"))),
    .package = "tflspec")
  ck <- .ai_live_check(dir, "14.1.1", "T-DM")
  expect_identical(ck$level, "OK")
  expect_identical(ck$fix, "")
})

test_that("a figure request is sent and checked as a figure: its task from tflspec's context", {
  d <- fake_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  ai <- file.path(d, "ai")
  writeLines("# Figure instructions", file.path(ai, "instructions-figure.md"))
  writeLines(c("# F-KM", "- 14.2.1"), file.path(ai, "requests", "F-KM.md"))
  local_mocked_bindings(tfl_ai_requests = function(...) data.frame(
    request = c("T-DM", "F-KM"), type = c("table", "figure")), .package = "tflspec")
  expect_identical(.ai_request_kind(ai, "F-KM"), "figure")
  expect_match(.ai_kit_system(d, .ai_request_kind(ai, "F-KM"))[[2L]]$text, "Figure instructions")
  expect_identical(.ai_request_kind(ai, "T-DM"), "table")
  # and its check reads its own (figure) row of the collect, not a table
  # request's row of the same report
  dir.create(file.path(d, .ai_drafts_dir), recursive = TRUE)
  dir.create(file.path(d, .ai_repairs_dir), recursive = TRUE)
  writeLines("id: 14.2.1", file.path(d, .ai_drafts_dir, "14.2.1.yml"))
  writeLines("outputs[3] 14.2.1 template name: 'km' is not a template", file.path(d, .ai_repairs_dir, "General.md"))
  local_mocked_bindings(.ai_check_drafts = function(...) list(
    reports = data.frame(output_id = "14.2.1", level = "OK"), fix = character()))
  local_mocked_bindings(tfl_ai_collect_answers = function(...) list(reports = data.frame(
    output_id = c("14.2.1", "14.2.1"), request = c("General", "F-KM"), type = c("table", "figure"),
    status = c("error", "ok"))), .package = "tflspec")
  ck <- .ai_live_check(d, "14.2.1", "F-KM")
  expect_identical(ck$level, "OK")
  expect_false(grepl("km", ck$fix))
})

test_that("a request's repair text is sent once, not once a report", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, .ai_drafts_dir), recursive = TRUE)
  dir.create(file.path(dir, .ai_repairs_dir), recursive = TRUE)
  for (id in c("14.1.1", "14.1.2")) writeLines(paste("id:", id), file.path(dir, .ai_drafts_dir, paste0(id, ".yml")))
  writeLines("REPAIR-OF-G", file.path(dir, .ai_repairs_dir, "G.md"))
  local_mocked_bindings(.ai_check_drafts = function(...) list(
    reports = data.frame(output_id = c("14.1.1", "14.1.2"), level = "OK"), fix = character()))
  local_mocked_bindings(tfl_ai_collect_answers = function(...) list(reports = data.frame(
    output_id = c("14.1.1", "14.1.2"), request = "G", status = "error")), .package = "tflspec")
  ck <- .ai_live_check(dir, c("14.1.1", "14.1.2"), "G")
  expect_identical(ck$level, "ERROR")
  expect_identical(lengths(regmatches(ck$fix, gregexpr("REPAIR-OF-G", ck$fix))), 1L)
})

test_that("screen 3's rule: a draft-check refusal first, else tfl_check_spec()'s level and first problem", {
  col <- list(
    reports = data.frame(request = c("General", "T-DM", "General", "F-KM"),
                         output_id = c("14.1.1", "14.1.1", "14.2.1", "14.2.1"),
                         status = c("ok", "ok", "error", "ok"), first = c(NA, NA, "'km' is not a template", NA)),
    checks = list(reports = data.frame(output_id = c("14.1.1", "14.2.1"), level = c("WARNING", "OK")),
                  first = c(`14.1.1` = "page: has no titles")))
  r <- .ai_report_rows(col)
  expect_identical(r$output_id, c("14.1.1", "14.2.1"))
  expect_identical(r$status, c("warning", "error"))
  expect_identical(r$first, c("page: has no titles", "'km' is not a template"))
  expect_identical(r$source, c("check", "collect"))
  n <- .ai_counts(data.frame(request = "x", outputs = "14.1.1, 14.2.1", n = 2L, drafts = 2L, drafted = "14.1.1, 14.2.1"),
                  col)
  expect_identical(n$status[["warning"]], 1L)
  expect_identical(n$status[["error"]], 1L)
  expect_null(.ai_report_rows(list()))
})
