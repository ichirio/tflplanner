# The AI API's connections, keys, transport and connection test (spec
# 6-6-2, 6-6-3, 6-6-1-13).  No request leaves the PC: the transport is the
# mock of option tflplanner.ai_api_transport, the keyring is mocked, and
# the keys are fictional.

local_api_home <- function(env = parent.frame()) {
  withr::local_options(tflplanner.ai_api_transport = NULL, .local_envir = env)
  withr::local_options(tflplanner.home = withr::local_tempdir(.local_envir = env), .local_envir = env)
  withr::local_envvar(c(ANTHROPIC_API_KEY = NA, ANTHROPIC_AUTH_TOKEN = NA,
                        AWS_BEARER_TOKEN_BEDROCK = NA), .local_envir = env)
  testthat::local_mocked_bindings(.ai_api_keyring_get = function(name) NULL, .env = env)
}

# a mock transport answering with the responses in turn
local_mock_transport <- function(responses, env = parent.frame()) {
  n <- 0L
  sent <- new.env()
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) {
    n <<- n + 1L
    sent$body <- body
    sent$n <- n
    responses[[min(n, length(responses))]]
  }, .local_envir = env)
  sent
}

ok_reply <- list(status = 200L, body = list(
  model = "claude-opus-5-5", content = list(list(type = "text", text = "OK")),
  usage = list(input_tokens = 12L, output_tokens = 3L)))

test_that("6-6-2, 6-6-2-1..3: save, list and delete; 'other' needs endpoint, auth and model", {
  local_api_home()
  tfl_ai_api_connection_save("claude", "anthropic")
  tfl_ai_api_connection_save("br", "bedrock", region = "us-east-1")
  cs <- tfl_ai_api_connections()
  expect_identical(cs$name, c("claude", "br"))
  expect_identical(cs$model, c("claude-opus-5-5", "anthropic.claude-opus-5-5"))
  expect_identical(cs$endpoint[2L], "https://bedrock-mantle.us-east-1.api.aws/anthropic/v1/messages")
  # only "anthropic" counts as tested
  expect_identical(cs$untested, c(FALSE, TRUE))
  expect_error(tfl_ai_api_connection_save("x", "other", endpoint = "https://relay.example.com/v1/messages"),
               "needs its `endpoint`, `auth` and `model`")
  expect_error(tfl_ai_api_connection_save("x", "other", auth = "bearer", model = "m"),
               "needs its `endpoint`")
  tfl_ai_api_connection_save("x", "other", endpoint = "https://relay.example.com/v1/messages",
                             auth = "bearer", model = "claude-sonnet-5-5")
  expect_true("x" %in% tfl_ai_api_connections()$name)
  tfl_ai_api_connection_delete("br")
  expect_identical(tfl_ai_api_connections()$name, c("claude", "x"))
  expect_error(tfl_ai_api_connection_delete("br"), "no AI API connection named \"br\"")
})

test_that("6-6-3-3: the connections file holds no secret", {
  local_api_home()
  withr::local_envvar(ANTHROPIC_API_KEY = "sk-fictional-0000")
  tfl_ai_api_connection_save("claude", "anthropic")
  expect_error(tfl_ai_api_connection_save("y", "anthropic", api_key = "sk-fictional-0000"),
               "never saved")
  f <- file.path(getOption("tflplanner.home"), "ai_connections.yml")
  txt <- readLines(f)
  expect_false(any(grepl("sk-fictional", txt, fixed = TRUE)))
  expect_setequal(names(yaml::read_yaml(f)$connections[[1L]]), c("name", "kind"))
})

test_that("6-6-3-1, 6-6-3-2: key_where says env from the variable, never the value", {
  local_api_home()
  tfl_ai_api_connection_save("claude", "anthropic")
  expect_identical(tfl_ai_api_key_where("claude"), "none")
  withr::local_envvar(ANTHROPIC_API_KEY = "sk-fictional-1111")
  out <- capture.output(w <- tfl_ai_api_key_where("claude"), type = "message")
  expect_identical(w, "env")
  expect_false(any(grepl("sk-fictional", c(out, w), fixed = TRUE)))
  # the keyring first, when it has the entry
  testthat::local_mocked_bindings(.ai_api_keyring_get = function(name) "sk-fictional-2222")
  expect_identical(tfl_ai_api_key_where("claude"), "keyring")
  # no keyring package: key_set says how to install it
  testthat::local_mocked_bindings(.pkg_installed = function(pkg) !pkg %in% "keyring")
  expect_error(tfl_ai_api_key_set("claude"), "install.packages(\"keyring\")", fixed = TRUE)
})

test_that("6-6-2-4: the connection test against the mock transport", {
  local_api_home()
  tfl_ai_api_connection_save("claude", "anthropic")
  withr::local_envvar(ANTHROPIC_API_KEY = "sk-fictional-3333")
  sent <- local_mock_transport(list(ok_reply))
  r <- tfl_ai_api_connection_test("claude")
  expect_true(r$auth_ok)
  expect_identical(r$model, "claude-opus-5-5")
  expect_identical(c(r$input_tokens, r$output_tokens), c(12L, 3L))
  expect_true(is.numeric(r$seconds))
  expect_identical(sent$body$messages[[1L]]$content, "Reply with OK.")
  expect_false(any(grepl("sk-fictional", unlist(r), fixed = TRUE)))
})

test_that("6-6-2-4-1: a failed connection test says where it stopped", {
  local_api_home()
  tfl_ai_api_connection_save("claude", "anthropic")
  local_mock_transport(list(ok_reply))
  stage <- function(expr) tryCatch(expr, tflplanner_ai_api_error = function(e) e)
  # no key
  e <- stage(tfl_ai_api_connection_test("claude"))
  expect_identical(e$stage, "no_key")
  expect_match(conditionMessage(e), "stopped at: no key.*ANTHROPIC_API_KEY")
  withr::local_envvar(ANTHROPIC_API_KEY = "sk-fictional-4444")
  err <- function(status, type, msg) list(status = status, body = list(
    type = "error", error = list(type = type, message = msg)))
  # auth refused
  local_mock_transport(list(err(401L, "authentication_error", "invalid x-api-key")))
  e <- stage(tfl_ai_api_connection_test("claude"))
  expect_identical(e$stage, "auth")
  expect_match(conditionMessage(e), "stopped at: auth refused (HTTP 401", fixed = TRUE)
  expect_false(grepl("sk-fictional", conditionMessage(e), fixed = TRUE))
  # model not found
  local_mock_transport(list(err(404L, "not_found_error", "model: claude-nonesuch")))
  e <- stage(tfl_ai_api_connection_test("claude"))
  expect_identical(e$stage, "model")
  expect_match(conditionMessage(e), "stopped at: model not found", fixed = TRUE)
  # no network
  local_mock_transport(list(list(status = NA, error = "Could not resolve host: api.anthropic.com")))
  e <- stage(tfl_ai_api_connection_test("claude"))
  expect_identical(e$stage, "network")
  expect_match(conditionMessage(e), "stopped at: no network", fixed = TRUE)
})

test_that("6-6-1-13: a busy service is tried again (529, then 200)", {
  local_api_home()
  tfl_ai_api_connection_save("claude", "anthropic")
  withr::local_envvar(ANTHROPIC_API_KEY = "sk-fictional-5555")
  busy <- list(status = 529L, headers = list(`retry-after` = "0"),
               body = list(type = "error", error = list(type = "overloaded_error", message = "Overloaded")))
  sent <- local_mock_transport(list(busy, ok_reply))
  r <- .ai_api_send("claude", list(model = "claude-opus-5-5", max_tokens = 16L, messages = list()), NULL)
  expect_identical(r$status, 200L)
  expect_identical(r$tries, 2L)
  expect_identical(sent$n, 2L)
})

test_that("6-6-1-13: the real transport's requests, the network mocked (bedrock untested)", {
  skip_if_not_installed("httr2")
  local_api_home()
  seen <- list()
  httr2::local_mocked_responses(function(req) {
    seen[[length(seen) + 1L]] <<- req
    httr2::response_json(200L, body = list(model = "m", content = list(),
                                           usage = list(input_tokens = 1L, output_tokens = 1L)))
  })
  body <- list(model = "x", max_tokens = 16L, messages = list())
  hdr <- function(req, k) httr2::req_get_headers(req, "reveal")[[k]]
  tfl_ai_api_connection_save("claude", "anthropic")
  withr::local_envvar(ANTHROPIC_API_KEY = "sk-fictional-6666")
  expect_identical(.ai_api_send("claude", body, NULL)$status, 200L)
  expect_identical(seen[[1L]]$url, "https://api.anthropic.com/v1/messages")
  expect_identical(hdr(seen[[1L]], "x-api-key"), "sk-fictional-6666")
  expect_identical(hdr(seen[[1L]], "anthropic-version"), "2026-10-21")
  # Bedrock: Mantle's URL in the region; a bearer token, or SigV4
  tfl_ai_api_connection_save("br", "bedrock", region = "us-east-1")
  withr::local_envvar(AWS_BEARER_TOKEN_BEDROCK = "fictional-token")
  .ai_api_send("br", body, NULL)
  expect_identical(seen[[2L]]$url, "https://bedrock-mantle.us-east-1.api.aws/anthropic/v1/messages")
  expect_identical(hdr(seen[[2L]], "Authorization"), "Bearer fictional-token")
  tfl_ai_api_connection_save("br4", "bedrock", region = "us-east-1", auth = "sigv4")
  withr::local_envvar(AWS_ACCESS_KEY_ID = "AKIDFICTIONAL", AWS_SECRET_ACCESS_KEY = "fictional-secret")
  .ai_api_send("br4", body, NULL)
  # (httr2 signs when it sends: the mock sees the signing set up)
  p <- seen[[3L]]$policies$auth_sign$params
  expect_identical(c(p$aws_access_key_id, p$aws_region), c("AKIDFICTIONAL", "us-east-1"))
})

test_that("6-6-1-14: an error body not in the Anthropic shape (AWS) is shown, without the token", {
  local_api_home()
  tfl_ai_api_connection_save("br", "bedrock", region = "us-east-1")
  withr::local_envvar(AWS_BEARER_TOKEN_BEDROCK = "fictional-token-7777")
  local_mock_transport(list(list(status = 403L, body = list(
    message = "User is not authorized to perform: bedrock:InvokeModel\n with Bearer fictional-token-7777"))))
  e <- tryCatch(tfl_ai_api_connection_test("br"), tflplanner_ai_api_error = function(e) e)
  expect_identical(e$stage, "auth")
  expect_match(conditionMessage(e), "HTTP 403: {\"message\":\"User is not authorized to perform: bedrock:InvokeModel with",
               fixed = TRUE)
  expect_false(grepl("fictional-token-7777", conditionMessage(e), fixed = TRUE))
})

test_that("6-6-2-6: a Bedrock connection's SigV4 service name goes to the signer; none: the host's", {
  skip_if_not_installed("httr2")
  local_api_home()
  seen <- list()
  httr2::local_mocked_responses(function(req) {
    seen[[length(seen) + 1L]] <<- req
    httr2::response_json(200L, body = list(model = "m", content = list()))
  })
  withr::local_envvar(AWS_ACCESS_KEY_ID = "AKIDFICTIONAL", AWS_SECRET_ACCESS_KEY = "fictional-secret")
  body <- list(model = "x", max_tokens = 16L, messages = list())
  tfl_ai_api_connection_save("bm", "bedrock", region = "us-east-1", auth = "sigv4",
                             aws_service = "bedrock-mantle")
  tfl_ai_api_connection_save("b0", "bedrock", region = "us-east-1", auth = "sigv4")
  expect_identical(tfl_ai_api_connections()$aws_service, c("bedrock-mantle", NA))
  .ai_api_send("bm", body, NULL)
  .ai_api_send("b0", body, NULL)
  expect_identical(seen[[1L]]$policies$auth_sign$params$aws_service, "bedrock-mantle")
  expect_identical(seen[[2L]]$policies$auth_sign$params$aws_service, "bedrock-mantle")
})

test_that("6-6-2-6: a Bedrock connection with no service name signs for bedrock-mantle", {
  skip_if_not_installed("httr2")
  local_api_home()
  withr::local_envvar(AWS_ACCESS_KEY_ID = "AKIDEXAMPLE", AWS_SECRET_ACCESS_KEY = "fictional-secret")
  tfl_ai_api_connection_save("b0", "bedrock", region = "us-east-1", auth = "sigv4")
  sent <- NULL
  httr2::local_mocked_responses(function(req) {
    sent <<- httr2::req_get_headers(signed_request(req), redacted = "reveal")$Authorization
    httr2::response_json(200L, body = list(model = "m", content = list()))
  })
  .ai_api_send("b0", list(model = "x", max_tokens = 16L, messages = list()), NULL)
  expect_match(sent, "Credential=AKIDEXAMPLE/[0-9]{8}/us-east-1/bedrock-mantle/aws4_request")
})

test_that("6-6-2-5-1: study.yml's connection that is not among yours says to choose again", {
  local_api_home()
  tfl_ai_api_connection_save("claude", "anthropic")
  d <- withr::local_tempdir()
  writeLines(c("study_id: X", "ai:", "  connection: claude"), file.path(d, "study.yml"))
  expect_identical(tfl_ai_api_study_connection(d)$name, "claude")
  writeLines(c("study_id: X", "ai:", "  connection: gone"), file.path(d, "study.yml"))
  expect_error(tfl_ai_api_study_connection(d), "choose a connection again in the AI tab's \"0 AI settings\"",
               fixed = TRUE)
})

test_that("live (opt-in): the connection test on the Anthropic API with Claude Haiku 5.5", {
  skip_if_not(identical(Sys.getenv("TFLPLANNER_API_TEST"), "true"), "TFLPLANNER_API_TEST is not true")
  skip_if_not(nzchar(Sys.getenv("ANTHROPIC_API_KEY")), "no ANTHROPIC_API_KEY")
  skip_if_not_installed("httr2")
  withr::local_options(tflplanner.ai_api_transport = NULL,
                       tflplanner.home = withr::local_tempdir())
  testthat::local_mocked_bindings(.ai_api_keyring_get = function(name) NULL)
  tfl_ai_api_connection_save("live", "anthropic", model = "claude-haiku-5-5")
  r <- tfl_ai_api_connection_test("live")
  expect_true(r$auth_ok)
  expect_gt(r$output_tokens, 0L)
})

# ---- kind "bedrock_runtime": Amazon Bedrock's bedrock-runtime (InvokeModel; 6-6-2-6, 6-6-2-7) ----

# the requests httr2 would perform, signed, kept; `replies`: httr2 responses in turn
local_runtime_mock <- function(replies = list(httr2::response_json(200L, body = list(
                                 model = "m", content = list(list(type = "text", text = "OK")),
                                 usage = list(input_tokens = 1L, output_tokens = 1L)))),
                               env = parent.frame()) {
  seen <- new.env()
  seen$reqs <- list()
  httr2::local_mocked_responses(function(req) {
    seen$reqs[[length(seen$reqs) + 1L]] <- signed_request(req)
    replies[[min(length(seen$reqs), length(replies))]]
  }, env = env)
  seen
}
runtime_body <- list(model = "x", max_tokens = 16L, fallbacks = "default",
                     messages = list(list(role = "user", content = "hi")))

test_that("6-6-2-7: the address has the region and the model, the model URL-encoded; endpoint may be given", {
  local_api_home()
  tfl_ai_api_connection_save("rt", "bedrock_runtime", model = "jp.anthropic.claude-sonnet-5-5", region = "ap-northeast-1")
  tfl_ai_api_connection_save("arn", "bedrock_runtime", region = "us-east-1", auth = "sigv4",
                             model = "arn:aws:bedrock:us-east-1:123456789012:inference-profile/jp.anthropic.claude-sonnet-5-5")
  tfl_ai_api_connection_save("own", "bedrock_runtime", model = "global.anthropic.claude-opus-5-5", region = "us-west-2",
                             endpoint = "https://bedrock.example.test/model/{model}/invoke")
  d <- tfl_ai_api_connections()
  expect_identical(d$endpoint, c(
    "https://bedrock-runtime.ap-northeast-1.amazonaws.com/model/jp.anthropic.claude-sonnet-5-5/invoke",
    "https://bedrock-runtime.us-east-1.amazonaws.com/model/arn%3Aaws%3Abedrock%3Aus-east-1%3A123456789012%3Ainference-profile%2Fjp.anthropic.claude-sonnet-5-5/invoke",
    "https://bedrock.example.test/model/global.anthropic.claude-opus-5-5/invoke"))
  expect_identical(d$auth, c("bearer", "sigv4", "bearer"))
  expect_true(all(d$untested))
  expect_error(tfl_ai_api_connection_save("x", "bedrock_runtime", region = "us-east-1"), "needs its `model`", fixed = TRUE)
  expect_error(tfl_ai_api_connection_save("x", "bedrock_runtime", model = "jp.anthropic.claude-sonnet-5-5"),
               "needs its `region`", fixed = TRUE)
  # (no prefix is guessed: a bare ID stays as typed)
  tfl_ai_api_connection_save("bare", "bedrock_runtime", model = "claude-sonnet-5-5", region = "us-east-1")
  expect_identical(tfl_ai_api_connections()$model[4L], "claude-sonnet-5-5")
})

test_that("6-6-2-7: the body has the version and no model; no anthropic-version or anthropic-beta header; bearer key", {
  skip_if_not_installed("httr2")
  local_api_home()
  withr::local_envvar(AWS_BEARER_TOKEN_BEDROCK = "bedrock-fictional-key")
  tfl_ai_api_connection_save("rt", "bedrock_runtime", model = "jp.anthropic.claude-sonnet-5-5", region = "us-east-1")
  seen <- local_runtime_mock()
  .ai_api_send("rt", runtime_body, NULL)
  req <- seen$reqs[[1L]]
  expect_identical(req$url, "https://bedrock-runtime.us-east-1.amazonaws.com/model/jp.anthropic.claude-sonnet-5-5/invoke")
  expect_identical(names(req$body$data), c("anthropic_version", "max_tokens", "messages"))
  expect_identical(req$body$data$anthropic_version, "bedrock-2023-05-31")
  h <- httr2::req_get_headers(req, redacted = "reveal")
  expect_identical(h$Authorization, "Bearer bedrock-fictional-key")
  expect_identical(h$`content-type`, "application/json")
  expect_null(h$`anthropic-version`)
  expect_null(h$`anthropic-beta`)
  # (the other kinds still send the header)
  tfl_ai_api_connection_save("bm", "bedrock", region = "us-east-1")
  seen2 <- local_runtime_mock()
  .ai_api_send("bm", runtime_body, NULL)
  expect_identical(httr2::req_get_headers(seen2$reqs[[1L]], redacted = "reveal")$`anthropic-version`, .ai_api_version)
  expect_identical(seen2$reqs[[1L]]$body$data$model, "x")
})

test_that("6-6-2-6, 6-6-2-7: sigv4 signs for \"bedrock\" with the session token; the signature is over the encoded path", {
  skip_if_not_installed("httr2")
  skip_if_not_installed("openssl")
  local_api_home()
  withr::local_envvar(AWS_ACCESS_KEY_ID = "AKIDEXAMPLE", AWS_SECRET_ACCESS_KEY = "fictional-secret",
                      AWS_SESSION_TOKEN = "fictional-session-token")
  for (m in c("jp.anthropic.claude-sonnet-5-5",
              "arn:aws:bedrock:us-east-1:123456789012:inference-profile/jp.anthropic.claude-sonnet-5-5")) {
    tfl_ai_api_connection_save("rt", "bedrock_runtime", model = m, region = "us-east-1", auth = "sigv4")
    seen <- local_runtime_mock()
    .ai_api_send("rt", runtime_body, NULL)
    req <- seen$reqs[[1L]]
    h <- httr2::req_get_headers(req, redacted = "reveal")
    expect_match(h$Authorization, "Credential=AKIDEXAMPLE/[0-9]{8}/us-east-1/bedrock/aws4_request,", perl = TRUE)
    expect_identical(h$`x-amz-security-token`, "fictional-session-token")
    expect_match(h$Authorization, "SignedHeaders=content-type;host;x-amz-date;x-amz-security-token,", fixed = TRUE)
    expect_identical(sub("^.*Signature=", "", h$Authorization), sigv4_signature(req, "fictional-secret"))
  }
  # aws_service overrides the default
  tfl_ai_api_connection_save("rt2", "bedrock_runtime", model = "jp.anthropic.claude-sonnet-5-5", region = "us-east-1",
                             auth = "sigv4", aws_service = "bedrock-mantle")
  seen <- local_runtime_mock()
  .ai_api_send("rt2", runtime_body, NULL)
  expect_match(httr2::req_get_headers(seen$reqs[[1L]], redacted = "reveal")$Authorization, "/us-east-1/bedrock-mantle/aws4_request", fixed = TRUE)
})

test_that("6-6-2-7: errors keep AWS's words: 403, 404, a bare model ID's 400 with the hint, throttling, no network", {
  skip_if_not_installed("httr2")
  local_api_home()
  withr::local_envvar(AWS_BEARER_TOKEN_BEDROCK = "bedrock-fictional-key")
  tfl_ai_api_connection_save("rt", "bedrock_runtime", model = "anthropic.claude-sonnet-5-5", region = "us-east-1")
  stage <- function(status, body, headers = list()) {
    local_runtime_mock(list(do.call(httr2::response, list(status_code = status, headers = c(list(`content-type` = "application/json"), headers),
                                                         body = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE))))))
    tryCatch(.ai_api_send("rt", runtime_body, NULL), tflplanner_ai_api_error = function(e) e)
  }
  e <- stage(403L, list(message = "User is not authorized to perform: bedrock:InvokeModel"))
  expect_identical(e$stage, "auth")
  expect_match(conditionMessage(e), "not authorized to perform: bedrock:InvokeModel", fixed = TRUE)
  expect_no_match(conditionMessage(e), "bedrock-fictional-key", fixed = TRUE)
  e <- stage(404L, list(message = "Could not resolve the foundation model from the provided model identifier."))
  expect_identical(e$stage, "model")
  expect_match(conditionMessage(e), "inference profile ID with a region prefix", fixed = TRUE)
  e <- stage(400L, list(message = paste("Invocation of model ID anthropic.claude-sonnet-5-5 with on-demand throughput isn't supported.",
                                        "Retry your request with the ID or ARN of an inference profile that contains this model.")))
  expect_identical(e$stage, "model")
  expect_match(conditionMessage(e), "Retry your request with the ID or ARN of an inference profile", fixed = TRUE)
  expect_match(conditionMessage(e), "region prefix", fixed = TRUE)
  # a field AWS names is not cut off
  e <- stage(400L, list(message = "messages.0.output_config: Extra inputs are not permitted"))
  expect_identical(e$stage, "http")
  expect_match(conditionMessage(e), "messages.0.output_config: Extra inputs are not permitted", fixed = TRUE)
  for (w in c("thinking.type: adaptive is not supported for this model",
              "output_config: Extra inputs are not permitted for model jp.anthropic.claude-sonnet-5-5")) {
    e <- stage(400L, list(message = w))
    expect_identical(e$stage, "http")
    expect_match(conditionMessage(e), w, fixed = TRUE)
  }
  e <- stage(400L, list(message = "The provided model identifier is invalid."))
  expect_identical(e$stage, "model")
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) {
    list(status = 429L, headers = list(`retry-after` = "0"), body = list(message = "Too many requests"))
  })
  e <- tryCatch(.ai_api_send("rt", runtime_body, NULL), tflplanner_ai_api_error = function(e) e)
  expect_identical(e$stage, "busy")
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) {
    list(status = 503L, headers = list(`retry-after` = "0"), body = list(message = "Service unavailable"))
  })
  e <- tryCatch(.ai_api_send("rt", runtime_body, NULL), tflplanner_ai_api_error = function(e) e)
  expect_identical(e$stage, "busy")
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) list(status = NA_integer_, error = "x", timeout = TRUE))
  e <- tryCatch(.ai_api_send("rt", runtime_body, NULL), tflplanner_ai_api_error = function(e) e)
  expect_identical(e$stage, "timeout")
})

test_that("6-6-2-4, 6-6-2-7: the connection test sends the version, max_tokens and one message; the model is in the address", {
  skip_if_not_installed("httr2")
  local_api_home()
  withr::local_envvar(AWS_BEARER_TOKEN_BEDROCK = "bedrock-fictional-key")
  tfl_ai_api_connection_save("rt", "bedrock_runtime", model = "jp.anthropic.claude-sonnet-5-5", region = "us-east-1")
  seen <- local_runtime_mock()
  r <- tfl_ai_api_connection_test("rt")
  expect_identical(names(seen$reqs[[1L]]$body$data), c("anthropic_version", "max_tokens", "messages"))
  expect_identical(r$reply, "OK")
  expect_identical(r$model, "m")
})

test_that("6-6-1-13: AWS's error text: account numbers and ARNs are hidden, the action stays; a web page says a proxy may have answered", {
  txt <- paste("User: arn:aws:iam::123456789012:user/fictional is not authorized to perform: bedrock-mantle:CreateInference",
               "on resource: arn:aws:bedrock-mantle:us-east-1:123456789012:project/default because no identity-based policy allows it (account 123456789012)")
  s <- .ai_api_said(list(message = txt))
  expect_no_match(s, "123456789012", fixed = TRUE)
  expect_no_match(s, "arn:aws", fixed = TRUE)
  expect_match(s, "perform: bedrock-mantle:CreateInference", fixed = TRUE)
  local_api_home()
  withr::local_envvar(AWS_BEARER_TOKEN_BEDROCK = "bedrock-fictional-key")
  tfl_ai_api_connection_save("rt", "bedrock_runtime", model = "jp.anthropic.claude-sonnet-5-5", region = "us-east-1")
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) {
    list(status = 403L, body = "<html><body>Access denied by the proxy for 123456789012</body></html>")
  })
  e <- tryCatch(.ai_api_send("rt", runtime_body, NULL), tflplanner_ai_api_error = function(e) e)
  expect_identical(e$stage, "auth")
  expect_match(conditionMessage(e), "A company proxy may have answered", fixed = TRUE)
  expect_no_match(conditionMessage(e), "123456789012", fixed = TRUE)
})
