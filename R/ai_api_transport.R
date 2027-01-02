# ============================================================================
#  The AI API's transport: one entry point for every request (spec 6-6,
#  6-6-1-13)
# ============================================================================
#
#  .ai_api_send(connection, body) POSTs a Messages API body to a connection
#  and returns the parsed response with its timing.  It asks
#  getOption("tflplanner.ai_api_transport") first: a function there is
#  called instead of the network, function(connection, body), returning
#  list(status, headers, body, error) -- the tests' mock, and the seam where
#  a server version puts its own transport.  The hook gets no secret.
#
#  A busy service (429, 529) or a server error (5xx) is tried again after a
#  wait (its retry-after, else 2, 4, 8 seconds), 4 tries in all; then the
#  request stops, saying why.  Every stop is an error of class
#  `tflplanner_ai_api_error` with its `stage`: "no_key", "auth", "expired", "model",
#  "network", "subject" (a subject's ID in the body: not sent), "timeout" (no reply in time: it may have been made and
#  billed), "busy", "not_service" (an OK status whose body is not the
#  service's: a proxy's page) or "http"; a transport's list may say `timeout = TRUE`.
#  No message holds a key: it names the variable or the keyring entry.

.ai_api_version <- "2026-10-21"   # curl/examples.md, "Required Headers"
.ai_api_tries <- 4L

.ai_api_error <- function(stage, message, status = NA_integer_, connection = NULL) {
  stop(structure(class = c("tflplanner_ai_api_error", "error", "condition"),
                 list(message = message, call = NULL, stage = stage, status = status, connection = connection)))
}

.ai_api_fail_no_key <- function(conn) {
  .ai_api_error("no_key", sprintf(
    "The connection \"%s\" stopped at: no key. Put its key in %s.",
    conn$name, .ai_api_secret_places(conn)), connection = conn$name)
}

# 429 (rate limit), 529 (overloaded), 5xx (server error)
.ai_api_transient <- function(status) {
  !is.na(status) && (status %in% c(429L, 529L) || (status >= 500L && status < 600L))
}

# The wait before try i + 1: the response's retry-after (seconds), else
# 2^i seconds
.ai_api_wait <- function(headers, i) {
  names(headers) <- tolower(names(headers))
  ra <- suppressWarnings(as.numeric(headers[["retry-after"]] %||% NA))
  if (length(ra) == 1L && !is.na(ra) && ra >= 0) return(min(ra, 120))
  2^i
}

# The API's own words for an error: its type and message (the Anthropic
# shape, body$error).  Any other body (AWS's {"message": ...} or
# {"Message": ...}, plain text) is shown as it came, on one line, cut at
# about 300 characters (no headers).  `hide`: the request's secrets (its
# key or token, the AWS key ID) -- taken out wherever they appear.
.ai_api_said <- function(body, hide = character()) {
  e <- if (is.list(body)) body$error
  said <- if (is.list(e)) {
    paste(c(e$type, e$message), collapse = ": ")
  } else if (is.list(body) && length(body)) {
    gsub("\\\\[nrt]", " ", as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null")))
  } else if (is.character(body)) {
    paste(body, collapse = " ")
  } else {
    ""
  }
  said <- trimws(gsub("[[:space:]]+", " ", said))
  if (!nzchar(said)) return("")
  for (h in hide[nzchar(hide)]) said <- gsub(h, "[hidden]", said, fixed = TRUE)
  # an AWS account number: an ARN whole, any other 12-digit number (the
  # action named in the text, e.g. bedrock-mantle:CreateInference, stays)
  said <- gsub("arn:aws[a-z-]*:[A-Za-z0-9-]*:[A-Za-z0-9-]*:[0-9]*:[^ \"',;)]*", "[ARN hidden]", said)
  said <- gsub("(?<![0-9])[0-9]{12}(?![0-9])", "[account hidden]", said, perl = TRUE)
  # a SigV4 signature or credential, whatever its key
  said <- gsub("(Signature|Credential)=[^,; \"]+", "\\1=[hidden]", said)
  if (nchar(said) > 500L) said <- paste0(substr(said, 1L, 500L), "...")
  paste0(": ", said)
}

# The secrets of a connection's request, to keep out of a message
.ai_api_hide <- function(conn) {
  v <- tryCatch(.ai_api_secret(conn)$value, error = function(e) NULL)
  v <- as.character(unlist(v, use.names = FALSE))
  c(v, paste("Bearer", v))
}

# A web page, not the service's own words: a company proxy may have answered
.ai_api_is_page <- function(body) {
  is.character(body) && any(grepl("^\\s*(<!DOCTYPE|<html)", body, ignore.case = TRUE))
}

# An OK status with something else than a reply (what came is not shown: a
# proxy's page may name the person)
.ai_api_fail_not_service <- function(conn, res) {
  .ai_api_error("not_service", sprintf(paste0(
    "The connection \"%s\" stopped at: a reply that is not the service's (HTTP %s%s). ",
    "A company proxy may have answered, not the service. Check the endpoint and the network."),
    conn$name, res$status, if (.ai_api_is_page(res$body)) "; the reply is a web page" else ""), status = res$status)
}

.ai_api_fail <- function(conn, res, tries) {
  st <- res$status
  html <- .ai_api_is_page(res$body)
  said <- if (html) "" else .ai_api_said(res$body, .ai_api_hide(conn))
  at <- function(stage, words, ...) {
    .ai_api_error(stage, paste0(sprintf("The connection \"%s\" stopped at: %s", conn$name, words), ...),
                  status = st)
  }
  if (is.na(st) && isTRUE(res$timeout)) {
    at("timeout", "a time-out", " (no reply in time",
       if (length(res$error)) paste0(": ", res$error[1L]),
       "). The reply may still have been made and billed: check the usage in the provider's console ",
       "before sending again.")
  }
  if (is.na(st)) {
    at("network", "no network", " (", sub("[?#].*$", "", conn$endpoint), " could not be reached",
       if (length(res$error)) paste0(": ", res$error[1L]), ").")
  }
  # 6-6-2-4-1: temporary AWS keys (AWS SSO) past their time: AWS answers 403 (400 on
  # some services) with ExpiredToken / ExpiredTokenException, "The security
  # token included in the request is expired"
  if (identical(conn$auth, "sigv4") && st %in% c(400L, 401L, 403L) &&
      grepl("ExpiredToken|security token included in the request is expired", said, ignore.case = TRUE)) {
    at("expired", "the AWS keys have expired", " (HTTP ", st, "). Take new ones from the AWS access portal and put them in again: ",
       .ai_api_secret_places(conn), ".")
  }
  if (st %in% c(401L, 403L)) {
    at("auth", "auth refused", " (HTTP ", st, said, if (html) "; the reply is a web page" else "",
       "). Check the key in ", .ai_api_secret_places(conn), ", and its access.",
       if (html) " A company proxy may have answered, not the service." else "")
  }
  # 404, or a 400 whose text is about the model ID itself (AWS: "...Retry your
  # request with the ID or ARN of an inference profile", "The provided model
  # identifier is invalid", "model ... not found"); a 400 that merely has the
  # word model in it ("thinking is not supported for this model") is an error
  model_err <- st == 404L || (st == 400L && grepl(
    "inference profile|model identifier|model id\\b|model[^.]{0,60}(not found|does not exist|is invalid)|(^|[ :])model: ",
    said, ignore.case = TRUE))
  if (model_err) {
    at("model", "model not found", " (", conn$model, "; HTTP ", st, said,
       "). Check the connection's model: tfl_ai_api_connections().",
       if (identical(conn$kind, "bedrock_runtime")) {
         " On bedrock-runtime the model is an inference profile ID with a region prefix, e.g. jp.anthropic.claude-sonnet-5-5."
       })
  }
  if (.ai_api_transient(st)) {
    at("busy", "the service busy or failing", " (HTTP ", st, said, ", ", tries,
       " tries). Send it again later.")
  }
  at("http", "an error", " (HTTP ", st, said, ").")
}

# Whether a body with an OK status is the service's: a message with its
# `content`, or the count's `input_tokens`.  Only the shape is asked for
.ai_api_is_reply <- function(conn, body) {
  is.list(body) && if (identical(conn$call, "count_tokens")) !is.null(body$input_tokens) else is.list(body$content)
}

# One response, as the transport returns it
.ai_api_response <- function(res) {
  if (!is.list(res)) res <- list()
  st <- suppressWarnings(as.integer(res$status %||% NA_integer_))
  list(status = if (length(st) == 1L) st else NA_integer_, headers = as.list(res$headers %||% list()),
       body = res$body, error = res$error, timeout = isTRUE(res$timeout))
}

# `study_dir`: the study the body was made of (NULL: of none, a test of the
# connection) -- no default, so that every new sender says it: nothing goes
# out that names a subject of its data (.ai_send_gate(), R/ai_subjects.R)
.ai_api_send <- function(connection, body, study_dir) {
  if (!is.null(study_dir)) .ai_send_gate(study_dir, body)
  conn <- if (is.character(connection)) .ai_api_connection_get(connection) else connection
  hook <- getOption("tflplanner.ai_api_transport")
  t0 <- Sys.time()
  for (i in seq_len(.ai_api_tries)) {
    res <- .ai_api_response(if (is.function(hook)) hook(conn, body) else .ai_api_http(conn, body))
    st <- res$status
    if (!is.na(st) && st >= 200L && st < 300L) {
      if (!.ai_api_is_reply(conn, res$body)) .ai_api_fail_not_service(conn, res)
      return(list(response = res$body, status = st, tries = i,
                  seconds = as.numeric(difftime(Sys.time(), t0, units = "secs"))))
    }
    if (.ai_api_transient(st) && i < .ai_api_tries) {
      Sys.sleep(.ai_api_wait(res$headers, i))
      next
    }
    .ai_api_fail(conn, res, i)
  }
}

# The input tokens a body would take, from the connection's count_tokens
# endpoint (<endpoint>/count_tokens; curl: POST /v1/messages/count_tokens),
# through the same entry point: the hook sees the connection with that
# endpoint and `call = "count_tokens"`.  The body: model, system, messages.
.ai_api_count <- function(connection, body, study_dir) {
  conn <- if (is.character(connection)) .ai_api_connection_get(connection) else connection
  conn$endpoint <- paste0(sub("/+$", "", conn$endpoint), "/count_tokens")
  conn$call <- "count_tokens"
  conn$beta <- NULL
  r <- .ai_api_send(conn, body[intersect(c("model", "system", "messages"), names(body))], study_dir)
  n <- suppressWarnings(as.integer(r$response$input_tokens %||% NA_integer_))
  if (length(n) != 1L || is.na(n)) .ai_api_error("http", "count_tokens gave no input_tokens.")
  n
}

# ---- the real transport (httr2) ----------------------------------------------

.ai_api_http <- function(conn, body) {
  .need_pkg("httr2")
  sec <- .ai_api_secret(conn)
  if (identical(sec$where, "none")) .ai_api_fail_no_key(conn)
  # Vertex AI takes the version in the body (shared/api-version-migration.md)
  if (identical(conn$kind, "vertex")) body$anthropic_version <- .ai_api_version
  runtime <- identical(conn$kind, "bedrock_runtime")
  if (runtime) body <- .ai_api_runtime_body(body)
  req <- httr2::request(conn$endpoint)
  req <- httr2::req_method(req, "POST")
  req <- httr2::req_headers(req, `content-type` = "application/json")
  # (bedrock-runtime: the version is in the body, no header)
  if (!runtime) req <- httr2::req_headers(req, `anthropic-version` = .ai_api_version)
  # a beta feature the request uses (the anthropic kind's server-side fallbacks)
  if (length(conn$beta) && !runtime) req <- httr2::req_headers(req, `anthropic-beta` = paste(conn$beta, collapse = ","))
  if (identical(conn$kind, "claude_platform_aws")) {
    ws <- conn$workspace_id %||% Sys.getenv("ANTHROPIC_AWS_WORKSPACE_ID")
    if (nzchar(ws)) req <- httr2::req_headers(req, `anthropic-workspace-id` = ws)
  }
  req <- httr2::req_body_json(req, body, auto_unbox = TRUE, null = "null")
  req <- httr2::req_timeout(req, 600)
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  req <- .ai_api_auth(req, conn, sec$value)
  resp <- tryCatch(httr2::req_perform(req), error = function(e) e)
  if (inherits(resp, "error")) {
    # (a connection's error: curl's words, which hold no header)
    cause <- if (!is.null(resp$parent)) resp$parent else resp
    msg <- conditionMessage(cause)
    timeout <- inherits(cause, "curl_error_operation_timedout") || grepl("Timeout was reached", msg, fixed = TRUE)
    return(list(status = NA_integer_, error = msg, timeout = timeout))
  }
  parsed <- tryCatch(httr2::resp_body_json(resp), error = function(e) NULL)
  # not JSON (an AWS plain-text error, a proxy's page): its text
  if (is.null(parsed)) {
    parsed <- tryCatch(httr2::resp_body_string(resp), error = function(e) NULL)
  }
  list(status = httr2::resp_status(resp), headers = as.list(httr2::resp_headers(resp)),
       body = parsed)
}

# The body of an InvokeModel request (claude-on-amazon-bedrock-legacy, AWS
# InvokeModel / Messages request pages): `anthropic_version` "bedrock-2023-05-31"
# is required in the body; the model is in the address, not the body;
# `fallbacks` is listed as unsupported.  The other fields are the Messages
# API's: max_tokens, messages, system blocks, thinking, output_config
# (effort) and cache_control on blocks are listed for bedrock-runtime
# (thinking, effort, prompt-caching pages; a top-level cache_control is not).
.ai_api_runtime_body <- function(body) {
  body$model <- NULL
  body$fallbacks <- NULL
  c(list(anthropic_version = "bedrock-2023-05-31"), body)
}

# The request signed in with the connection's key (`value`, never shown)
.ai_api_auth <- function(req, conn, value) {
  switch(conn$auth,
         # curl/examples.md: x-api-key.  Foundry and "other": the reference
         # does not name Foundry's header; x-api-key as the Claude API's.
         "x-api-key" = httr2::req_headers(req, `x-api-key` = value, .redact = "x-api-key"),
         # ANTHROPIC_AUTH_TOKEN, a Google token (Vertex), an Entra ID token
         # (Foundry), Bedrock's API key (AWS_BEARER_TOKEN_BEDROCK):
         # Authorization: Bearer -- for Bedrock, Vertex and Foundry the
         # reference does not show the header (untested kinds)
         "bearer" = httr2::req_auth_bearer_token(req, value),
         "sigv4" = .ai_api_auth_aws(req, conn, value),
         .ai_api_stop("Unknown auth method: ", conn$auth, "."))
}
