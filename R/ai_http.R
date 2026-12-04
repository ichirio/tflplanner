# ============================================================================
#  The API's sending: one interface, a transport a provider (2026-12-04)
# ----------------------------------------------------------------------------
#  .ai_send(conn, system, messages) sends one Messages API request and gives
#  back the reply (or the error, its credentials redacted).  The parts:
#    .ai_body()        the body: the Messages API's, or Bedrock's InvokeModel
#                      form (anthropic_version "bedrock-2023-05-31", no model)
#    .ai_http_req()    URL, headers and body bytes of a connection's request:
#                      Anthropic (x-api-key), Bedrock with AWS credentials
#                      (SigV4, service "bedrock") or a Bedrock API key (Bearer)
#    .ai_http_perform() / .ai_http_start() + .ai_http_poll()
#                      the request sent with curl: blocking, or on curl's
#                      multi interface so the app's timer can poll it
#    .ai_reply()       the reply read: text, usage, stop reason, or the error
#  Credentials: read here at send time, from the secret store (an API key) or
#  AWS's default chain (.ai_aws_credentials()).  They stay in this R process:
#  never in a file, the browser, a log or an error message (.ai_redact()).
#  Mock mode (.ai_mock_on()) never comes here.
# ============================================================================

# -- mock mode -----------------------------------------------------------------

# Mock mode: nothing is sent and no key is read (the tests, a PC with no key).
# options(tflplanner.ai_mock = TRUE) or the environment variable
# TFLPLANNER_AI_MOCK=true turns it on.
.ai_mock_on <- function() {
  isTRUE(getOption("tflplanner.ai_mock")) ||
    tolower(Sys.getenv("TFLPLANNER_AI_MOCK")) %in% c("1", "true", "yes")
}

# -- redaction -------------------------------------------------------------------

# Text with the secrets it may hold taken out: the values given (the key or
# credentials of this request) and anything shaped like a key, a token or a
# signature
.ai_redact <- function(x, secrets = character()) {
  if (is.null(x)) return(x)
  x <- as.character(x)
  secrets <- unique(as.character(unlist(secrets, use.names = FALSE)))
  secrets <- secrets[!is.na(secrets) & nchar(secrets) >= 6L]
  for (s in secrets[order(-nchar(secrets))]) x <- gsub(s, "[redacted]", x, fixed = TRUE)
  pats <- c("sk-ant-[A-Za-z0-9_-]+", "\\b(AKIA|ASIA)[A-Z0-9]{12,}\\b", "ABSK[A-Za-z0-9+/=]{8,}",
            "bedrock-api-key-[A-Za-z0-9+/=._-]+", "(?i)(bearer)\\s+[A-Za-z0-9._~+/=-]+",
            "(?i)(x-api-key|x-amz-security-token|authorization)([\"']?\\s*[:=]\\s*[\"']?)[^\\s\"',]+",
            "Signature=[0-9a-f]{16,}", "Credential=[A-Za-z0-9]{8,}")
  repl <- c("[redacted]", "[redacted]", "[redacted]", "[redacted]", "\\1 [redacted]", "\\1\\2[redacted]",
            "Signature=[redacted]", "Credential=[redacted]")
  for (k in seq_along(pats)) x <- gsub(pats[k], repl[k], x, perl = TRUE)
  x
}

# -- the body --------------------------------------------------------------------

# A text block, with a cache breakpoint when asked
.ai_block <- function(text, cache = FALSE, ttl = "5m") {
  b <- list(type = "text", text = enc2utf8(as.character(text)))
  if (isTRUE(cache)) b$cache_control <- .ai_cache_control(ttl)
  b
}

.ai_cache_control <- function(ttl = "5m") {
  if (identical(ttl, "1h")) list(type = "ephemeral", ttl = "1h") else list(type = "ephemeral")
}

# The model a connection names: Bedrock's model id or inference profile id
# (global.anthropic.claude-opus-5-5), else the Claude API's (claude-opus-5-5)
.ai_conn_model <- function(conn) {
  m <- trimws(conn$model %||% "")
  if (nzchar(m)) m else .ai_kind_models(conn$kind %||% "anthropic")[1L]
}

# The request's body (a list).  Anthropic: the Messages API's body.  Bedrock
# (InvokeModel): the same without `model` (it is in the URL) and with
# anthropic_version "bedrock-2023-05-31".  Thinking is adaptive and the
# effort the connection's; caching by the breakpoints the caller put in
# `system` / `messages` (Bedrock's bedrock-runtime takes no top-level
# cache_control).  `ping`: a tiny request (the connection's test).
.ai_body <- function(conn, system = NULL, messages, max_tokens = NULL, ping = FALSE) {
  kind <- conn$kind %||% "anthropic"
  b <- list()
  if (!identical(kind, "bedrock")) b$model <- .ai_conn_model(conn)
  if (identical(kind, "bedrock")) b$anthropic_version <- "bedrock-2023-05-31"
  b$max_tokens <- as.integer(max_tokens %||% conn$max_tokens %||% 32000L)
  if (!is.null(system) && length(system)) b$system <- system
  b$messages <- messages
  if (!isTRUE(ping)) {
    b$thinking <- list(type = "adaptive")
    eff <- conn$effort %||% ""
    if (nzchar(eff)) b$output_config <- list(effort = eff)
  } else {
    b$output_config <- list(effort = "low")
  }
  b
}

# The body as JSON bytes (UTF-8)
.ai_json_raw <- function(body) {
  j <- jsonlite::toJSON(body, auto_unbox = TRUE, null = "null", na = "null", digits = NA)
  charToRaw(enc2utf8(as.character(j)))
}

# -- where it goes ---------------------------------------------------------------

# A connection's region (Bedrock): its own, else AWS_REGION /
# AWS_DEFAULT_REGION, else the profile's
.ai_aws_region <- function(conn, env = Sys.getenv) {
  r <- trimws(conn$region %||% "")
  if (nzchar(r)) return(r)
  for (v in c("AWS_REGION", "AWS_DEFAULT_REGION")) if (nzchar(env(v))) return(env(v))
  p <- .ai_aws_profile_name(conn, env)
  cfg <- .ai_aws_ini(.ai_aws_file("config", env))
  r <- cfg[[if (identical(p, "default")) "default" else paste("profile", p)]]$region
  if (is.null(r)) "" else r
}

# The URL of a connection's request.  conn$endpoint (a company's gateway or a
# VPC endpoint) replaces the base: Anthropic's https://api.anthropic.com,
# Bedrock's https://bedrock-runtime.<region>.amazonaws.com
.ai_url <- function(conn, region = NULL) {
  base <- sub("/+$", "", trimws(conn$endpoint %||% ""))
  if (identical(conn$kind, "bedrock")) {
    if (!nzchar(base)) {
      if (!nzchar(region %||% "")) .ai_stop("Bedrock needs a region (region, or AWS_REGION).")
      base <- sprintf("https://bedrock-runtime.%s.amazonaws.com", region)
    }
    # (the model id once encoded in the path: an ARN's ':' and '/' too)
    return(paste0(base, "/model/", .ai_uri_encode(.ai_conn_model(conn)), "/invoke"))
  }
  if (!nzchar(base)) base <- "https://api.anthropic.com"
  paste0(base, "/v1/messages")
}

# host (with a port that is not the scheme's), path, query of a URL
.ai_url_parts <- function(url) {
  m <- regmatches(url, regexec("^(https?)://([^/?#]+)([^?#]*)(\\?[^#]*)?", url))[[1L]]
  if (!length(m)) stop("Not a URL: ", url, call. = FALSE)
  host <- m[3L]
  host <- sub(if (m[2L] == "https") ":443$" else ":80$", "", host)
  list(scheme = m[2L], host = host, path = if (nzchar(m[4L])) m[4L] else "/",
       query = sub("^\\?", "", m[5L]))
}

# -- SigV4 -----------------------------------------------------------------------

.ai_unreserved <- charToRaw(paste0(c(LETTERS, letters, 0:9, "-", "_", ".", "~"), collapse = ""))

# RFC 3986 encoding as SigV4 wants it: every byte but A-Z a-z 0-9 - _ . ~
.ai_uri_encode <- function(x) {
  vapply(x, function(s) {
    b <- charToRaw(enc2utf8(s))
    keep <- b %in% .ai_unreserved
    out <- sprintf("%%%02X", as.integer(b))
    out[keep] <- vapply(b[keep], rawToChar, "")
    paste0(out, collapse = "")
  }, "", USE.NAMES = FALSE)
}

.ai_sha256_hex <- function(x) {
  if (is.character(x)) x <- charToRaw(enc2utf8(x))
  digest::digest(x, algo = "sha256", serialize = FALSE)
}

.ai_hmac <- function(key, msg) {
  if (is.character(key)) key <- charToRaw(enc2utf8(key))
  digest::hmac(key, charToRaw(enc2utf8(msg)), algo = "sha256", raw = TRUE)
}

# The signed headers of a request (AWS Signature Version 4, the header form).
# `headers` the ones to sign (names any case; host is added from the URL),
# `body` raw, `creds` list(access_key_id, secret_access_key, session_token),
# `time` POSIXct.  The path is encoded once in `url` and again here (every
# service but S3).  Gives the headers to send (with Authorization,
# X-Amz-Date, X-Amz-Security-Token) and, for the tests, attr "canonical".
.ai_sigv4 <- function(method, url, headers = character(), body = raw(), creds, region, service,
                      time = Sys.time()) {
  u <- .ai_url_parts(url)
  amz_date <- format(as.POSIXct(time), "%Y%m%dT%H%M%SZ", tz = "UTC")
  day <- substr(amz_date, 1L, 8L)
  h <- c(headers, host = u$host, `x-amz-date` = amz_date)
  if (nzchar(creds$session_token %||% "")) h <- c(h, `x-amz-security-token` = creds$session_token)
  nm <- tolower(names(h))
  val <- gsub(" +", " ", trimws(unname(h)))
  keep <- !duplicated(nm, fromLast = TRUE)
  nm <- nm[keep]
  val <- val[keep]
  o <- order(nm)
  nm <- nm[o]
  val <- val[o]
  segs <- strsplit(u$path, "/", fixed = TRUE)[[1L]]
  cpath <- paste(.ai_uri_encode(segs), collapse = "/")
  if (!nzchar(cpath)) cpath <- "/"
  if (endsWith(u$path, "/") && !endsWith(cpath, "/")) cpath <- paste0(cpath, "/")
  q <- if (is.na(u$query) || !nzchar(u$query)) "" else {
    kv <- strsplit(strsplit(u$query, "&", fixed = TRUE)[[1L]], "=", fixed = TRUE)
    k <- .ai_uri_encode(vapply(kv, function(p) utils::URLdecode(p[1L]), ""))
    v <- .ai_uri_encode(vapply(kv, function(p) if (length(p) > 1L) utils::URLdecode(p[2L]) else "", ""))
    o2 <- order(k, v)
    paste(paste0(k[o2], "=", v[o2]), collapse = "&")
  }
  signed <- paste(nm, collapse = ";")
  canonical <- paste(toupper(method), cpath, q, paste0(paste0(nm, ":", val, "\n"), collapse = ""),
                     signed, .ai_sha256_hex(body), sep = "\n")
  scope <- paste(day, region, service, "aws4_request", sep = "/")
  to_sign <- paste("AWS4-HMAC-SHA256", amz_date, scope, .ai_sha256_hex(canonical), sep = "\n")
  k <- .ai_hmac(paste0("AWS4", creds$secret_access_key), day)
  k <- .ai_hmac(k, region)
  k <- .ai_hmac(k, service)
  k <- .ai_hmac(k, "aws4_request")
  sig <- paste(format(.ai_hmac(k, to_sign)), collapse = "")
  out <- c(h[!tolower(names(h)) %in% "host"],
           Authorization = sprintf("AWS4-HMAC-SHA256 Credential=%s/%s, SignedHeaders=%s, Signature=%s",
                                   creds$access_key_id, scope, signed, sig))
  structure(out, canonical = canonical, signature = sig, string_to_sign = to_sign)
}

# -- AWS credentials: the default chain ------------------------------------------

# The files of the shared config: AWS_CONFIG_FILE / AWS_SHARED_CREDENTIALS_FILE,
# else <home>/.aws/config and <home>/.aws/credentials (home: USERPROFILE on
# Windows, as the AWS CLI's)
.ai_aws_file <- function(which = c("config", "credentials"), env = Sys.getenv) {
  which <- match.arg(which)
  v <- env(if (which == "config") "AWS_CONFIG_FILE" else "AWS_SHARED_CREDENTIALS_FILE")
  if (nzchar(v)) return(v)
  home <- if (.Platform$OS.type == "windows" && nzchar(env("USERPROFILE"))) env("USERPROFILE") else env("HOME")
  if (!nzchar(home)) home <- path.expand("~")
  file.path(home, ".aws", which)
}

# An INI file as a list of sections, each a list of key = value
.ai_aws_ini <- function(f) {
  if (!length(f) || !file.exists(f)) return(list())
  out <- list()
  sec <- NULL
  for (ln in readLines(f, warn = FALSE, encoding = "UTF-8")) {
    ln <- trimws(sub("^\\s*[#;].*$", "", ln))
    if (!nzchar(ln)) next
    if (grepl("^\\[.*\\]$", ln)) {
      sec <- trimws(gsub("^\\[|\\]$", "", ln))
      if (is.null(out[[sec]])) out[[sec]] <- list()
    } else if (!is.null(sec) && grepl("=", ln, fixed = TRUE)) {
      k <- trimws(sub("=.*$", "", ln))
      out[[sec]][[k]] <- trimws(sub("^[^=]*=", "", ln))
    }
  }
  out
}

.ai_aws_profile_name <- function(conn = list(), env = Sys.getenv) {
  p <- trimws(conn$aws_profile %||% "")
  if (!nzchar(p)) p <- env("AWS_PROFILE")
  if (!nzchar(p)) p <- "default"
  p
}

.ai_creds <- function(id, secret, token = "", source = "") {
  if (!nzchar(id %||% "") || !nzchar(secret %||% "")) return(NULL)
  list(access_key_id = id, secret_access_key = secret, session_token = token %||% "", source = source)
}

# A GET / PUT for the credential endpoints (container, instance, STS), short
# timeouts: list(status, body).  Tests give their own.
.ai_cred_http <- function(url, method = "GET", headers = character(), timeout = 2) {
  h <- curl::new_handle()
  curl::handle_setopt(h, customrequest = method, connecttimeout = timeout, timeout = timeout * 3)
  if (identical(method, "PUT")) curl::handle_setopt(h, upload = FALSE, postfields = "")
  if (length(headers)) curl::handle_setheaders(h, .list = as.list(headers))
  r <- curl::curl_fetch_memory(url, handle = h)
  list(status = r$status_code, body = rawToChar(r$content))
}

# The credentials of a connection, in AWS's default order:
#  1 the environment: AWS_ACCESS_KEY_ID, AWS_SECRET_ACCESS_KEY, AWS_SESSION_TOKEN
#  2 web identity (EKS and the like): AWS_WEB_IDENTITY_TOKEN_FILE + AWS_ROLE_ARN,
#    STS AssumeRoleWithWebIdentity
#  3 the shared config's profile (conn$aws_profile, else AWS_PROFILE, else
#    default): its static keys, or its credential_process
#  4 a container's role (ECS / EKS Pod Identity): AWS_CONTAINER_CREDENTIALS_*
#  5 an instance's role: IMDSv2 (unless AWS_EC2_METADATA_DISABLED=true)
# A profile named on the connection is used alone (1, 2, 4, 5 skipped).  Not
# done (an error that says so): a profile of SSO (sso_*) or of an assumed
# role (role_arn / source_profile).  Gives list(access_key_id,
# secret_access_key, session_token, source); `source` is safe to show.
.ai_aws_credentials <- function(conn = list(), env = Sys.getenv, http = .ai_cred_http,
                                run = .ai_cred_process) {
  named <- nzchar(trimws(conn$aws_profile %||% ""))
  if (!named) {
    c1 <- .ai_creds(env("AWS_ACCESS_KEY_ID"), env("AWS_SECRET_ACCESS_KEY"), env("AWS_SESSION_TOKEN"),
                    "environment variables")
    if (!is.null(c1)) return(c1)
    if (nzchar(env("AWS_WEB_IDENTITY_TOKEN_FILE")) && nzchar(env("AWS_ROLE_ARN"))) {
      return(.ai_aws_web_identity(conn, env, http))
    }
  }
  p <- .ai_aws_profile_name(conn, env)
  cr <- .ai_aws_ini(.ai_aws_file("credentials", env))[[p]]
  cf <- .ai_aws_ini(.ai_aws_file("config", env))[[if (identical(p, "default")) "default" else paste("profile", p)]]
  pr <- utils::modifyList(cf %||% list(), cr %||% list())
  if (length(pr)) {
    c3 <- .ai_creds(pr$aws_access_key_id, pr$aws_secret_access_key, pr$aws_session_token %||% "",
                    paste("profile", p))
    if (!is.null(c3)) return(c3)
    if (nzchar(pr$credential_process %||% "")) {
      x <- run(pr$credential_process)
      c3 <- .ai_creds(x$AccessKeyId, x$SecretAccessKey, x$SessionToken %||% "",
                      paste("profile", p, "(credential_process)"))
      if (!is.null(c3)) return(c3)
      .ai_stop("The profile's credential_process gave no AccessKeyId / SecretAccessKey.")
    }
    if (any(grepl("^sso_", names(pr))) || !is.null(pr$role_arn)) {
      .ai_stop(paste0("The AWS profile '%s' uses SSO or an assumed role, which tflplanner does not ",
                      "read yet. Add to the profile: credential_process = aws configure ",
                      "export-credentials --profile %s --format process (run aws sso login first)."), p, p)
    }
  }
  if (named) .ai_stop("No credentials in the AWS profile '%s'.", p)
  c4 <- .ai_aws_container(env, http)
  if (!is.null(c4)) return(c4)
  if (!identical(tolower(env("AWS_EC2_METADATA_DISABLED")), "true")) {
    c5 <- tryCatch(.ai_aws_imds(env, http), error = function(e) NULL)
    if (!is.null(c5)) return(c5)
  }
  .ai_stop(paste0("No AWS credentials found (environment variables, profile, container or instance role). ",
                  "Set them outside the app, or choose the Bedrock API key."))
}

# credential_process: the command's JSON (Version 1)
.ai_cred_process <- function(cmd) {
  sh <- if (.Platform$OS.type == "windows") c("cmd.exe", "/c") else c("/bin/sh", "-c")
  r <- processx::run(sh[1L], c(sh[-1L], cmd), error_on_status = FALSE, timeout = 60)
  if (r$status != 0L) .ai_stop("The profile's credential_process failed (status %d).", as.integer(r$status))
  jsonlite::fromJSON(r$stdout)
}

.ai_aws_container <- function(env, http) {
  rel <- env("AWS_CONTAINER_CREDENTIALS_RELATIVE_URI")
  full <- env("AWS_CONTAINER_CREDENTIALS_FULL_URI")
  url <- if (nzchar(rel)) paste0("http://169.254.170.2", rel) else if (nzchar(full)) full else return(NULL)
  tok <- env("AWS_CONTAINER_AUTHORIZATION_TOKEN")
  tf <- env("AWS_CONTAINER_AUTHORIZATION_TOKEN_FILE")
  if (nzchar(tf) && file.exists(tf)) tok <- trimws(paste(readLines(tf, warn = FALSE), collapse = ""))
  r <- http(url, "GET", if (nzchar(tok)) c(Authorization = tok) else character())
  if (r$status != 200L) .ai_stop("The container's credentials endpoint answered %d.", as.integer(r$status))
  x <- jsonlite::fromJSON(r$body)
  .ai_creds(x$AccessKeyId, x$SecretAccessKey, x$Token %||% "", "container role")
}

.ai_aws_imds <- function(env, http) {
  base <- env("AWS_EC2_METADATA_SERVICE_ENDPOINT")
  if (!nzchar(base)) base <- "http://169.254.169.254"
  base <- sub("/+$", "", base)
  t <- http(paste0(base, "/latest/api/token"), "PUT", c(`X-aws-ec2-metadata-token-ttl-seconds` = "21600"), 1)
  if (t$status != 200L) return(NULL)
  h <- c(`X-aws-ec2-metadata-token` = t$body)
  r <- http(paste0(base, "/latest/meta-data/iam/security-credentials/"), "GET", h, 1)
  if (r$status != 200L) return(NULL)
  role <- trimws(strsplit(r$body, "\n", fixed = TRUE)[[1L]][1L])
  r <- http(paste0(base, "/latest/meta-data/iam/security-credentials/", role), "GET", h, 1)
  if (r$status != 200L) return(NULL)
  x <- jsonlite::fromJSON(r$body)
  .ai_creds(x$AccessKeyId, x$SecretAccessKey, x$Token %||% "", "instance role")
}

.ai_aws_web_identity <- function(conn, env, http) {
  tok <- trimws(paste(readLines(env("AWS_WEB_IDENTITY_TOKEN_FILE"), warn = FALSE), collapse = ""))
  region <- .ai_aws_region(conn, env)
  host <- if (nzchar(region)) sprintf("sts.%s.amazonaws.com", region) else "sts.amazonaws.com"
  sess <- env("AWS_ROLE_SESSION_NAME")
  if (!nzchar(sess)) sess <- "tflplanner"
  q <- paste0("Action=AssumeRoleWithWebIdentity&Version=2011-06-15&RoleSessionName=", .ai_uri_encode(sess),
              "&RoleArn=", .ai_uri_encode(env("AWS_ROLE_ARN")), "&WebIdentityToken=", .ai_uri_encode(tok))
  r <- http(paste0("https://", host, "/?", q), "GET", c(Accept = "application/json"), 5)
  if (r$status != 200L) .ai_stop("STS AssumeRoleWithWebIdentity answered %d.", as.integer(r$status))
  x <- jsonlite::fromJSON(r$body)
  c <- x$AssumeRoleWithWebIdentityResponse$AssumeRoleWithWebIdentityResult$Credentials
  .ai_creds(c$AccessKeyId, c$SecretAccessKey, c$SessionToken %||% "", "web identity role")
}

# -- the request -----------------------------------------------------------------

# The secret a connection reads with an API key: its key_env (the variable's
# or the key store entry's name), else ANTHROPIC_API_KEY (Anthropic) or
# AWS_BEARER_TOKEN_BEDROCK (Bedrock)
.ai_key_ref <- function(conn) {
  r <- trimws(conn$key_env %||% "")
  if (nzchar(r)) r else if (identical(conn$kind, "bedrock")) "AWS_BEARER_TOKEN_BEDROCK" else "ANTHROPIC_API_KEY"
}

# A request ready to send: list(url, headers, body (raw), secrets (the values
# to redact), auth (what was used, safe to show)).  `secret` the secret
# store; `aws` the credentials function (the tests give theirs).
.ai_http_req <- function(conn, body, secret = .ai_stores()$secret, aws = .ai_aws_credentials,
                         time = Sys.time()) {
  raw <- if (is.raw(body)) body else .ai_json_raw(body)
  kind <- conn$kind %||% "anthropic"
  if (!kind %in% c("anthropic", "bedrock")) {
    .ai_stop("Sending to %s is not built yet: Anthropic API and Amazon Bedrock only.", kind)
  }
  base <- c(`content-type` = "application/json", accept = "application/json")
  if (identical(kind, "anthropic")) {
    ref <- .ai_key_ref(conn)
    key <- if (isTRUE(secret$has(ref))) secret$get(ref) else ""
    if (!nzchar(key)) .ai_stop("No key: %s is not set (key store or environment variable).", ref)
    return(list(url = .ai_url(conn), headers = c(base, `x-api-key` = key, `anthropic-version` = "2023-06-01"),
                body = raw, secrets = key, auth = paste("API key", ref)))
  }
  region <- .ai_aws_region(conn)
  url <- .ai_url(conn, region)
  if (identical(conn$auth, "api_key")) {
    ref <- .ai_key_ref(conn)
    tok <- if (isTRUE(secret$has(ref))) secret$get(ref) else ""
    if (!nzchar(tok)) .ai_stop("No Bedrock API key: %s is not set.", ref)
    return(list(url = url, headers = c(base, Authorization = paste("Bearer", tok)), body = raw,
                secrets = tok, auth = paste("Bedrock API key", ref)))
  }
  if (!nzchar(region)) .ai_stop("Bedrock needs a region (region, or AWS_REGION).")
  cr <- aws(conn)
  h <- .ai_sigv4("POST", url, base, raw, cr, region, "bedrock", time)
  list(url = url, headers = c(h), body = raw,
       secrets = c(cr$secret_access_key, cr$session_token, cr$access_key_id),
       auth = paste("AWS credentials:", cr$source))
}

.ai_curl_handle <- function(req, timeout = 1800) {
  h <- curl::new_handle()
  curl::handle_setopt(h, customrequest = "POST", post = TRUE, copypostfields = req$body,
                      connecttimeout = 30, timeout = timeout, tcp_keepalive = 1L)
  # (no Expect: 100-continue on a large body)
  curl::handle_setheaders(h, .list = c(as.list(req$headers), list(Expect = "")))
  h
}

# Send and wait: list(status, body (text), headers, secs)
.ai_http_perform <- function(req, timeout = 1800) {
  t0 <- Sys.time()
  .ai_http_res(curl::curl_fetch_memory(req$url, handle = .ai_curl_handle(req, timeout)), t0)
}

# curl's response as the reply reads it: the headers by their (lower-case)
# names -- retry-after, x-amzn-errortype
.ai_http_res <- function(r, t0) {
  list(status = r$status_code, body = rawToChar(r$content), headers = curl::parse_headers_list(r$headers),
       secs = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

# Send without waiting (curl's multi interface): a job the app polls on its
# timer with .ai_http_poll(), which gives NULL until the reply is in
.ai_http_start <- function(req, timeout = 1800) {
  job <- new.env(parent = emptyenv())
  job$pool <- curl::new_pool()
  job$t0 <- Sys.time()
  job$res <- NULL
  curl::curl_fetch_multi(
    req$url, handle = .ai_curl_handle(req, timeout), pool = job$pool,
    done = function(r) job$res <- .ai_http_res(r, job$t0),
    fail = function(msg) {
      job$res <- list(status = 0L, body = "", error = msg,
                      secs = as.numeric(difftime(Sys.time(), job$t0, units = "secs")))
    })
  job
}

.ai_http_poll <- function(job, wait = 0.25) {
  if (is.null(job$res)) curl::multi_run(timeout = wait, pool = job$pool)
  job$res
}

# -- the reply -------------------------------------------------------------------

# A response read: list(ok, status, text (the reply's text blocks), content,
# usage (input, cache write, cache read, output tokens), stop_reason, model,
# id, error (one line, redacted), secs)
.ai_reply <- function(res, secrets = character()) {
  zero <- list(input_tokens = 0L, cache_creation_input_tokens = 0L, cache_read_input_tokens = 0L,
               output_tokens = 0L)
  if (!is.null(res$error) || isTRUE(res$status == 0L)) {
    return(list(ok = FALSE, status = 0L, usage = zero, secs = res$secs %||% 0,
                error = .ai_redact(paste("No answer:", res$error %||% "connection failed"), secrets)))
  }
  x <- tryCatch(jsonlite::fromJSON(res$body, simplifyVector = FALSE), error = function(e) NULL)
  if (res$status >= 300L || is.null(x)) {
    typ <- x$error$type %||% x$type %||% res$headers[["x-amzn-errortype"]] %||% ""
    msg <- x$error$message %||% x$message %||% x$Message %||% substr(res$body %||% "", 1L, 300L)
    return(list(ok = FALSE, status = res$status, usage = zero, secs = res$secs %||% 0,
                error_type = sub(":.*$", "", typ),
                retry_after = suppressWarnings(as.numeric(res$headers[["retry-after"]] %||% NA))[1L],
                error = .ai_redact(trimws(sprintf("HTTP %d %s: %s", res$status, sub(":.*$", "", typ), msg)),
                                   secrets)))
  }
  u <- x$usage %||% list()
  usage <- lapply(names(zero), function(k) as.integer(u[[k]] %||% 0L))
  names(usage) <- names(zero)
  w1h <- as.integer(u[["cache_creation"]][["ephemeral_1h_input_tokens"]] %||% 0L)
  text <- paste(vapply(Filter(function(b) identical(b$type, "text"), x$content), function(b) b$text, ""),
                collapse = "")
  list(ok = TRUE, status = res$status, text = text, content = x$content, usage = usage, cache_1h = w1h,
       stop_reason = x$stop_reason %||% "", model = x$model %||% "", id = x$id %||% "",
       secs = res$secs %||% 0)
}

# Whether a failed reply is worth sending again as it is: no answer (the
# connection), too many requests, the service busy or failing (Anthropic's
# 429 / 500 / 529 overloaded_error; Bedrock's ThrottlingException,
# ServiceUnavailableException, ModelNotReadyException), not a request the
# service refuses (400, 401, 403, 404, 413)
.ai_retryable <- function(rep) {
  st <- as.integer(rep$status %||% 0L)
  st == 0L || st == 408L || st == 429L || st >= 500L ||
    (rep$error_type %||% "") %in% c("overloaded_error", "ThrottlingException", "ServiceUnavailableException",
                                     "ModelNotReadyException", "InternalServerException")
}

# The wait before the n-th try again: the service's retry-after when it says
# one (at most 120 s), else 5, 10, 20, 40 s (option tflplanner.ai_retry_base,
# 5), with up to a fifth more at random
.ai_retry_wait <- function(rep, n) {
  ra <- rep$retry_after %||% NA_real_
  if (!is.na(ra) && ra >= 0) return(min(ra, 120))
  b <- as.numeric(getOption("tflplanner.ai_retry_base", 5)) * 2^(n - 1L)
  b + stats::runif(1L, 0, b / 5)
}

# An error that stops a request before it is sent (no key, no region, no
# credentials): its words are a fixed template, kept on the condition, so a
# screen can show them in its own language (.ai_error_text()).
.ai_stop <- function(fmt, ...) {
  args <- list(...)
  stop(structure(class = c("ai_error", "error", "condition"),
                 list(message = if (length(args)) do.call(sprintf, c(list(fmt), args)) else fmt,
                      fmt = fmt, args = args, call = NULL)))
}

# A failed reply's words in the screen's language: the template translated
# when there is one, then redacted
.ai_error_text <- function(r, t = identity) {
  if (is.null(r$error_fmt)) return(r$error)
  f <- t(r$error_fmt)
  .ai_redact(if (length(r$error_args)) do.call(sprintf, c(list(f), r$error_args)) else f)
}

# One request sent and waited for, through the connection's transport:
# .ai_reply()'s list.  An error before the sending (no key, no region) is a
# reply with ok = FALSE too, its text redacted.
.ai_send <- function(conn, system = NULL, messages, max_tokens = NULL, ping = FALSE,
                     secret = .ai_stores()$secret, aws = .ai_aws_credentials, perform = .ai_http_perform) {
  req <- tryCatch(.ai_http_req(conn, .ai_body(conn, system, messages, max_tokens, ping), secret, aws),
                  error = function(e) e)
  if (inherits(req, "error")) {
    return(list(ok = FALSE, status = 0L, error = .ai_redact(conditionMessage(req)), usage = NULL,
                error_fmt = req$fmt, error_args = req$args))
  }
  res <- tryCatch(perform(req), error = function(e) list(status = 0L, error = conditionMessage(e)))
  out <- .ai_reply(res, req$secrets)
  out$auth <- req$auth
  out
}

# The connection tried: a tiny request.  list(ok, text (one line to show;
# `t` the app's words))
.ai_conn_try <- function(conn, ..., t = identity) {
  r <- .ai_send(conn, NULL, list(list(role = "user", content = list(.ai_block("Reply with the word OK.")))),
                max_tokens = 64L, ping = TRUE, ...)
  if (!isTRUE(r$ok)) return(list(ok = FALSE, text = .ai_error_text(r, t)))
  list(ok = TRUE, usage = r$usage, text = sprintf(
    t("Connected: reply in %.1f s, input %d, output %d tokens, model %s (%s)"), r$secs %||% 0,
    r$usage$input_tokens, r$usage$output_tokens, r$model %||% "", r$auth %||% ""))
}
