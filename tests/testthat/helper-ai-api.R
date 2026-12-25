# The AI API's test study, its fictional key and the mock transport
# (test-ai-api-run.R, test-ai-api-answers.R).  No request leaves the PC:
# every reply comes from the mock (option tflplanner.ai_api_transport), the
# key is a fictional string, the keyring is mocked.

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
    # (the good drafts pass tflspec::tfl_check_spec() too, which tfl_ai_run()
    # runs before the build, 6-4-3-3: no TOC analysis set the drafts' data do
    # not name, no header N the drafts' template does not count)
    toc <- file.path(d, "spec", "toc.yml")
    writeLines(grep("^    population: ", readLines(toc, encoding = "UTF-8"), value = TRUE, invert = TRUE), toc)
    # the good drafts, as text, from the stored answers
    scratch <- file.path(tempfile("ai-api-drafts"), "study")
    dir.create(scratch, recursive = TRUE)
    file.copy(list.files(d, full.names = TRUE, all.files = TRUE, no.. = TRUE), scratch, recursive = TRUE)
    ai_drafts_from_fixtures(scratch, only = c("demographics-1", "ae-1"))
    rd <- function(id) gsub("(N={n})", "(all)", paste(readLines(
      file.path(scratch, "ai", "spec", "outputs", paste0(id, ".yml")), encoding = "UTF-8"), collapse = "\n"),
      fixed = TRUE)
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

# ---- bedrock-runtime: the request as it would be signed (fake keys, no network) ----

# The request httr2 would send, signed: the mock of httr2 gets it before the
# signature policy runs, so it is applied here (httr2's own function)
signed_request <- function(req) httr2:::auth_sign(httr2:::req_prepare(req))

# An independent computation of a SigV4 signature (AWS's documented steps):
# the canonical path is the sent path with its "%" encoded again, which is
# what AWS asks of every service but S3.  Returns the signature to compare
# with the request's Authorization header.
sigv4_signature <- function(req, secret) {
  testthat::skip_if_not_installed("curl", "6.0.0")
  testthat::skip_if_not_installed("openssl", "2.0.0")
  h <- httr2::req_get_headers(req, redacted = "reveal")
  auth <- h$Authorization
  scope <- sub("^.*Credential=[^/]+/([^,]+),.*$", "\\1", auth)
  signed <- sub("^.*SignedHeaders=([^,]+),.*$", "\\1", auth)
  u <- curl::curl_parse_url(req$url, decode = FALSE)
  vals <- c(as.list(h), list(host = u$host))
  names(vals) <- tolower(names(vals))
  canon_headers <- paste0(vapply(strsplit(signed, ";", fixed = TRUE)[[1L]],
                                 function(n) paste0(n, ":", trimws(vals[[n]]), "\n"), ""), collapse = "")
  payload <- as.character(openssl::sha256(httr2:::req_body_render(req)))
  canon <- paste(c("POST", gsub("%", "%25", u$path, fixed = TRUE), "", canon_headers, signed, payload), collapse = "\n")
  parts <- strsplit(scope, "/", fixed = TRUE)[[1L]]
  to_sign <- paste(c("AWS4-HMAC-SHA256", vals[["x-amz-date"]], scope, as.character(openssl::sha256(canon))), collapse = "\n")
  hm <- function(key, msg) openssl::sha256(charToRaw(msg), key = key)
  k <- hm(charToRaw(paste0("AWS4", secret)), parts[1L])
  for (p in parts[-1L]) k <- hm(k, p)
  as.vector(unclass(as.character(hm(k, to_sign))))
}

# ---- a fake OS keyring (no test touches a real one) ---------------------------
# Entries by user name in `ring$stored`; an entry over `limit` bytes is
# refused as Windows Credential Manager refuses it (2,560 bytes), with an
# error whose words hold the value -- what a keyring's own message might do.
local_fake_ring <- function(limit = 2560L, env = parent.frame()) {
  ring <- new.env()
  ring$stored <- list()
  ring$fail_on <- NULL   # an entry name whose write fails
  testthat::local_mocked_bindings(
    .ai_api_keyring_ok = function() TRUE,
    .ai_api_keyring_get = function(name) ring$stored[[name]],
    .ai_api_keyring_set = function(name, value = NULL) {
      if (nchar(value, "bytes") > limit || identical(name, ring$fail_on)) {
        stop("CredWrite failed for ", value, call. = FALSE)
      }
      ring$stored[[name]] <- value
      invisible()
    },
    .ai_api_keyring_delete = function(name) {
      ring$stored[[name]] <- NULL
      invisible()
    },
    .package = "tflplanner", .env = env)
  ring
}

# Made-up AWS keys (no real key has these values); a token of `n` characters
fake_aws <- function(n = 900L) {
  list(id = "ASIAFICTIONAL0000TEST", secret = "fictional+Secret/Key0000000000000000TEST",
       token = paste0("FwoGZXIvYXdzEFICTIONAL", strrep("t0Ken+/", ceiling(n / 7)))[1L] |> substr(1L, n))
}

# ---- a question of the AI asked about (test-ai-api-ask.R, test-ai-ask-ui.R) ----

ask_question <- paste0(
  "Q1 [demographics-1] T-14-1-1: 投与群はどちらの変数で分けますか。\n",
  "  where: シェル T-DM の 3 行目: 「by treatment」\n    SAP 5.5: \"as treated\"\n",
  "  choices: (a) TRT01A: 列の (N) が実投与の人数になる; (b) TRT01P: 列の (N) が割付の人数になる\n",
  "  -- default taken: TRT01A")

ask_study <- function(question = ask_question, env = parent.frame()) {
  d <- api_study(env)
  dir.create(file.path(d, "ai", "api"), showWarnings = FALSE)
  put_question(d, question)
  d
}
put_question <- function(d, question) {
  yaml::write_yaml(list(request = "demographics-1", questions = list(
    list(id = "Q1", text = question, blocker = grepl("BLOCKER", question)))),
    file.path(d, "ai", "api", "questions-demographics-1.yml"))
}
ask_mock <- function(replies, env = parent.frame()) {
  seen <- new.env()
  seen$bodies <- list()
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) {
    seen$bodies[[length(seen$bodies) + 1L]] <- body
    replies[[min(length(seen$bodies), length(replies))]]
  }, .local_envir = env)
  seen
}
said <- function(m) paste(vapply(m$content, function(b) b$text, ""), collapse = "\n")
