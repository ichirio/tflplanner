# The Bedrock path end to end, offline: a study's real request (its AI kit),
# the body and SigV4 signature tflplanner makes, sent through curl to a local
# stand-in of bedrock-runtime (tests/testthat/ai-mock-server.R), the canned
# replies (ai-replies/: round 0 has a draft broken on purpose) saved, checked
# by tflspec for real, the fix text sent back, the fixed draft checked again.
# The stand-in checks nothing itself: this script recomputes each request's
# signature from what arrived on the wire.  Made-up credentials only.
#
#   Rscript tests/manual/ai-bedrock-local.R <study folder> [<log file>]
#
# The study: one with an AI kit whose T-DM request writes 14.1.1 and 14.1.2
# (tflplanner's AI sample study, create_ai_sample_study() + tfl_ai_prepare()).
a <- commandArgs(TRUE)
study <- normalizePath(a[1L], winslash = "/")
log_file <- if (length(a) >= 2L) a[2L] else ""
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1L]),
                              winslash = "/"))
say <- function(...) {
  x <- paste0(...)
  cat(x, "\n")
  if (nzchar(log_file)) cat(x, "\n", file = log_file, append = TRUE, sep = "")
}
ns <- asNamespace("tflplanner")
srv <- tempfile("bedrock-standin")
dir.create(srv)
reply <- function(f) {
  txt <- paste(readLines(file.path(here, "ai-replies", f), encoding = "UTF-8"), collapse = "\n")
  jsonlite::toJSON(list(id = "msg_local", type = "message", role = "assistant",
                        model = "global.anthropic.claude-sonnet-5-5", content = list(list(type = "text", text = txt)),
                        stop_reason = "end_turn", usage = list(input_tokens = 1200, cache_creation_input_tokens = 30000,
                                                               cache_read_input_tokens = 0, output_tokens = 2500)),
                   auto_unbox = TRUE)
}
writeLines(reply("T-DM-round0.txt"), file.path(srv, "reply-1.json"))
writeLines(reply("T-DM-round1.txt"), file.path(srv, "reply-2.json"))
port <- httpuv::randomPort()
p <- processx::process$new(file.path(R.home("bin"), "Rscript"),
                           c(file.path(here, "..", "testthat", "ai-mock-server.R"), port, srv),
                           env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)))
on.exit({
  writeLines("", file.path(srv, "stop"))
  p$wait(3000)
  p$kill()
}, add = TRUE)
while (!file.exists(file.path(srv, "up"))) Sys.sleep(0.1)

creds <- list(access_key_id = "AKIDLOCALTEST", secret_access_key = "local/SECRET/not/a/real/key",
              session_token = "LOCALSESSIONTOKENnotreal", source = "made up")
assignInNamespace(".ai_aws_credentials", function(...) creds, "tflplanner")
conn <- utils::modifyList(ns$.ai_conn_new("Bedrock (local)", "bedrock"), list(
  region = "ap-northeast-1", endpoint = sprintf("http://127.0.0.1:%d", port),
  model = "global.anthropic.claude-sonnet-5-5", effort = "high", max_rounds = 2L))
req <- ns$.ai_requests(study)
req <- req[req$request == "T-DM", ]
unlink(file.path(study, "ai", "spec", "outputs", c("14.1.1.yml", "14.1.2.yml")))
st <- ns$.ai_run_new(req, conn, study, live = TRUE)
st$build <- FALSE
t0 <- Sys.time()
while (isTRUE(st$running) && difftime(Sys.time(), t0, units = "secs") < 600) {
  st <- ns$.ai_run_step(st)
}
say("== run log")
for (x in st$log) say(x)
say("== result: ", st$reqs$status, ", rounds ", st$reqs$round, ", $", sprintf("%.3f", st$reqs$cost), " (canned usage)")
for (k in seq_len(length(list.files(srv, "^req-")))) {
  r <- jsonlite::fromJSON(file.path(srv, sprintf("req-%d.json", k)), simplifyVector = FALSE)
  body <- jsonlite::base64_dec(r$body)
  b <- jsonlite::fromJSON(rawToChar(body), simplifyVector = FALSE)
  h <- r$headers
  again <- ns$.ai_sigv4("POST", paste0(conn$endpoint, r$path), c(`content-type` = h$`content-type`, accept = h$accept),
                        body, creds, "ap-northeast-1", "bedrock",
                        as.POSIXct(h$`x-amz-date`, format = "%Y%m%dT%H%M%SZ", tz = "UTC"))
  say(sprintf("== request %d: %s %s, %d bytes", k, r$method, r$path, length(body)))
  say("  anthropic_version: ", b$anthropic_version, "; model in body: ", !is.null(b$model),
      "; thinking: ", b$thinking$type, "; effort: ", b$output_config$effort, "; max_tokens: ", b$max_tokens)
  say("  system blocks: ", length(b$system), " (cache_control: ",
      paste(vapply(b$system, function(x) x$cache_control$type %||% "-", ""), collapse = ", "), ")",
      "; messages: ", paste(vapply(b$messages, function(m) m$role, ""), collapse = " > "))
  say("  signed headers: ", sub("^.*SignedHeaders=([^,]+),.*$", "\\1", h$authorization, perl = TRUE),
      "; scope: ", sub("^.*Credential=[^/]+/([^,]+),.*$", "\\1", h$authorization, perl = TRUE),
      "; signature matches the wire: ", identical(h$authorization, again[["Authorization"]]))
}
ck <- ns$.ai_check_drafts(study)
say("== tflspec's check now: ", paste(ck$reports$output_id, ck$reports$level, collapse = "; "))
