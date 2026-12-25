# ============================================================================
#  A question of the AI explained (spec 6-6-6-5, 6-6-1-18-6): a short talk
#  with the AI about one of its questions, before it is answered
# ============================================================================
#
#  Not a job, and possible while one runs: it writes one file of its own,
#  ai/api/ask-<request>-<Q>-<hash>.yml, never a draft, ai/decisions.md or a
#  job's files.  The hash is of the question's text: a request sent again
#  writes its questions anew, and a new question of the same number has its
#  own file (the old talk stays, for its cost).  Sent: the system blocks as
#  tfl_ai_api_run() sends them (.ai_api_system(): the same bytes, so a cache
#  still warm is read), the request's file, the question and the talk so
#  far.  Nothing else is read for it: no draft, no data, no result.
#
#  Later, perhaps: the shared text cut down for this to the request's shells
#  and the parts of the SAP it names -- cheaper when the cache is cold, but
#  other bytes than the job's, so a running job's cache is then not read.

.ai_api_ask_max_tokens <- 8000L
.ai_api_ask_explain <- "Explain this question to me in more detail."

# ---- the talk's file ---------------------------------------------------------

.ai_api_ask_hash <- function(text) {
  f <- tempfile("ask")
  on.exit(unlink(f), add = TRUE)
  # (the text as an answer is bound to it: the number and the default aside)
  writeLines(enc2utf8(.ai_api_question_key(text)), f, useBytes = TRUE)
  substr(unname(tools::md5sum(f)), 1L, 8L)
}

.ai_api_ask_file <- function(study_dir, request, id, text) {
  file.path(study_dir, "ai", "api", sprintf("ask-%s-%s-%s.yml", request, id, .ai_api_ask_hash(text)))
}

# (a finding of the check has its talk in the same form, R/ai_talk.R)
.ai_api_ask_file_of <- function(study_dir, q) {
  if (isTRUE(q$finding)) .ai_talk_file(study_dir, q$id, q$text) else .ai_api_ask_file(study_dir, q$request, q$id, q$text)
}
.ai_api_ask_new <- function(q) {
  c(list(request = q$request, id = q$id, question = q$text), if (isTRUE(q$finding)) list(level = q$level), list(turns = list()))
}

.ai_api_ask_read <- function(f) {
  x <- if (file.exists(f)) tryCatch(yaml::read_yaml(f), error = function(e) NULL)
  if (is.list(x)) x
}

# Whole, then in its place: a reader never sees half a file
.ai_api_ask_write <- function(f, x) {
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(f, ".", Sys.getpid(), ".tmp")
  writeLines(enc2utf8(yaml::as.yaml(x, precision = 15L)), tmp, useBytes = TRUE)
  if (!file.rename(tmp, f)) {
    unlink(tmp)
    .ai_api_stop("The talk could not be written: ", f, ".")
  }
  invisible(f)
}

# One question by "Q2" or "<request>:Q2": its row of tfl_ai_api_questions()
.ai_api_ask_question <- function(study_dir, question) {
  if (.ai_talk_is_finding(question)) return(.ai_talk_finding(study_dir, question))
  if (!is.character(question) || length(question) != 1L || is.na(question) || !nzchar(question)) {
    .ai_api_stop("`question` is one question's id, \"Q2\" or \"<request>:Q2\" (tfl_ai_api_questions()).")
  }
  id <- trimws(sub("^.*:", "", question))
  req <- if (grepl(":", question, fixed = TRUE)) trimws(sub(":[^:]*$", "", question))
  q <- .ai_api_questions_read(study_dir)
  hit <- which(q$id %in% id & (is.null(req) | q$request %in% req))
  if (!length(hit)) .ai_api_stop("No question ", question, ": see tfl_ai_api_questions().")
  if (length(unique(q$request[hit])) > 1L) {
    .ai_api_stop("Requests ", paste(unique(q$request[hit]), collapse = ", "), " each have a question ", id,
                 ": give its request (\"<request>:", id, "\").")
  }
  q[hit[1L], , drop = FALSE]
}

# ---- what is sent ------------------------------------------------------------

# The body: the job's system blocks, the request and the question, the talk
.ai_api_ask_body <- function(study_dir, conn, q, turns, text) {
  if (isTRUE(q$finding)) return(.ai_talk_body(study_dir, conn, q, turns, text))
  reqs <- tfl_ai_requests(study_dir)
  at <- match(q$request, reqs$request)
  if (is.na(at)) .ai_api_stop("The study has no request ", q$request, " any more: its questions cannot be asked about.")
  ai <- file.path(study_dir, "ai")
  first <- paste(c(
    .ai_api_file_block(ai, file.path("requests", paste0(q$request, ".md")), must = TRUE),
    .ai_prompt_file("ask"),
    paste0("\nReply in ", .ai_language_name(.ai_api_study_ai(study_dir)$language), ".\n"),
    paste0("=== THE QUESTION (request ", q$request, ") ===\n", q$text, "\n")), collapse = "\n")
  said <- c(vapply(turns, function(x) as.character(x$text), ""), text)
  messages <- list()
  for (i in seq_along(said)) {
    messages <- .ai_api_add_user(messages, c(if (i == 1L) list(.ai_api_text(first)), list(.ai_api_text(said[i]))))
    if (i <= length(turns)) {
      messages <- c(messages, list(list(role = "assistant", content = list(.ai_api_text(turns[[i]]$reply)))))
    }
  }
  .ai_api_body(conn, .ai_api_system(study_dir, reqs$type[at]), messages, "medium", .ai_api_ask_max_tokens)
}

# What asking takes, estimated, nothing sent: the input's tokens, of them the
# shared text's.  No cost before a send (6-6-5-1).
.ai_api_ask_estimate <- function(conn, body) {
  shared <- .ai_api_tokens(vapply(body$system, function(b) b$text, ""))
  own <- .ai_api_tokens(unlist(lapply(body$messages, function(m) lapply(m$content, function(b) b$text))))
  list(tokens = shared + own, shared = shared)
}

# The person's own text: trimmed, a subject's ID in it hidden as in every
# text that goes to the AI
.ai_api_ask_text <- function(study_dir, text) {
  if (is.null(text)) return(.ai_api_ask_explain)
  if (!is.character(text) || length(text) != 1L || is.na(text) || !nzchar(trimws(text))) {
    .ai_api_stop("`text` is your question to the AI, one text; NULL asks it to explain.")
  }
  .ai_gate(study_dir)(trimws(text), quoted = FALSE)
}

# ---- asking --------------------------------------------------------------------

#' Ask the AI about one of its questions
#'
#' A question of the AI ([tfl_ai_api_questions()]) that is not clear can be
#' asked about before it is answered (spec 6-6-6-5): `tfl_ai_api_ask()`
#' sends the question back and returns the AI's explanation -- what is
#' unclear, where the shell or the SAP says what, the possible answers and
#' what each changes in the report -- and the answer it suggests.  Ask
#' again to go on with the talk.  Nothing is answered by it: no draft and
#' no line of `ai/decisions.md` is written; answer with
#' [tfl_ai_api_answer()].
#'
#' Sent are the study's shared text as [tfl_ai_api_run()] sends it, the
#' request of the question, the question and the talk so far; no draft, no
#' data and no row of a subject.  The shared text is long, so a first
#' question costs about as much as a request's first round; a further one
#' within a few minutes reads it from the provider's cache and is much
#' cheaper.  `dry_run = TRUE` estimates it and sends nothing.
#'
#' It is not a job ([tfl_ai_api_start()]) and works while one runs.  The
#' talk is kept in `ai/api/ask-<request>-<question>-<hash>.yml`, the hash
#' of the question's text: when the request is sent again and asks something
#' new under the same number, the old talk is not the new question's.
#'
#' @param study_dir The study folder.
#' @param question The question's id, `"Q2"`, or `"<request>:Q2"` where two
#'   requests have a question of that number.
#' @param text Your own question to the AI; `NULL` (default) asks it to
#'   explain in more detail.
#' @param connection The connection's name; `NULL` (default): the study's.
#' @param dry_run `TRUE`: nothing is sent, the estimate is returned.
#' @return `tfl_ai_api_ask()`: invisibly, a list: `reply` (the text),
#'   `answer` (the answer suggested, `NA` when none), `input_tokens`,
#'   `output_tokens`, `cost_usd` (`NA`: no price for the model).  With
#'   `dry_run = TRUE` a list: `tokens` (the input, estimated) and `shared`
#'   (of them the shared text's).  An error of the connection stops with its words, as
#'   [tfl_ai_api_connection_test()]'s; the talk stays as it was.
#'
#'   `tfl_ai_api_asks()`: a data frame, a row a turn of every talk:
#'   `request`, `id`, `current` (`FALSE`: of a question that is no longer
#'   asked), `at`, `text` (what you asked), `reply`, `answer`,
#'   `input_tokens`, `output_tokens`, `cost_usd`.
#' @seealso [tfl_ai_api_questions()], [tfl_ai_api_answer()].
#' @examples
#' \dontrun{
#' tfl_ai_api_ask("study", "Q2")
#' tfl_ai_api_ask("study", "Q2", "Does the SAP say anything about ties?")
#' tfl_ai_api_asks("study")
#' }
#' @export
tfl_ai_api_ask <- function(study_dir, question, text = NULL, connection = NULL, dry_run = FALSE) {
  q <- .ai_api_ask_question(study_dir, question)
  text <- .ai_api_ask_text(study_dir, text)
  conn <- if (is.null(connection)) tfl_ai_api_study_connection(study_dir) else .ai_api_connection_get(connection)
  if (.ai_api_fallbacks(conn)) conn$beta <- .ai_api_fallback_beta
  f <- .ai_api_ask_file_of(study_dir, q)
  talk <- .ai_api_ask_read(f) %||% .ai_api_ask_new(q)
  # (6-6-6-8-4: what the check said of a proposal taken goes with the next message)
  note <- if (isTRUE(q$finding)) .ai_talk_note(talk)
  base <- if (isTRUE(q$finding)) .ai_talk_drafts_md5(study_dir, q$id)
  body <- .ai_api_ask_body(study_dir, conn, q, talk$turns, paste(c(note, text), collapse = "\n\n"))
  if (isTRUE(dry_run)) return(.ai_api_ask_estimate(conn, body))
  if (identical(.ai_api_secret(conn)$where, "none")) .ai_api_fail_no_key(conn)
  res <- .ai_api_send(conn, body)$response
  u <- .ai_api_usage(res, conn$model)
  cost <- .ai_api_round_cost(res, conn$model)
  full <- .ai_api_reply_text(res)
  answer <- if (isTRUE(q$finding)) NA_character_ else .ai_api_tag(full, "answer")
  proposal <- if (isTRUE(q$finding)) .ai_talk_proposal(study_dir, q, full, base)
  reply <- trimws(gsub("(?s)<answer>.*?</answer>|<file\\s.*?</file>", "", full, perl = TRUE))
  # (refused or cut: billed all the same, so kept, and said)
  why <- as.character(res$stop_reason %||% NA_character_)
  if (identical(why, "refusal")) reply <- "(The AI refused to reply.)"
  if (identical(why, "max_tokens")) reply <- paste0(reply, "\n\n(The reply reached the length limit and is cut.)")
  if (!nzchar(reply)) reply <- "(The AI gave no text.)"
  turn <- list(at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), text = text, reply = reply,
               note = note, answer = if (!is.na(answer) && nzchar(answer)) answer, proposal = proposal,
               model = as.character(res$model %||% conn$model),
               input_tokens = sum(u[c("input", "cache_write", "cache_read")]), output_tokens = u[["output"]],
               cost_usd = if (cost$unpriced == 0L) cost$usd)
  talk$turns <- c(talk$turns, list(turn[!vapply(turn, is.null, NA)]))
  if (!is.null(note)) talk$adopted$told <- TRUE
  talk$asking <- NULL
  talk$error <- NULL
  .ai_api_ask_write(f, talk)
  invisible(list(reply = reply, answer = turn$answer %||% NA_character_, proposal = proposal$text, input_tokens = turn$input_tokens,
                 output_tokens = turn$output_tokens, cost_usd = turn$cost_usd %||% NA_real_))
}

# What asking about each question of `q` took so far: ask_tokens (input and
# output), ask_cost_usd (0: not asked; NA: a turn with no price)
.ai_api_ask_cost <- function(study_dir, q) {
  x <- lapply(seq_len(nrow(q)), function(i) {
    .ai_api_ask_read(.ai_api_ask_file(study_dir, q$request[i], q$id[i], q$text[i]))$turns
  })
  data.frame(ask_tokens = vapply(x, function(t) sum(vapply(t, function(y) y$input_tokens + y$output_tokens, 0)), 0),
             ask_cost_usd = vapply(x, function(t) sum(vapply(t, function(y) as.numeric(y$cost_usd %||% NA), 0)), 0))
}

#' @rdname tfl_ai_api_ask
#' @export
tfl_ai_api_asks <- function(study_dir) {
  fs <- sort(list.files(file.path(study_dir, "ai", "api"), "^ask-.*[.]yml$", full.names = TRUE))
  q <- .ai_api_questions_read(study_dir)
  now <- basename(vapply(seq_len(nrow(q)), function(i) {
    .ai_api_ask_file(study_dir, q$request[i], q$id[i], q$text[i])
  }, ""))
  rows <- lapply(fs, function(f) {
    x <- .ai_api_ask_read(f)
    do.call(rbind, lapply(x$turns, function(t) {
      data.frame(request = as.character(x$request), id = as.character(x$id), current = basename(f) %in% now,
                 at = as.character(t$at), text = as.character(t$text), reply = as.character(t$reply),
                 answer = as.character(t$answer %||% NA_character_), input_tokens = as.integer(t$input_tokens),
                 output_tokens = as.integer(t$output_tokens), cost_usd = as.numeric(t$cost_usd %||% NA_real_),
                 stringsAsFactors = FALSE)
    }))
  })
  out <- do.call(rbind, c(list(data.frame(request = character(), id = character(), current = logical(),
                                          at = character(), text = character(), reply = character(),
                                          answer = character(), input_tokens = integer(), output_tokens = integer(),
                                          cost_usd = numeric(), stringsAsFactors = FALSE)), rows))
  rownames(out) <- NULL
  out
}

# ---- asking from the screen: a process of its own -------------------------------

# tfl_ai_api_ask() in the background, so that the app goes on; the talk's
# file says so meanwhile (`asking`: at, text and the process), and holds the
# reply or the error after, also when the app was closed in between.  One
# question at a time in a talk.
.ai_api_ask_start <- function(study_dir, question, text = NULL, connection = NULL) {
  q <- .ai_api_ask_question(study_dir, question)
  if (!is.null(.ai_api_ask_state(study_dir, q)$asking)) .ai_api_stop("The AI is still being asked about this question.")
  text <- .ai_api_ask_text(study_dir, text)
  conn <- if (is.null(connection)) tfl_ai_api_study_connection(study_dir) else .ai_api_connection_get(connection)
  if (identical(.ai_api_secret(conn)$where, "none")) .ai_api_fail_no_key(conn)
  f <- .ai_api_ask_file_of(study_dir, q)
  dir <- sub("[.]yml$", "-run", f)
  unlink(dir, recursive = TRUE)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  saveRDS(list(study_dir = study_dir, question = if (isTRUE(q$finding)) question else paste0(q$request, ":", q$id), text = text,
               connection = conn$name,
               file = f, options = .ai_api_spawn_options(), dev = .ai_api_dev_path()), file.path(dir, "ask-in.rds"))
  talk <- .ai_api_ask_read(f) %||% .ai_api_ask_new(q)
  talk$error <- NULL
  talk$asking <- list(at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), text = text)
  .ai_api_ask_write(f, talk)
  .ai_api_ask_spawn(dir, study_dir)
  invisible(f)
}

.ai_api_ask_spawn <- function(dir, study_dir) .ai_api_spawn(dir, "ask", ".ai_api_ask_main", study_dir)

# In that process: its pid, then the reply or the error in the talk's file
.ai_api_ask_main <- function(dir) {
  inp <- readRDS(file.path(dir, "ask-in.rds"))
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  talk <- .ai_api_ask_read(inp$file)
  talk$asking$pid <- Sys.getpid()
  talk$asking$created <- .proc_created(Sys.getpid())
  .ai_api_ask_write(inp$file, talk)
  tryCatch(tfl_ai_api_ask(inp$study_dir, inp$question, inp$text, connection = inp$connection), error = function(e) {
    talk$error <- list(at = format(Sys.time(), "%Y-%m-%d %H:%M"), stage = e$stage %||% "other", text = inp$text,
                       message = .ai_gate(inp$study_dir)(tflspec::.ai_one_line(conditionMessage(e))))
    if (length(e$status) && !is.na(e$status)) talk$error$status <- e$status
    talk$asking <- NULL
    .ai_api_ask_write(inp$file, talk)
  })
  invisible()
}

# A question's talk for the screen: turns; asking (its text, NULL when no
# process asks); error (stage, message, text, status) of the last try.  A
# process that is gone with nothing written is an error of the stage "gone".
.ai_api_ask_state <- function(study_dir, q) {
  talk <- .ai_api_ask_read(.ai_api_ask_file_of(study_dir, q))
  a <- talk$asking
  # (the first minute the process may not have said its pid yet)
  alive <- !is.null(a) && if (is.null(a$pid)) {
    isTRUE(difftime(Sys.time(), as.POSIXct(a$at), units = "secs") < 60)
  } else .ai_api_job_alive(a)
  list(turns = talk$turns %||% list(), asking = if (alive) a$text,
       error = talk$error %||% if (!is.null(a) && !alive) list(at = a$at, stage = "gone", text = a$text, message = ""))
}
