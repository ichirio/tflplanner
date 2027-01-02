# ============================================================================
#  The AI API's request loop (spec 6-6-1, 6-6-4, 6-6-5, 6-6-6): each request
#  sent, its drafts written, checked, and the problems sent back
# ============================================================================
#
#  tfl_ai_api_run() sends each request of a study prepared for the agent
#  (tfl_ai_prepare()) to a connection (R/ai_api_connect.R), one request one
#  conversation:
#
#    system 1  the API preamble (inst/ai/prompts/api-preamble.md), the
#              shared files of ai/ and the study's documents (the SAP,
#              6-6-1-15) -- cached
#    system 2  the instructions of the request's kind -- cached
#    user 1    agent_prompt.md, the one-request batch line, decisions.md,
#              questions-end.md, defaults.md, progress.md and the request,
#              each after "=== FILE: <path> ===" -- made just before the
#              request is sent, so it holds what the requests before it
#              wrote
#
#  The reply's <file> blocks are written where they may go (6-6-1-10), the
#  drafts checked and built by tfl_ai_run(), and the repair it wrote sent
#  as the next user turn (6-6-1-2), up to study.yml's `ai: repair_rounds`
#  times (6-6-1-3).  A request that passes is reviewed once at the study's
#  `ai: review` depth (6-6-4-3).  Everything sent and received is logged in
#  ai/api/logs/<YYYYmmdd-HHMMSS>/ (6-6-1-8).  Every request goes through
#  .ai_api_send() / .ai_api_count() (R/ai_api_transport.R).
#
#  The check runs in a separate R process (.ai_api_check()) whose
#  environment has no secret: a draft's `!r` code runs during the build, and
#  a reply is not to be trusted with the key.  What stays open: that code
#  can still read and write files the user can, and reach the OS keyring
#  (keyring::key_get()) -- the drafts' `!r` lines are listed in each
#  round's -files.txt for a person to read before adopting them.

# The reply's length limit: the reference's default for a request that does
# not stream (larger replies risk the HTTP timeout)
.ai_api_max_tokens <- 16000L
.ai_api_fallback_beta <- "server-side-fallback-2026-07-01"
.ai_api_efforts <- c("low", "medium", "high", "xhigh", "max")

# The shared files of ai/ in system 1 (paths from ai/), the company's
# reference when the study has it
.ai_api_common_files <- c("AGENTS.md", "study_facts.md", "adam_summary.md", "general_sheets.md", "templates.md",
                          "reference/conventions.md", "reference/company_hints.yml")

# The study's documents are large from this many estimated tokens (6-6-1-15-1)
.ai_api_docs_large <- 60000L

# The files the reply may write, from ai/ (6-6-1-10)
.ai_api_writable <- c("decisions.md", "questions-end.md", "defaults.md")

# USD per million tokens (the claude-api reference's model table,
# 2026-12): input, output, cache write (5 minutes), cache read.  Cache
# writes are input x 1.25; Haiku 5.5's reads input x 0.1, and its rates
# x 5 when the prompt is over 100K tokens.
.ai_api_prices <- list(
  "claude-opus-5-5" = c(input = 4, output = 20, cache_write = 5, cache_read = 0.20),
  "claude-opus-5" = c(input = 5, output = 25, cache_write = 6.25, cache_read = 0.50),
  "claude-sonnet-5-5" = c(input = 2, output = 10, cache_write = 2.5, cache_read = 0.10),
  "claude-haiku-5-5" = c(input = 0.10, output = 0.50, cache_write = 0.125, cache_read = 0.01),
  "claude-fable-5-2" = c(input = 8, output = 40, cache_write = 10, cache_read = 0.20),
  "claude-fable-5-1" = c(input = 10, output = 50, cache_write = 12.5, cache_read = 0.25),
  # (the targets of `fallbacks: "default"`; reads input x 0.1)
  "claude-opus-4-8" = c(input = 5, output = 25, cache_write = 6.25, cache_read = 0.50),
  "claude-sonnet-5" = c(input = 2, output = 10, cache_write = 2.5, cache_read = 0.20)
)

# ---- the study's settings ------------------------------------------------------

# study.yml's `ai:`, as the file has it (no tflspec defaults)
.ai_api_study_ai <- function(study_dir) {
  f <- file.path(study_dir, "study.yml")
  y <- if (file.exists(f)) tryCatch(yaml::read_yaml(f), error = function(e) NULL)
  if (is.list(y) && is.list(y$ai)) y$ai else list()
}

# How many times a request's problems are sent back (6-6-1-3, 6-6-4-2):
# study.yml's `ai: repair_rounds`, else 2
.ai_api_repair_rounds <- function(study_dir) {
  v <- .ai_api_study_ai(study_dir)$repair_rounds
  if (is.null(v)) return(2L)
  n <- suppressWarnings(as.integer(v[1L]))
  if (is.na(n) || n < 0L) .ai_api_stop("study.yml's `ai: repair_rounds` is a whole number, 0 or more.")
  n
}

# Whether tflspec takes study.yml's `ai: connection` (its key check on a
# study.yml of that key alone)
.ai_api_takes_connection <- function() {
  d <- tempfile("ai-api-key")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  writeLines(c("study_id: X", "ai:", "  connection: x"), file.path(d, "study.yml"))
  !inherits(tryCatch(tflspec::.ai_spec_settings(d), error = function(e) e), "error")
}

# The study's connection written into study.yml (6-6-2-5): `ai: connection`,
# through study.yml's writer of the `ai:` keys (the others kept; the block
# and the inline form alike).  Only when tflspec takes the key.
.ai_api_study_connection_set <- function(study_dir, name) {
  if (is.null(name)) return(invisible(.ai_study_yml_set(study_dir, "connection", NULL)))
  .ai_api_connection_get(name)
  if (!.ai_api_takes_connection()) {
    .ai_api_stop("This tflspec does not take study.yml's `ai: connection` yet: ",
                 "give the connection to tfl_ai_api_run(connection = \"", name, "\").")
  }
  invisible(.ai_study_yml_set(study_dir, "connection", name))
}

#' Set the AI API connection a study uses
#'
#' Writes the connection's name into the study's `study.yml` as `ai:
#' connection` (spec 6-6-2-5), the file's other settings kept;
#' [tfl_ai_api_run()] then uses it when no `connection` is given.  The
#' connection must be one of yours ([tfl_ai_api_connections()]); its key is
#' not written.  `NULL` takes the study's connection out again: a send then
#' asks for one.
#'
#' @param study_dir The study folder.
#' @param name The connection's name; `NULL` for none.
#' @return The path of `study.yml`, invisibly.
#' @seealso [tfl_ai_api_study_connection()], [tfl_ai_api_connection_save()].
#' @examples
#' old <- options(tflplanner.home = tempfile("tflplanner-home"))
#' tfl_ai_api_connection_save("claude", "anthropic")
#' d <- tempfile("study")
#' dir.create(d)
#' writeLines("study_id: X", file.path(d, "study.yml"))
#' try(tfl_ai_api_study_connection_set(d, "claude"))
#' options(old)
#' @export
tfl_ai_api_study_connection_set <- function(study_dir, name) { # nolint: object_length_linter.
  if (!is.null(name) && (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name))) {
    .ai_api_stop("`name` is a connection's name (tfl_ai_api_connections()), or NULL for none.")
  }
  .ai_api_study_connection_set(study_dir, name)
}

# ---- the request's body (design section 2) ----------------------------------------

.ai_api_file_block <- function(ai_dir, rel, must = FALSE) {
  f <- file.path(ai_dir, rel)
  if (!file.exists(f)) {
    if (must) .ai_api_stop("The study has no ai/", rel, ": prepare it first (tfl_ai_prepare()).")
    return(NULL)
  }
  paste0("=== FILE: ", rel, " ===\n", sub("\n+$", "", .aitab_read_text(f)), "\n")
}

.ai_api_text <- function(text, cache = FALSE) {
  b <- list(type = "text", text = text)
  if (cache) b$cache_control <- list(type = "ephemeral")
  b
}

# The tokens of a text, estimated (6-6-5): characters / 3.5
.ai_api_tokens <- function(text) as.integer(ceiling(sum(nchar(text, type = "chars")) / 3.5))

# The documents the person gave tfl_ai_prepare() (a SAP, ...: the `docs` of
# ai/agent_inputs.yml, their text in ai/docs/), which AGENTS.md names but a
# model reached through the API cannot open (6-6-1-15): `file` (from ai/),
# `text` the block each is sent as, NA for one that cannot be sent (not
# there, or no text format), `tokens` its estimate
.ai_api_docs <- function(study_dir) {
  # (a document put over by a newer version: its text made anew)
  .ai_written_guard(study_dir, .ai_docs_refresh(study_dir), "the send")
  file <- unique(sub("^ai/", "", as.character(.ai_agent_inputs_read(study_dir)$docs)))
  text <- vapply(file, function(f) {
    if (!tolower(tools::file_ext(f)) %in% names(.ai_doc_formats())) return(NA_character_)
    .ai_api_file_block(file.path(study_dir, "ai"), f) %||% NA_character_
  }, "", USE.NAMES = FALSE)
  tokens <- vapply(text, function(x) if (is.na(x)) 0L else .ai_api_tokens(x), 0L, USE.NAMES = FALSE)
  data.frame(file = file, text = text, tokens = tokens, stringsAsFactors = FALSE)
}

# The documents as system 1 ends with them; none, or one that cannot be
# sent, is said (the model does not look for it)
.ai_api_docs_text <- function(docs) {
  no <- docs$file[is.na(docs$text)]
  c(docs$text[!is.na(docs$text)],
    if (!nrow(docs)) paste0("No document (a SAP, a data guide) was given for this study: settle what a request ",
                            "leaves unclear from the files above, as AGENTS.md says.\n"),
    if (length(no)) paste0("Not in this conversation, though AGENTS.md may name them: ", paste(no, collapse = ", "),
                           ". Where one would settle a point, take your default and list the question.\n"))
}

# What is said of the documents before sending (6-6-1-15-1): each with its
# estimated tokens (no cost, 6-6-5-1); large ones and those not sent
.ai_api_docs_say <- function(docs) {
  num <- function(n) format(n, big.mark = ",", trim = TRUE)
  ok <- !is.na(docs$text)
  message("Documents sent with every request: ", if (!any(ok)) "none (tfl_ai_prepare(docs = ) gives them)." else
    paste0(paste(sprintf("%s (about %s tokens)", docs$file[ok], num(docs$tokens[ok])), collapse = ", "), "."))
  if (any(!ok)) {
    message("Warning: not sent, the file is not there or is no text: ", paste0("ai/", docs$file[!ok], collapse = ", "),
            ". Prepare the study again with tfl_ai_prepare(docs = ).")
  }
  if (sum(docs$tokens) > .ai_api_docs_large) {
    message("Warning: the documents are large (about ", num(sum(docs$tokens)), " tokens in all), and every request is ",
            "sent them: give tfl_ai_prepare(docs = ) only the parts the reports need.")
  }
  invisible(docs)
}

# system 1 and 2: the preamble, the shared files and the documents; the
# request kind's instructions
.ai_api_system <- function(study_dir, type, docs = .ai_api_docs(study_dir)) {
  ai <- file.path(study_dir, "ai")
  # (and the STAT know-how AGENTS.md points to, 6-8-1-1: the index and its entries)
  know <- file.path("knowledge", basename(.ai_knowledge_files()))
  common <- unlist(lapply(c(.ai_api_common_files, know),
                          function(f) .ai_api_file_block(ai, f, must = f == "AGENTS.md")))
  instr <- paste0("instructions-", type, ".md")
  if (!file.exists(file.path(ai, instr))) instr <- "instructions-table.md"
  list(.ai_api_text(paste(c(.ai_prompt_file("api-preamble"), common, .ai_api_docs_text(docs)), collapse = "\n"),
                    cache = TRUE),
       .ai_api_text(.ai_api_file_block(ai, instr, must = TRUE), cache = TRUE))
}

# user 1: the first message, the batch line, the decisions, the questions
# and defaults so far, the progress and the request -- made just before the
# request is sent (what earlier requests wrote is in it)
.ai_api_user1 <- function(study_dir, request) {
  ai <- file.path(study_dir, "ai")
  paste(c(.ai_api_file_block(ai, "agent_prompt.md"),
          sprintf(paste0("This run's batch is this one request: %s. Work it as AGENTS.md's ",
                         "*A batch* says, and reply as the API notes at the start say.\n"), request),
          .ai_api_decisions_block(ai), .ai_api_file_block(ai, "questions-end.md"),
          .ai_api_file_block(ai, "defaults.md"), .ai_api_file_block(ai, "progress.md"),
          .ai_api_request_block(study_dir, request)),
        collapse = "\n")
}

# The request's file as it is sent.  Its "Decisions that may apply" were copied
# into it when it was prepared: those that ai/decisions.md (sent beside it)
# does not have any more, or has otherwise, are left out, line by line
.ai_api_request_block <- function(study_dir, request) {
  text <- .ai_api_file_block(file.path(study_dir, "ai"), file.path("requests", paste0(request, ".md")), must = TRUE)
  l <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  from <- match("## Decisions that may apply", l)
  if (is.na(from)) return(text)
  # (the part ends with the first line that is none of its own)
  rest <- l[-seq_len(from)]
  part <- from + seq_len(match(FALSE, grepl("^(- |Judge each one|These were decided|\\s*$)", rest), nomatch = length(rest) + 1L) - 1L)
  now <- .ai_decision_lines(tfl_ai_decisions_read(study_dir))
  gone <- part[grepl("^- ", l[part]) & !l[part] %in% c(now, tflspec::.ai_paths_from_ai(now))]
  paste0(paste(if (length(gone)) l[-gone] else l, collapse = "\n"), "\n")
}

# The anthropic kind's server-side fallbacks (curl/examples.md; none for
# Haiku 5.5, whose refusals stay refused: model-migration.md)
.ai_api_fallbacks <- function(conn) {
  identical(conn$kind, "anthropic") && !grepl("^claude-haiku", conn$model)
}

# The first round's body of a request: its system blocks (made once a run,
# the same bytes for every request of a kind) and user 1, made now
# (`fix`: a draft to mend, .ai_api_fix() -- its part after the request's;
# else the drafts it has already, .ai_api_again_text())
.ai_api_first <- function(study_dir, conn, system, request, effort, max_tokens, fix = NULL) {
  said <- c(list(.ai_api_text(.ai_api_user1(study_dir, request))),
            if (!is.null(fix)) list(.ai_api_text(.ai_api_fix_text(study_dir, fix))) else
              if (!is.null(again <- .ai_api_again_text(study_dir, request))) list(.ai_api_text(again)))
  .ai_api_body(conn, system, .ai_api_add_user(list(), said), effort, max_tokens)
}

.ai_api_body <- function(conn, system, messages, effort, max_tokens = .ai_api_max_tokens) {
  b <- list(model = conn$model, max_tokens = max_tokens, system = system,
            messages = messages, thinking = list(type = "adaptive"),
            output_config = list(effort = effort))
  if (.ai_api_fallbacks(conn)) b$fallbacks <- "default"
  b
}

# A user turn: the cache breakpoint on its last block, none on the earlier
# turns' (system 1, system 2 and this one: 3 of the 4)
.ai_api_add_user <- function(messages, content) {
  messages <- lapply(messages, function(m) {
    if (identical(m$role, "user")) m$content <- lapply(m$content, function(b) { b$cache_control <- NULL; b })
    m
  })
  content[[length(content)]]$cache_control <- list(type = "ephemeral")
  c(messages, list(list(role = "user", content = content)))
}

# The assistant's content as it came, thinking blocks and all; after a
# fallback, the thinking before the last fallback block is left out
# (model-migration.md, "Echoing fallback turns back")
.ai_api_assistant <- function(content) {
  types <- vapply(content, function(b) as.character(b$type %||% ""), "")
  fb <- which(types == "fallback")
  if (length(fb)) {
    drop <- seq_along(content) < max(fb) & types %in% c("thinking", "redacted_thinking", "tool_use")
    content <- content[!drop]
  }
  list(role = "assistant", content = content)
}

# ---- the reply -------------------------------------------------------------------------

.ai_api_reply_text <- function(res) {
  txt <- vapply(Filter(function(b) identical(b$type, "text"), res$content %||% list()),
                function(b) as.character(b$text %||% ""), "")
  paste(txt, collapse = "\n")
}

.ai_api_tag <- function(text, tag) {
  m <- regmatches(text, regexec(sprintf("(?s)<%s>(.*?)</%s>", tag, tag), text, perl = TRUE))[[1L]]
  if (length(m)) trimws(m[2L]) else NA_character_
}

# The <file path="..."> blocks: a data frame of path, text
.ai_api_files <- function(text) {
  m <- gregexpr("(?s)<file\\s+path\\s*=\\s*[\"']([^\"']*)[\"']\\s*>(.*?)</file>", text, perl = TRUE)
  hits <- regmatches(text, m)[[1L]]
  path <- sub("(?s)^<file\\s+path\\s*=\\s*[\"']([^\"']*)[\"'].*$", "\\1", hits, perl = TRUE)
  body <- sub("(?s)^<file[^>]*>(.*)</file>$", "\\1", hits, perl = TRUE)
  body <- sub("^[ \t]*\r?\n", "", body)
  # (a file in a code fence after all: the fence dropped)
  fenced <- grepl("^```[A-Za-z]*[ \t]*\r?\n", body) & grepl("\n```[ \t\r\n]*$", body)
  body[fenced] <- sub("\n```[ \t\r\n]*$", "\n", sub("^```[A-Za-z]*[ \t]*\r?\n", "", body[fenced]))
  data.frame(path = path, text = body, stringsAsFactors = FALSE)
}

# A path from the reply, from ai/ ("ai/" before it dropped), or NA with why
.ai_api_path <- function(p, ids) {
  q <- gsub("\\\\", "/", trimws(p))
  why <- if (!nzchar(q)) "no path" else
    if (grepl("^(/|~|[A-Za-z]:)", q)) "an absolute path" else
      if (any(strsplit(q, "/", fixed = TRUE)[[1L]] == "..")) "a path with .." else NA_character_
  if (!is.na(why)) return(c(path = NA_character_, why = why))
  q <- gsub("/+", "/", sub("^(\\./)+", "", q))
  q <- sub("^ai/", "", q)
  if (q %in% .ai_api_writable) return(c(path = q, why = NA_character_))
  if (grepl("^spec/outputs/[^/]+[.]yml$", q)) {
    id <- sub("^spec/outputs/(.*)[.]yml$", "\\1", q)
    if (id %in% ids) return(c(path = q, why = NA_character_))
    return(c(path = NA_character_, why = "not a report of this request"))
  }
  c(path = NA_character_, why = "not a file the reply may write")
}

# The reply's files written; the log lines (WROTE / REFUSED, and the `!r`
# code of the drafts written: R CODE).  decisions.md, questions-end.md
# and defaults.md are merged, never overwritten (other requests write them
# too): the lines there kept, the reply's new lines added.
.ai_api_write_files <- function(study_dir, files, ids, request = NULL, new_q = NULL) {
  out <- character()
  for (i in seq_len(nrow(files))) {
    p <- .ai_api_path(files$path[i], ids)
    if (is.na(p[["path"]])) {
      out <- c(out, sprintf("REFUSED %s: %s", files$path[i], p[["why"]]))
      next
    }
    f <- file.path(study_dir, "ai", p[["path"]])
    text <- sub("\n+$", "", files$text[i])
    if (p[["path"]] %in% .ai_api_writable) {
      n <- .ai_api_merge(study_dir, p[["path"]], text, request, new_q)
      out <- c(out, sprintf("WROTE ai/%s (merged: %d line%s added or changed)", p[["path"]], n,
                            if (n == 1L) "" else "s"))
      left <- attr(n, "left")
      if (length(left)) {
        out <- c(out, sprintf("LEFT OUT ai/%s: not in the file any more (taken back or changed since the request was sent), so not put back: %s",
                              p[["path"]], left))
      }
      next
    }
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    tflspec::.ai_write_text(text, f)
    out <- c(out, sprintf("WROTE ai/%s", p[["path"]]),
             sprintf("R CODE ai/%s:%s", p[["path"]], .ai_api_r_code(text)))
  }
  out
}

# A shared file of ai/ merged with the reply's version; the lines added or
# changed.  decisions.md, through tfl_ai_decisions_write() (the kit's line
# form): a reply's decision already there (the same scope, topic and
# decision) is left; one with the id, scope and topic of a line there but
# another decision replaces that line in its place (not a person's answer:
# that stays); any other is added with the next free id (another request
# may have used its D<n>); one on the scope and topic of a person's answer
# is left out.  A line of another form is added as it is.  The
# other files: the reply's lines not there, at the end.  A default's source
# gets the reply's `request` ("default, Q1, <request>"): every request has a Q1;
# `new_q`: its questions (.ai_api_questions_number())
.ai_api_merge <- function(study_dir, rel, text, request = NULL, new_q = NULL) {
  unlock <- .ai_decisions_lock(study_dir)
  on.exit(unlock(), add = TRUE)
  f <- file.path(study_dir, "ai", rel)
  have <- if (file.exists(f)) readLines(f, warn = FALSE, encoding = "UTF-8") else character()
  new <- strsplit(text, "\r?\n")[[1L]]
  if (!identical(rel, "decisions.md")) {
    add <- new[nzchar(trimws(new)) & !trimws(new) %in% trimws(have)]
    if (length(add) || !file.exists(f)) {
      dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
      tflspec::.ai_write_text(c(have, add), f)
    }
    return(length(add))
  }
  tmp <- file.path(tempfile("ai-api-decisions"), "study")
  dir.create(file.path(tmp, "ai"), recursive = TRUE)
  on.exit(unlink(dirname(tmp), recursive = TRUE), add = TRUE)
  tflspec::.ai_write_text(new, file.path(tmp, "ai", "decisions.md"))
  theirs <- tfl_ai_decisions_read(tmp)
  # (the request's lines so far keep their question's words: the reply numbers anew)
  if (length(request)) {
    was <- .ai_api_answers_read(study_dir)
    rec <- .ai_api_lines_tie(study_dir, request, was)
  }
  own <- "^default\\s*,\\s*(Q[0-9]+)$"
  # (its own word: a default that names no request, of a question it asks)
  said_own <- grepl(own, theirs$source) & (is.null(new_q) | sub(own, "\\1", theirs$source) %in% new_q$asked)
  own_lines <- theirs$line[said_own]
  if (length(request)) for (i in grep(own, theirs$source)) {
    id <- sub(own, "\\1", theirs$source[i])
    theirs$source[i] <- .ai_api_line_source("default", if (id %in% names(new_q$to)) new_q$to[[id]] else id, request)
  }
  ours <- tfl_ai_decisions_read(study_dir)
  key <- function(d) paste(d$scope, d$topic, d$decision, sep = "\r")
  o <- .ai_api_sources(ours$source, request)
  # (a default of the file the reply says again as its own: under which number.
  # Its own it is where it names no request -- the file it was sent does)
  if (length(request)) {
    s <- .ai_api_sources(theirs$source, request)
    for (i in which(said_own)) {
      for (k in which(key(ours) == key(theirs)[i] & o$kind %in% "default" & o$request %in% request)) {
        if (length(r <- .ai_api_line_rec(rec, ours, o, k))) rec[[ours$id[k]]] <- c(r[setdiff(names(r), "says")], list(says = s$id[i]))
      }
    }
    if (!identical(rec, was)) .ai_api_answers_write(study_dir, rec)
  }
  theirs <- theirs[!key(theirs) %in% key(ours) & !trimws(new[theirs$line]) %in% trimws(have), , drop = FALSE]
  # (a reply through the API takes defaults; an answer, a person's or a chat's
  # decision in it is of the file it was sent: one not there any more was
  # taken back or changed since.  Left out, and said in the log)
  echo <- !is.na(theirs$topic) & (.ai_api_sources(theirs$source)$kind %in% c("answer", "answered before", "replaced", "default before") |
                                    grepl("^(person|chat)\\b", theirs$source))
  left <- trimws(new[theirs$line[echo]])
  theirs <- theirs[!echo, , drop = FALSE]
  # (as is a default the person has answered since -- 6-6-6-3 --, and one on
  # the scope and topic of a person's, a chat's, or another request's decision)
  base <- sub(" -- .*$", "", ours$topic)
  since <- unlist(lapply(which(o$kind %in% c("answer", "answered before")), function(k) {
    v <- .ai_api_line_rec(.ai_api_answers_read(study_dir), ours, .ai_api_sources(ours$source), k)$default
    # (one the reply says as its own is its own question's; a line as earlier
    # versions wrote it can't be told from that)
    if (length(v)) paste(ours$scope[k], v$topic %||% base[k], v$decision, c("echo", if (!grepl(",.*,", v$source)) "own"), sep = "\r")
  }))
  held <- grepl("^(person|chat)", ours$source) | (.ai_api_sources(ours$source)$kind %in% c("answer", "answered before") &
                                                    !.ai_api_sources(ours$source)$request %in% request)
  theirs <- theirs[is.na(theirs$topic) | !(paste(key(theirs), ifelse(theirs$line %in% own_lines, "own", "echo"), sep = "\r") %in% since | paste(theirs$scope, theirs$topic) %in% paste(ours$scope, base)[held & !is.na(base)]), ,
                   drop = FALSE]
  if (!nrow(theirs)) return(structure(0L, left = left))
  kit <- !is.na(theirs$topic)
  if (any(kit)) {
    th <- theirs[kit, , drop = FALSE]
    at <- match(th$id, ours$id)
    same <- !is.na(at) & th$scope == ours$scope[at] & th$topic == ours$topic[at] &
      !grepl("^(answer|person|chat)", ours$source[at])
    same[is.na(same)] <- FALSE
    src <- th$source
    tfl_ai_decisions_write(study_dir, data.frame(id = ifelse(same, th$id, NA_character_),
                                                 scope = th$scope, topic = th$topic, decision = th$decision,
                                                 source = ifelse(is.na(src), "AI", src),
                                                 stringsAsFactors = FALSE))
    # (the defaults it wrote: of the questions it asks, which are written next)
    if (length(request)) {
      now <- tfl_ai_decisions_read(study_dir)
      s <- .ai_api_sources(now$source, request)
      line <- function(d) paste(d$id, d$scope, d$topic, d$decision, d$source, sep = "\r")
      for (k in which(s$kind %in% "default" & s$request %in% request & !line(now) %in% line(ours))) {
        rec[[now$id[k]]] <- list(request = request, id = s$id[k], new = TRUE)
      }
      .ai_api_answers_write(study_dir, rec)
    }
  }
  if (any(!kit)) {
    have <- if (file.exists(f)) readLines(f, warn = FALSE, encoding = "UTF-8") else character()
    .ai_decisions_put(c(have, new[theirs$line[!kit]]), f)
  }
  structure(nrow(theirs), left = left)
}

# The `!r` expressions of a draft, "<line>: <expression>" each (a block
# scalar's lines after it joined to it), for the log
.ai_api_r_code <- function(text) {
  lines <- strsplit(text, "\r?\n")[[1L]]
  rx <- "!r\\s+('(?:[^']|'')*'|\"(?:[^\"\\\\]|\\\\.)*\"|[^,\\]\\}\\n]+)"
  out <- character()
  for (i in grep("!r\\b", lines)) {
    hits <- trimws(regmatches(lines[i], gregexpr(rx, lines[i], perl = TRUE))[[1L]])
    for (h in hits) {
      if (grepl("^!r\\s+[|>][-+0-9]*$", h)) {
        ind <- nchar(sub("^(\\s*).*$", "\\1", lines[i]))
        j <- i + 1L
        body <- character()
        while (j <= length(lines) && (!nzchar(trimws(lines[j])) ||
                                       nchar(sub("^(\\s*).*$", "\\1", lines[j])) > ind)) {
          body <- c(body, trimws(lines[j]))
          j <- j + 1L
        }
        h <- paste(c(h, body[nzchar(body)]), collapse = " ")
      }
      out <- c(out, sprintf("%d: %s", i, h))
    }
  }
  if (length(out)) paste0(" ", out) else character()
}

# The <questions> block's entries, a list of (id, text, blocker)
.ai_api_questions <- function(block) {
  if (is.na(block) || !nzchar(block) || grepl("^\\(?none\\)?\\.?$", block, ignore.case = TRUE)) return(list())
  lines <- strsplit(block, "\n", fixed = TRUE)[[1L]]
  starts <- grepl("^\\s*(-\\s*)?Q[0-9]+\\b", lines)
  if (!any(starts)) starts[which(nzchar(trimws(lines)))[1L]] <- TRUE
  grp <- cumsum(starts)
  ents <- vapply(split(lines[grp > 0L], grp[grp > 0L]), function(x) trimws(paste(x, collapse = "\n")), "")
  lapply(unname(ents), function(e) {
    e <- sub("^-\\s*", "", e)
    id <- regmatches(e, regexpr("^Q[0-9]+", e))
    list(id = if (length(id)) id else NA_character_, text = e,
         blocker = grepl("^Q[0-9]+\\s+BLOCKER\\b", e))
  })
}

# A reply's questions (`new`) beside those the request has already (`have`):
# each number once in a request.  One asked already is left out; one whose
# number is taken by another question gets the next free one.  list(questions,
# to, asked): `to` the number each number of the reply stands for now, where
# another; `asked` the reply's own numbers
.ai_api_questions_number <- function(new, have = list()) {
  to <- character()
  keep <- list()
  for (q in new) {
    all <- c(have, keep)
    ids <- vapply(all, function(h) as.character(h$id %||% NA_character_)[1L], "")
    j <- match(.ai_api_question_key(q$text), .ai_api_question_key(vapply(all, function(h) as.character(h$text)[1L], "")))
    if (!is.na(j)) {
      if (!is.na(q$id) && !is.na(ids[j]) && !identical(q$id, ids[j])) to[[q$id]] <- ids[j]
      next
    }
    if (!is.na(q$id) && q$id %in% ids) {
      id <- paste0("Q", max(suppressWarnings(as.integer(sub("^Q", "", ids))), na.rm = TRUE) + 1L)
      to[[q$id]] <- id
      q$text <- sub("^Q[0-9]+", id, q$text)
      q$id <- id
    }
    keep <- c(keep, list(q))
  }
  list(questions = keep, to = to, asked = vapply(new, function(q) as.character(q$id)[1L], ""))
}

# The questions kept of a request, as .ai_api_questions() gives them
.ai_api_questions_of <- function(study_dir, request) {
  q <- .ai_api_questions_read(study_dir)
  q <- q[q$request == request, , drop = FALSE]
  lapply(seq_len(nrow(q)), function(i) list(id = q$id[i], text = q$text[i], blocker = q$blocker[i]))
}

# ---- tokens and cost -------------------------------------------------------------------

.ai_api_usage1 <- function(u) {
  n <- function(k) { v <- suppressWarnings(as.integer(u[[k]] %||% 0L)); if (length(v) && !is.na(v[1L])) v[1L] else 0L }
  c(input = n("input_tokens"), output = n("output_tokens"),
    cache_write = n("cache_creation_input_tokens"), cache_read = n("cache_read_input_tokens"))
}

# A reply's attempts, each its model and usage: `usage.iterations` when
# there (a fallback: every attempt, at its own model's rates; the top-level
# usage is only the attempt that answered -- model-migration.md, refusal
# fallbacks, "Billing"), else the top-level usage
.ai_api_attempts <- function(res, requested) {
  it <- res$usage$iterations
  if (is.list(it) && length(it)) {
    return(lapply(it, function(e) {
      m <- e$model %||% if (identical(e$type, "fallback_message")) res$model else requested
      list(model = as.character(m %||% requested), usage = .ai_api_usage1(e))
    }))
  }
  list(list(model = as.character(res$model %||% requested), usage = .ai_api_usage1(res$usage %||% list())))
}

.ai_api_usage <- function(res, requested = NA_character_) {
  Reduce(`+`, lapply(.ai_api_attempts(res, requested), `[[`, "usage"))
}

# A round's cost in USD: list(usd, unpriced) -- usd the attempts with a
# price, unpriced the number without one
.ai_api_round_cost <- function(res, requested) {
  cs <- vapply(.ai_api_attempts(res, requested), function(a) .ai_api_cost(a$model, a$usage), 0)
  list(usd = sum(cs, na.rm = TRUE), unpriced = sum(is.na(cs)))
}

# An attempt's cost in USD, NA for a model with no price (Bedrock's
# `anthropic.`, `us.anthropic.`, `global.anthropic.` taken off first)
.ai_api_cost <- function(model, u) {
  m <- sub("^([a-z]+[.])+", "", sub("^.*/", "", as.character(model %||% "")))
  hit <- names(.ai_api_prices)[startsWith(m, names(.ai_api_prices))]
  if (!length(hit)) return(NA_real_)
  p <- .ai_api_prices[[hit[which.max(nchar(hit))]]]
  # (Haiku 5.5: the long-prompt rates over 100K tokens)
  if (startsWith(m, "claude-haiku-5-5") && sum(u[c("input", "cache_write", "cache_read")]) > 100000) p <- p * 5
  sum(u[names(p)] * p) / 1e6
}

# A cost to show: "$0.0123"; with rounds that had no price, "at least
# $0.0123; some rounds unpriced"
.ai_api_usd <- function(x, unpriced = 0L) {
  if (is.na(x)) return("cost unknown (no price for the model)")
  if (unpriced > 0L) sprintf("at least $%.4f; some rounds unpriced", x) else sprintf("$%.4f", x)
}

# The estimated input tokens of the first round of each body (6-6-5,
# 6-6-5-1: no cost): characters / 3.5, nothing sent; with `count` (the
# user's count_tokens = TRUE), the anthropic kind's count_tokens endpoint,
# which is sent the bodies (free)
.ai_api_estimate <- function(conn, bodies, count = FALSE, study_dir = NULL) {
  chars <- function(b) nchar(paste(c(vapply(b$system, function(x) x$text, ""),
                                     unlist(lapply(b$messages, function(m) lapply(m$content, function(x) x$text)))),
                                   collapse = ""), type = "chars")
  n <- NULL
  why <- ""
  if (count) {
    if (identical(conn$kind, "anthropic")) {
      n <- tryCatch(vapply(bodies, function(b) .ai_api_count(conn, b, study_dir), 0L), error = function(e) NULL)
      if (is.null(n)) why <- "; count_tokens could not be reached"
    } else {
      why <- "; count_tokens is the anthropic kind's only"
    }
  }
  how <- if (is.null(n)) paste0("an estimate: characters / 3.5, nothing sent", why) else
    "count_tokens: the bodies were sent to the API's count_tokens endpoint"
  if (is.null(n)) n <- vapply(bodies, function(b) as.integer(ceiling(chars(b) / 3.5)), 0L)
  message(sprintf("Input to send, first round of %d request%s: %s tokens (%s); the repairs add more.",
                  length(bodies), if (length(bodies) == 1L) "" else "s",
                  format(sum(n), big.mark = ","), how))
  sp <- .ai_api_estimate_split(bodies)
  message(.ai_api_split_text(sp))
  invisible(c(list(tokens = n, how = how, counted = !startsWith(how, "an estimate")), sp))
}

# The first rounds' input split (#1184): the system blocks every request of
# a kind shares -- cached, so sent once and then read at the cache price --
# and each request's own (characters / 3.5).  `shared` the shared blocks'
# tokens once, `shared_reads` the tokens read back from the cache, `own`
# the requests' (one a body).  No cost (6-6-5-1).
.ai_api_estimate_split <- function(bodies) {
  tok <- function(x) as.integer(ceiling(nchar(x, type = "chars") / 3.5))
  sys <- unlist(lapply(bodies, function(b) vapply(b$system, function(x) x$text %||% "", "")))
  u <- unique(sys)
  k <- tabulate(match(sys, u), length(u))
  own <- vapply(bodies, function(b) {
    tok(paste(unlist(lapply(b$messages, function(m) lapply(m$content, function(x) x$text))), collapse = ""))
  }, 0L)
  shared <- sum(tok(u))
  reads <- sum(tok(u) * pmax(k - 1L, 0L))
  list(shared = shared, shared_reads = reads, own = own)
}

.ai_api_split_text <- function(sp) {
  num <- function(x) format(x, big.mark = ",", trim = TRUE)
  n <- length(sp$own)
  sprintf(paste0("Of it: the system blocks the requests share, about %s tokens, are sent once and then ",
                 "read from the cache at the cache price (about %s tokens read); the requests' own ",
                 "are about %s tokens (%s a request on average)."),
          num(sp$shared), num(sp$shared_reads), num(sum(sp$own)),
          num(if (n) round(sum(sp$own) / n) else 0L))
}

# The first round's bodies of the requests `q` (rows of tfl_ai_requests()),
# their system blocks in the attribute "systems"
.ai_api_first_bodies <- function(study_dir, conn, q, effort, max_tokens, docs = .ai_api_docs(study_dir), fix = NULL) {
  systems <- lapply(seq_len(nrow(q)), function(i) .ai_api_system(study_dir, q$type[i], docs))
  first <- lapply(seq_len(nrow(q)), function(i) {
    .ai_api_first(study_dir, conn, systems[[i]], q$request[i], effort, max_tokens, fix)
  })
  structure(first, systems = systems)
}

# ---- the check ---------------------------------------------------------------------------

# The environment of the check's R process: this one's, without the
# secrets (ANTHROPIC_*, AWS_*, CLAUDE_*, *_API_KEY, *_TOKEN, *_SECRET*, the
# keyring's variables), its library paths this R's
.ai_api_child_env <- function(env = Sys.getenv()) {
  nm <- names(env)
  drop <- grepl("^(ANTHROPIC_|AWS_|CLAUDE_)", nm, ignore.case = TRUE) |
    grepl("(_API_KEY|_TOKEN)$", nm, ignore.case = TRUE) | grepl("_SECRET", nm, ignore.case = TRUE) |
    grepl("KEYRING", nm, ignore.case = TRUE)
  env <- env[!drop]
  # (the libraries as a site profile cannot take them away: the variables .child_r_env() sets, this tflplanner's
  # library first.  None of them can hold a key: paths and "false")
  v <- .child_r_env(unique(c(.ai_api_own_lib(), .libPaths())))[-1L]
  env[names(v)] <- v
  env
}

# The library this tflplanner came from (NULL for a load_all() source folder)
.ai_api_own_lib <- function() {
  if (!is.null(.ai_api_dev_path())) return(NULL)
  path <- tryCatch(getNamespaceInfo("tflplanner", "path"), error = function(e) NULL)
  if (is.null(path)) NULL else dirname(path)
}

# The source folder of a tflplanner loaded with load_all(), else NULL
.ai_api_dev_path <- function() {
  ns <- asNamespace("tflplanner")
  if (!exists(".__DEVTOOLS__", envir = ns, inherits = FALSE)) return(NULL)
  tryCatch(getNamespaceInfo("tflplanner", "path"), error = function(e) NULL)
}

# What a check's error begins with when its R process broke off (the
# screen has words for it: .ai_api_job_why())
.ai_api_check_broke <- "the check's R process stopped:"

# What the check's R process said last (at most `n` lines, no subject in
# them) and the step it was in (.ai_step_said()), for one that broke off
.ai_api_check_last <- function(stdout, study_dir, n = 20L) {
  lines <- strsplit(paste(stdout, collapse = "\n"), "\r?\n")[[1L]]
  lines <- lines[nzchar(trimws(lines))]
  step <- utils::tail(lines[startsWith(lines, .ai_step_mark)], 1L)
  list(step = if (length(step)) substring(step, nchar(.ai_step_mark) + 1L) else NA_character_,
       lines = .ai_gate(study_dir)(utils::tail(lines, n)))
}

# tfl_ai_run() of one request, in a separate R process with no secret in
# its environment (a draft's `!r` code runs in the build: it must not see
# the key).  It reads neither .Rprofile nor .Renviron (a key may be set
# there).  list(res = tfl_ai_run()'s value or the error, warnings), the
# same as when it ran here.  Left open: the child can still read and write
# the user's files and reach the OS keyring.
# (`only`: the one report to build, a draft being mended)
.ai_api_check <- function(study_dir, request, only = NULL) {
  tmp <- tempfile("ai-api-check")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  opts <- options()
  opts <- opts[startsWith(names(opts), "tflplanner.") & !vapply(opts, is.function, NA)]
  # (6-2-7-4: the send made the instruction files before it began; the
  # check's run does not make them again)
  opts$tflplanner.ai_kit_keep <- TRUE
  opts$tflplanner.ai_only <- only
  opts$tflplanner.ai_steps <- TRUE
  inp <- list(study_dir = normalizePath(study_dir, winslash = "/"), request = request, options = opts,
              dev = .ai_api_dev_path(), out = file.path(tmp, "out.rds"))
  saveRDS(inp, file.path(tmp, "in.rds"))
  script <- c(
    .error_marker_line(),
    "inp <- readRDS(commandArgs(TRUE)[1L])",
    "options(inp$options)",
    "if (!is.null(inp$dev)) {",
    "  suppressMessages(pkgload::load_all(inp$dev, quiet = TRUE, helpers = FALSE, export_all = FALSE))",
    "} else loadNamespace(\"tflplanner\")",
    "warns <- character()",
    "res <- tryCatch(withCallingHandlers(",
    "  suppressMessages(tflplanner::tfl_ai_run(inp$study_dir, requests = inp$request)),",
    "  warning = function(w) {",
    "    warns <<- c(warns, conditionMessage(w))",
    "    invokeRestart(\"muffleWarning\")",
    "  }), error = function(e) structure(class = class(e), list(message = conditionMessage(e), call = NULL)))",
    "saveRDS(list(res = res, warnings = unique(warns)), inp$out)")
  writeLines(script, file.path(tmp, "check.R"))
  run <- processx::run(file.path(R.home("bin"), "Rscript"),
                       c("--no-init-file", "--no-environ", file.path(tmp, "check.R"), file.path(tmp, "in.rds")),
                       wd = study_dir, env = .ai_api_child_env(), error_on_status = FALSE,
                       stderr_to_stdout = TRUE)
  if (file.exists(inp$out)) {
    got <- tryCatch(readRDS(inp$out), error = function(e) NULL)
    if (is.list(got) && "res" %in% names(got)) {
      # (what the check's R said goes into the repair sent and the logs
      # under ai/: no subject, 6-6-4-3-2)
      gate <- .ai_gate(study_dir)
      if (inherits(got$res, "error")) got$res$message <- gate(conditionMessage(got$res))
      got$warnings <- gate(got$warnings)
      return(got)
    }
  }
  why <- .first_error(run$stdout)
  why <- if (is.na(why)) paste0("exit status ", run$status) else .ai_gate(study_dir)(why)
  last <- .ai_api_check_last(run$stdout, study_dir)
  if (!is.na(last$step)) why <- sprintf("%s (in the step: %s)", why, last$step)
  list(last = last$lines, res = structure(class = c("tflplanner_ai_api_check_crash", "error", "condition"),
                       list(message = paste(.ai_api_check_broke, why), call = NULL)),
       warnings = character())
}

# A check's verdict for a request: "ok", "warning" (built, warnings only),
# "problem", "no_package", "blocked" (the rest ok, the reports the questions
# block not written), with the request's rows
# A report id named in a text as a whole id (T-14-1-10 does not name
# T-14-1-1)
.ai_api_names_id <- function(id, text) {
  re <- paste0("(?<![A-Za-z0-9.-])", gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", id),
               "(?![A-Za-z0-9-]|[.][A-Za-z0-9])")
  any(grepl(re, text, perl = TRUE))
}

# A build problem that a reply cannot fix: on this PC (a package missing,
# the study unreadable, a file locked or not writable); NA when none
.ai_api_pc_problem <- function(problems) {
  p <- problems[!is.na(problems)]
  hit <- p[!is.na(.ai_missing_package(p)) |
             grepl(paste0("Permission denied|being used by another process|locked|cannot open (the )?file|",
                          "could not be read|cannot create|not writable"), p, ignore.case = TRUE)]
  if (length(hit)) hit[1L] else NA_character_
}

# The check stopped: a reply can fix it only when its drafts do not read
# as YAML; otherwise the reason (the study unreadable, the check's R
# crashed), NA when the drafts are at fault
.ai_api_check_stop <- function(study_dir, ids, chk) {
  f <- file.path(study_dir, "ai", "spec", "outputs", paste0(ids, ".yml"))
  f <- f[file.exists(f)]
  bad <- vapply(f, function(x) inherits(tryCatch(suppressWarnings(yaml::read_yaml(x)), error = function(e) e),
                                        "error"), NA)
  if (any(bad)) return(NA_character_)
  paste("the check stopped:", tflspec::.ai_one_line(conditionMessage(chk$res)))
}

.ai_api_verdict <- function(chk, request, questions, study_dir = NULL, ids = character(), only = NULL) {
  if (inherits(chk$res, "error")) {
    why <- if (!is.null(study_dir)) .ai_api_check_stop(study_dir, ids, chk) else NA_character_
    if (!is.na(why)) return(list(kind = "pc", rows = NULL, why = why))
    return(list(kind = "problem", rows = NULL))
  }
  r <- chk$res$reports
  rows <- r[r$request == request & (is.null(only) | r$output_id %in% only), , drop = FALSE]
  bq <- vapply(Filter(function(q) isTRUE(q$blocker), questions), function(q) q$text, "")
  blocked <- rows$output_id[rows$status == "no answer" &
                              vapply(rows$output_id, function(id) .ai_api_names_id(id, bq), NA)]
  rest <- rows[!rows$output_id %in% blocked, , drop = FALSE]
  built <- !is.na(rest$built) & is.na(rest$rtf_problem)
  nk <- chk$res$next_kind[[request]] %||% NA_character_
  kind <- if (identical(nk, "no_package")) "no_package" else
    if (all(rest$status == "ok") && all(built)) "ok" else
      if (all(rest$status %in% c("ok", "warning")) && all(built)) "warning" else "problem"
  if (identical(kind, "ok") && length(blocked)) kind <- "blocked"
  pc <- if (kind == "problem") .ai_api_pc_problem(rest$rtf_problem) else NA_character_
  if (!is.na(pc)) {
    return(list(kind = "pc", rows = rows, blocked = blocked,
                why = paste("the build failed on this PC (not the drafts):", tflspec::.ai_one_line(pc))))
  }
  list(kind = kind, rows = rows, blocked = blocked)
}

# Warnings that ask for a repair round (6-4-3-4): the collect's own and the
# data checks' (tfl_ai_run()'s `repair_warn`), not the SPEC check's other
# warnings, which are only said.  A run of an older tflplanner: all
.ai_api_warn_repair <- function(rows) {
  is.null(rows$repair_warn) || any(rows$repair_warn %in% TRUE & rows$status %in% "warning")
}

# The repair to send: tflplanner's repair files for the request, else
# what the check said (an unreadable draft: design 4.6)
.ai_api_repair <- function(study_dir, request, chk, v, round) {
  ai <- file.path(study_dir, "ai")
  head <- sprintf(paste0("The program checked and built your drafts for request %s (round %d). ",
                         "Problems are left: deal with them as the repair below says, and return ",
                         "each changed draft whole, in <file> blocks, as the API notes say.\n"),
                  request, round)
  if (inherits(chk$res, "error")) {
    return(paste0(head, "\nThe check could not read the drafts: ",
                  tflspec::.ai_one_line(conditionMessage(chk$res)), "\n"))
  }
  rows <- v$rows
  # (the SPEC checks with the data, run.R's, 6-4-3-4: <request>-check.md)
  files <- c(if (any(rows$status %in% c("error", "warning"))) file.path("repairs", paste0(request, ".md")),
             if (any(rows$status %in% c("error", "warning"))) file.path("repairs", paste0(request, "-check.md")),
             if (any(!is.na(rows$rtf_problem))) file.path("repairs", paste0(request, "-build.md")))
  blocks <- unlist(lapply(files, function(f) .ai_api_file_block(ai, f)))
  said <- rows[rows$status %in% c("error", "warning") & !is.na(rows$first), , drop = FALSE]
  if (!length(blocks) && nrow(said)) {
    blocks <- paste0(sprintf("- %s (%s): %s", said$output_id, said$status,
                             .ai_values_said(said$first, study_dir)), collapse = "\n")
  }
  none <- rows$output_id[rows$status == "no answer" & !rows$output_id %in% v$blocked]
  paste(c(head, blocks,
          if (length(none)) sprintf(paste0("No draft came back for %s: return each whole, in ",
                                           "<file path=\"spec/outputs/<id>.yml\"> blocks, or say in ",
                                           "<questions> why it cannot be written (a BLOCKER)."),
                                    paste(none, collapse = ", "))), collapse = "\n")
}

# The review of a request that passed (6-6-4-3): what R made, as deep as
# study.yml's `ai: review` says for each report's kind; NULL when there is
# nothing to review
.ai_api_review <- function(study_dir, request, rows) {
  levels <- tryCatch(tflspec::.ai_spec_settings(study_dir)$review, error = function(e) NULL)
  if (is.null(levels)) return(NULL)
  ai <- file.path(study_dir, "ai")
  out_dir <- .ai_api_out_dir(study_dir)
  blocks <- list()
  for (i in seq_len(nrow(rows))) {
    id <- rows$output_id[i]
    lv <- levels[[rows$type[i]]] %||% NA
    if (is.na(lv) || lv < 1L) next
    base <- if (!is.na(rows$rtf[i])) file.path(study_dir, sub("[.]rtf$", "", rows$rtf[i])) else
      file.path(out_dir, id)
    for (f in c(paste0(base, ".R"), if (lv >= 2L) paste0(base, "-facts.txt"))) {
      if (!file.exists(f)) next
      blocks[[length(blocks) + 1L]] <- .ai_api_text(paste0(
        "=== FILE: ", .ai_from_study(ai, f), " ===\n", sub("\n+$", "", .aitab_read_text(f)), "\n"))
    }
    png <- if (!is.na(rows$png[i])) file.path(study_dir, rows$png[i]) else NA_character_
    # (only a picture of summary values, 6-6-4-3-2; with no facts to say so:
    # none)
    if (lv >= 3L && identical(rows$type[i], "figure") && !is.na(png) && file.exists(png) &&
        .ai_picture_goes(png)) {
      blocks[[length(blocks) + 1L]] <- .ai_api_text(sprintf("The picture of %s:", id))
      blocks[[length(blocks) + 1L]] <- list(type = "image", source = list(
        type = "base64", media_type = "image/png",
        # (one line: base64_enc() breaks lines, which the API refuses)
        data = gsub("[\r\n]", "", jsonlite::base64_enc(readBin(png, "raw", file.info(png)$size)))))
    }
  }
  if (!length(blocks)) return(NULL)
  c(list(.ai_api_text(paste0(
    sprintf("Your drafts for request %s passed the check and were built. Review them ", request),
    "against the shell as AGENTS.md's *Build and check* says, at the study's levels:\n",
    .ai_review_text(levels), "\n\nWhat R made follows. Return a fixed draft only where ",
    "something differs; when nothing does, return no <file>.\n"))), blocks)
}

# A figure's picture goes only when its facts are there and do not say it
# is not sent (.ai_fig_summary_only(), .ai_fig_facts_write())
.ai_picture_goes <- function(png) {
  f <- sub("[.]png$", "-facts.txt", png)
  file.exists(f) && !.ai_no_picture %in% readLines(f, warn = FALSE, encoding = "UTF-8")
}

# Where tfl_ai_run() puts the reports it built (their program and facts)
.ai_api_out_dir <- function(study_dir) {
  st <- tryCatch(yaml::read_yaml(file.path(study_dir, "study.yml")), error = function(e) NULL)
  out <- (if (is.list(st)) st$settings$output_path) %||% tflspec::tfl_study_layout()[["tfl"]]
  if (!is.null(.ai_area(study_dir))) file.path(study_dir, "ai", out) else file.path(study_dir, out)
}

# ---- the logs ------------------------------------------------------------------------------

.ai_api_log_dir <- function(study_dir) {
  base <- file.path(study_dir, "ai", "api", "logs", format(Sys.time(), "%Y%m%d-%H%M%S"))
  d <- base
  k <- 1L
  while (dir.exists(d)) {
    k <- k + 1L
    d <- paste0(base, "-", k)
  }
  dir.create(d, recursive = TRUE)
  d
}

.ai_api_json_write <- function(x, f) {
  writeLines(enc2utf8(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", pretty = TRUE,
                                                      digits = NA))), f, useBytes = TRUE)
}

.ai_api_versions <- function(log, conn, effort, rounds, max_tokens = .ai_api_max_tokens) {
  v <- function(p) tryCatch(format(utils::packageVersion(p)), error = function(e) "-")
  writeLines(c(sprintf("date: %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
               sprintf("connection: %s (%s)", conn$name, conn$kind),
               sprintf("model: %s", conn$model), sprintf("effort: %s", effort),
               sprintf("max_tokens: %d", as.integer(max_tokens)),
               sprintf("fallbacks: %s", if (.ai_api_fallbacks(conn)) "default" else "none"),
               sprintf("repair_rounds: %d", rounds),
               sprintf("tflplanner: %s", v("tflplanner")), sprintf("tflspec: %s", v("tflspec")),
               sprintf("rtfreporter: %s", v("rtfreporter")),
               sprintf("R: %s", R.version$version.string)), file.path(log, "versions.txt"))
}

# `sent`: the answers the request was sent with (.ai_api_answers_sent())
# `add`: the questions there stay, these are added (a draft mended, 6-6-1-2-2)
.ai_api_questions_write <- function(study_dir, log, request, questions, sent = NULL, add = FALSE) {
  x <- list(request = request, questions = questions)
  yaml::write_yaml(x, file.path(log, paste0("questions-", request, ".yml")))
  d <- file.path(study_dir, "ai", "api")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  # (6-6-6-4-2: the answers given to this request follow their questions,
  # at the moment the new ones are written -- a send that stops before a
  # reply leaves questions and answers as they were)
  unlock <- .ai_decisions_lock(study_dir)
  on.exit(unlock(), add = TRUE)
  x$questions <- if (add) .ai_api_questions_add(study_dir, request, questions) else
    c(questions, .ai_api_questions_late(study_dir, request, questions, sent))
  .ai_api_answers_rebind(study_dir, request, x$questions)
  yaml::write_yaml(x, file.path(d, paste0("questions-", request, ".yml")))
}

.ai_api_check_log <- function(f, chk, v, sent_next, note = NULL) {
  rows <- v$rows
  lines <- if (inherits(chk$res, "error")) {
    c("The check stopped:", tflspec::.ai_one_line(conditionMessage(chk$res)))
  } else {
    cell <- function(x) ifelse(is.na(x), "", gsub("|", "/", x, fixed = TRUE))
    c("| report | status | built | first problem |", "|---|---|---|---|",
      sprintf("| %s | %s | %s | %s |", rows$output_id, rows$status, cell(rows$built),
              cell(ifelse(is.na(rows$rtf_problem), rows$first, rows$rtf_problem))))
  }
  writeLines(enc2utf8(c(sprintf("# Check: %s", v$kind), "", lines, if (!is.null(v$why)) c("", v$why),
                        if (!is.null(note)) c("", note),
                        if (length(chk$last)) c("", "## What the check's R said last", "", paste0("    ", chk$last)),
                        if (length(chk$warnings)) c("", "## Warnings", "", paste("-", chk$warnings)),
                        if (!is.null(sent_next)) c("", "## Sent next", "", sent_next))), f, useBytes = TRUE)
}

# ---- the run --------------------------------------------------------------------------------

#' Send a study's AI requests through the API, check and repair them
#'
#' Sends each request that [tfl_ai_prepare()] wrote to Claude through an AI
#' API connection ([tfl_ai_api_connection_save()]), writes the drafts that
#' come back, checks and builds them with [tfl_ai_run()], and sends the
#' problems back in the same conversation until the request passes or the
#' study's limit is reached (spec 6-6-1).  Nothing else is needed from you
#' but to answer the questions and adopt the drafts.
#'
#' Each request is one conversation.  Its first message holds the API notes
#' (the package's `ai/prompts/api-preamble.md`) and the shared files of
#' `ai/` (`AGENTS.md`, `study_facts.md`, `adam_summary.md`, `general_sheets.md`, `templates.md`)
#' with the documents [tfl_ai_prepare()] was given (`docs`: the SAP, as
#' text) -- cached --, the instructions of its kind -- cached --, then
#' `agent_prompt.md`, `decisions.md`, `questions-end.md`, `defaults.md`,
#' `progress.md` and the request, read just before the request is sent (so
#' it has what the requests before it decided).  The model is asked to take
#' its default where it would ask, and to list the questions (spec 6-6-6).
#'
#' * Only `ai/spec/outputs/<id>.yml` (the request's reports),
#'   `ai/decisions.md`, `ai/questions-end.md` and `ai/defaults.md` are
#'   written from a reply; any other path is not, and the log says
#'   `REFUSED` (6-6-1-10).  The last three are merged, never overwritten:
#'   their lines are kept and the reply's new lines added (a new decision
#'   with the next free `D<n>`).
#' * The check and build run in a separate R process whose environment has
#'   no key or token: a draft's `!r` code runs there.  That code can still
#'   read and write your files and reach the OS keyring, so each `!r`
#'   expression a reply wrote is listed in the round's `-files.txt` (`R
#'   CODE`): read them before adopting the drafts.
#' * A request whose drafts have errors or warnings, or could not be built,
#'   gets the repair [tfl_ai_run()] wrote, up to study.yml's `ai:
#'   repair_rounds` times (default 2); still not right, it "could not be
#'   fixed" (6-6-1-3, 6-6-1-4).  A failure the model cannot fix (a missing
#'   package, an unreadable study, a locked file) stops the request instead.
#'   Call again with `requests =` to send it anew (6-6-1-5).  A request that
#'   passes is reviewed once, at study.yml's `ai: review` depth (its
#'   program, its facts, a figure's picture), within the same limit
#'   (6-6-4-3); when no round is left the reason says "review not done".
#' * A refusal, a reply cut at the length limit, an API error after the
#'   retries, a time-out (the reply may have been made and billed) or any
#'   other error stops that request only; the next one is sent (6-6-1-11,
#'   6-6-1-13).
#' * Before sending it shows the documents sent, each with its estimated
#'   tokens, with a warning when they are large (6-6-1-15-1), and the input
#'   tokens of the first round (no cost);
#'   after each round the cost so far, and at the end the total (6-6-5).
#'   There is no cost limit.  A round of a model with no price adds
#'   nothing, and the total says "at least".
#' * Everything is logged in `ai/api/logs/<YYYYmmdd-HHMMSS>/` (6-6-1-8):
#'   each round's `<request>-round<n>-request.json` (the body sent: no
#'   header, no key), `-reply.json`, `-reply.txt`, `-files.txt` (what was
#'   written or refused, and the drafts' `!r` code) and `-check.md`;
#'   `questions-<request>.yml` (also kept as
#'   `ai/api/questions-<request>.yml`); `run.csv` (a row a round, written
#'   when the reply comes, its check filled in after: tokens and cost);
#'   `versions.txt`.
#' * Ctrl-C stops the run; the logs written stay (6-6-1-7).
#' * When the study's instruction files were made by another tflplanner or
#'   tflspec than the installed one, they are made again before sending, as
#'   [tfl_ai_refresh_agents()] does (the old ones in `ai/.backup/<stamp>/`),
#'   and one line says so (in [tfl_ai_api_start()]'s job: its start made
#'   them).
#'
#' @param study_dir The study folder, prepared with [tfl_ai_prepare()].
#' @param requests The requests to send (`"ae-1"`); `NULL`: all of them.
#' @param connection The connection's name; `NULL`: study.yml's `ai:
#'   connection` ([tfl_ai_api_study_connection()]).
#' @param dry_run `TRUE` to send nothing: the first round's bodies are
#'   written to the log folder and the tokens estimated from the characters
#'   (6-6-1-12).
#' @param effort The model's effort, `"low"`, `"medium"` (`NULL`),
#'   `"high"`, `"xhigh"` or `"max"`.
#' @param count_tokens `TRUE` to count the first round's input tokens with
#'   the Anthropic API's count_tokens endpoint (free, but it is sent the
#'   whole prompt), in a dry run too; `FALSE` (the default) estimates them
#'   from the characters and sends nothing for it.
#' @param max_tokens The reply's length limit (the request does not stream:
#'   a larger limit risks the time-out).
#' @param unread_ok The names of datasets of the study that cannot be read
#'   now and that the send goes without: the subjects' IDs in them are not
#'   looked for in what is sent.  With another unreadable dataset, or none
#'   readable, nothing is sent.  `"(no data)"`: the study's data give no
#'   subject's ID yet, and the send goes all the same.
#' @return A `tfl_ai_api_run` data frame, a row a request: `request`,
#'   `rounds` (the messages sent), `status` (`"ok"`, `"warning"` -- built,
#'   warnings left after the repairs --, `"could_not_fix"`, `"stopped"`,
#'   `"dry_run"`), `reason`, `n_questions`, `input_tokens` (all input,
#'   cached or not; a dry run's: the estimate), `output_tokens`,
#'   `cost_usd` (of the rounds with a price); the log folder in the
#'   attribute `log_dir`.
#' @seealso [tfl_ai_api_connection_test()], [tfl_ai_run()], [tfl_ai_adopt()].
#' @examples
#' \dontrun{
#' # sends the requests (with your key; it costs)
#' tfl_ai_api_connection_save("claude", "anthropic", model = "claude-sonnet-5-5")
#' tfl_ai_api_run("study", connection = "claude", dry_run = TRUE)
#' res <- tfl_ai_api_run("study", connection = "claude")
#' res
#' }
#' @export
tfl_ai_api_run <- function(study_dir, requests = NULL, connection = NULL, dry_run = FALSE,
                           effort = NULL, count_tokens = FALSE, max_tokens = 16000L, unread_ok = NULL) {
  old <- .ai_unread_agreed(unread_ok)
  on.exit(options(old), add = TRUE)
  effort <- effort %||% "medium"
  if (!is.character(effort) || length(effort) != 1L || !effort %in% .ai_api_efforts) {
    .ai_api_stop("`effort` is one of ", paste0("\"", .ai_api_efforts, "\"", collapse = ", "), ".")
  }
  mt <- suppressWarnings(as.integer(max_tokens))
  if (length(max_tokens) != 1L || length(mt) != 1L || is.na(mt) || mt < 1L || mt != max_tokens) {
    .ai_api_stop("`max_tokens` is a whole number, 1 or more.")
  }
  # 6-6-4-3-1: what is sent, said once before anything else
  message(.ai_sends_api)
  # 6-2-7-4: instruction files of another version made again before the
  # send; in the job of tfl_ai_api_start() only said (the start made them
  # in the calling session: never in the job)
  if (is.null(getOption("tflplanner.ai_api_job"))) {
    # (the drafts of a send that was cut off, first)
    .ai_api_passed_back(study_dir)
    .ai_kit_remake(study_dir)
    .ai_summary_renew(study_dir, "tfl_ai_api_run()", .ai_api_stop, look = !isTRUE(dry_run))
  } else {
    kit <- .ai_kit_note(study_dir)
    if (length(kit)) message(kit)
  }
  conn <- if (is.null(connection)) tfl_ai_api_study_connection(study_dir) else .ai_api_connection_get(connection)
  if (.ai_api_fallbacks(conn)) conn$beta <- .ai_api_fallback_beta
  key <- .ai_api_secret(conn)$where
  if (!isTRUE(dry_run) && identical(key, "none")) .ai_api_fail_no_key(conn)
  all_req <- tfl_ai_requests(study_dir)
  if (!nrow(all_req)) .ai_api_stop("The study has no AI requests: prepare it first (tfl_ai_prepare()).")
  if (is.null(requests)) requests <- all_req$request
  bad <- setdiff(requests, all_req$request)
  if (length(bad)) {
    .ai_api_stop("No request ", paste(sQuote(bad, FALSE), collapse = ", "), "; the requests are ",
                 paste(all_req$request, collapse = ", "), ".")
  }
  rounds <- .ai_api_repair_rounds(study_dir)
  # a send that goes on by itself (tfl_ai_api_start(), ai_api_job.R): its
  # log folder made before, told of each request
  job <- getOption("tflplanner.ai_api_job")
  log <- job$log_dir %||% .ai_api_log_dir(study_dir)
  .ai_api_versions(log, conn, effort, rounds, mt)
  q <- all_req[match(requests, all_req$request), , drop = FALSE]
  # the system blocks once (the same bytes for every request: the cache);
  # each request's user 1 again just before it is sent
  docs <- .ai_api_docs(study_dir)
  # (a draft to mend, 6-6-1-2-2: only from tfl_ai_api_start(fix = ))
  first <- .ai_api_first_bodies(study_dir, conn, q, effort, mt, docs, job$fix)
  systems <- attr(first, "systems")
  # (nothing goes out, not to count_tokens either, that names a subject)
  if (!isTRUE(dry_run) || isTRUE(count_tokens)) .ai_send_gate(study_dir, first)
  # 6-6-5: the input before sending, no cost; count_tokens only when asked
  .ai_api_docs_say(docs)
  est <- .ai_api_estimate(conn, first, count = isTRUE(count_tokens) && !identical(key, "none"),
                          study_dir = study_dir)
  out <- data.frame(request = q$request, rounds = 0L, status = NA_character_,
                    reason = NA_character_, n_questions = 0L, input_tokens = 0L,
                    output_tokens = 0L, cost_usd = 0, stringsAsFactors = FALSE)
  if (isTRUE(dry_run)) {
    for (i in seq_len(nrow(q))) {
      .ai_api_json_write(first[[i]], file.path(log, paste0(q$request[i], "-round1-request.json")))
    }
    out$status <- "dry_run"
    out$input_tokens <- est$tokens
    out$reason <- paste0("input tokens: ", est$how)
    out$cost_usd <- NA_real_
    message(if (est$counted) "Dry run: no message sent (the bodies went to count_tokens only); the bodies are in " else
      "Dry run: nothing sent; the bodies are in ", log, ".")
    return(.ai_api_result(out, log))
  }
  runs <- new.env()
  runs$rows <- NULL
  runs$total <- 0
  runs$unpriced <- 0L
  i <- 0L
  tryCatch({
    for (i in seq_len(nrow(q))) {
      message(sprintf("Request %s (%d of %d)", q$request[i], i, nrow(q)))
      runs$current <- NULL
      if (is.function(job$on_request)) job$on_request(i, out, runs)
      # 6-6-1-13: an error of any kind stops this request only
      one <- tryCatch(.ai_api_request(study_dir, conn, q[i, , drop = FALSE], systems[[i]], effort, rounds,
                                      log, runs, mt, job$fix),
                      error = function(e) {
                        cur <- runs$current %||% list(rounds = 0L, n_questions = 0L, input_tokens = 0L,
                                                      output_tokens = 0L, cost_usd = 0)
                        cur$status <- "stopped"
                        cur$reason <- .ai_gate(study_dir)(
                          paste("error:", tflspec::.ai_one_line(conditionMessage(e))))
                        runs$current <- NULL
                        message("  ", q$request[i], ": stopped -- ", cur$reason)
                        cur
                      })
      out[i, names(one)] <- one
      if (is.function(job$on_request)) job$on_request(i + 1L, out, runs)
      # 6-6-1-13, 6-6-1-13-1: the AWS keys expired, the key refused or no such
      # model: the rest is not tried, one failure after another -- it is sent
      # again ("send the rest") once that is put right
      if (!is.null(runs$ends)) {
        left <- seq_len(nrow(q)) > i
        out$status[left] <- "stopped"
        out$reason[left] <- runs$ends$reason
        if (any(left)) message("Stopped: ", runs$ends$words, "; ", sum(left), " request(s) not sent.")
        break
      }
    }
    TRUE
  }, interrupt = function(e) {
    # 6-6-1-7: the logs stay; the request in hand and the rest not done
    left <- seq_len(nrow(q)) >= max(i, 1L)
    cur <- runs$current
    if (!is.null(cur) && i >= 1L) out[i, names(cur)] <<- cur
    out$status[left] <<- "stopped"
    out$reason[left] <<- "interrupted"
    message("Stopped (interrupt). The logs so far are in ", log, ".")
    FALSE
  })
  message(sprintf("Total cost: %s (%d request%s, %d round%s). Logs: %s", .ai_api_usd(runs$total, runs$unpriced),
                  nrow(q), if (nrow(q) == 1L) "" else "s", sum(out$rounds),
                  if (sum(out$rounds) == 1L) "" else "s", log))
  .ai_api_result(out, log, runs$unpriced)
}

.ai_api_result <- function(out, log, unpriced = 0L) {
  rownames(out) <- NULL
  structure(out, class = c("tfl_ai_api_run", "data.frame"), log_dir = log, unpriced_rounds = unpriced)
}

#' @export
print.tfl_ai_api_run <- function(x, ...) {
  log <- attr(x, "log_dir") %||% "-"
  df <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  if ("reason" %in% names(df)) df$reason[is.na(df$reason)] <- ""
  if (nrow(df)) print.data.frame(df, row.names = FALSE, ...) else cat("No request sent.\n")
  sk <- attr(x, "skipped")
  if (!is.null(sk) && nrow(sk)) cat(paste0("Not sent again: ", sk$request, " -- ", sk$reason, "\n"), sep = "")
  cost <- if ("cost_usd" %in% names(df)) sum(df$cost_usd) else NA_real_
  cat(sprintf("Total cost: %s. Logs: %s\n",
              if (is.na(cost)) "-" else .ai_api_usd(cost, attr(x, "unpriced_rounds") %||% 0L), log))
  invisible(x)
}

# One request's conversation: the row's columns (rounds, status, reason,
# n_questions, input_tokens, output_tokens, cost_usd).  `runs`: the run's
# rows of run.csv, its total, the request in hand (for an interrupt or an
# error: what it has cost so far).
.ai_api_request <- function(study_dir, conn, rq, system, effort, max_repairs, log, runs,
                            max_tokens = .ai_api_max_tokens, fix = NULL) {
  req <- rq$request
  ids <- trimws(strsplit(rq$outputs, ",", fixed = TRUE)[[1L]])
  ids <- ids[nzchar(ids)]
  # (6-6-1-2-2: one draft to mend -- only it is written, checked and reviewed)
  if (!is.null(fix)) ids <- fix$id
  # (6-6-1-2-5, 6-6-1-2-7: the drafts replaced, each kept once, and looked at
  # when the send ends, however it ends)
  own <- character()
  kept <- list()
  written <- character()
  on.exit(.ai_api_drafts_after(study_dir, written, kept, req, !is.null(fix)), add = TRUE)
  cur <- list(rounds = 0L, status = "stopped", reason = NA_character_, n_questions = 0L,
              input_tokens = 0L, output_tokens = 0L, cost_usd = 0)
  # user 1 now: what the requests before this one wrote is in it (the
  # answers read before it: one saved in between counts as not sent)
  .ai_api_topics_in_words(study_dir)
  answers <- .ai_api_answers_sent(study_dir, req)
  messages <- .ai_api_first(study_dir, conn, system, req, effort, max_tokens, fix)$messages
  questions <- list()
  reviewed <- FALSE
  passed <- NULL
  # (6-6-4-3: a review cut off -- an error, the length limit -- gives the
  # drafts that had passed back, but not one a person changed since: `hand`,
  # and what is not as this send wrote it, `own`)
  hand <- character()
  give_back <- function() {
    b <- if (!is.null(passed)) .ai_api_restore(study_dir, passed, own, hand)
    if (is.null(fix)) .ai_api_written_note(study_dir, b)
    passed_over()
    b
  }
  # (on disk too, as long as they are held: R/ai_api_keep.R)
  passed_note <- function() if (!is.null(passed)) .ai_api_passed_put(study_dir, req, passed, own, hand, !is.null(fix))
  passed_over <- function() {
    passed <<- NULL
    unlink(.ai_api_passed_file(study_dir, req))
  }
  back <- function(reason) {
    if (length(give_back())) paste0(reason, "; the checked drafts kept") else reason
  }
  # (an R error or an interrupt: before the drafts are looked at, above)
  on.exit(give_back(), add = TRUE, after = FALSE)
  chk <- NULL
  v <- NULL
  round <- 0L
  repairs <- 0L
  skipped <- NULL
  repeat {
    round <- round + 1L
    stem <- file.path(log, sprintf("%s-round%d", req, round))
    body <- .ai_api_body(conn, system, messages, effort, max_tokens)
    .ai_api_json_write(body, paste0(stem, "-request.json"))
    cur$rounds <- round
    runs$current <- cur
    # (a job waits for the network or new keys: ai_api_wait.R)
    sent <- .ai_api_send_waiting(conn, body, runs, getOption("tflplanner.ai_api_job"), round, study_dir)
    if (inherits(sent, "error")) {
      writeLines(enc2utf8(conditionMessage(sent)), paste0(stem, "-error.txt"), useBytes = TRUE)
      cur$reason <- if (identical(sent$stage, "subject")) conditionMessage(sent) else
        paste(if (identical(sent$stage, "timeout")) "API time-out:" else "API error:", conditionMessage(sent))
      message("  ", cur$reason)
      # (every request after this one would fail the same way.  Stage "model"
      # is a 404, or a 400 that says the model ID is wrong, as Bedrock
      # answers; any other 400 may be about this request alone)
      words <- switch(sent$stage %||% "", expired = "the AWS keys have expired", auth = "the key was refused",
                      model = "the model was not found")
      if (!is.null(words)) runs$ends <- list(reason = cur$reason, words = words)
      cur$reason <- back(cur$reason)
      .ai_api_run_row(log, runs, req, round, if (identical(sent$stage, "timeout")) "timeout" else "error",
                      conn$model, c(input = 0L, output = 0L, cache_write = 0L, cache_read = 0L), 0,
                      NA_character_, cur$reason)
      break
    }
    res <- sent$response
    # 6-6-1-7: the reply's cost is recorded before anything else is done
    u <- .ai_api_usage(res, conn$model)
    cost <- .ai_api_round_cost(res, conn$model)
    cur$input_tokens <- cur$input_tokens + sum(u[c("input", "cache_write", "cache_read")])
    cur$output_tokens <- cur$output_tokens + u[["output"]]
    cur$cost_usd <- cur$cost_usd + cost$usd
    runs$total <- runs$total + cost$usd
    runs$unpriced <- runs$unpriced + cost$unpriced
    runs$current <- cur
    stop_reason <- as.character(res$stop_reason %||% NA_character_)
    row_cost <- if (cost$unpriced > 0L) NA_real_ else cost$usd
    at <- .ai_api_run_row(log, runs, req, round, stop_reason, res$model %||% conn$model, u, row_cost,
                          NA_character_, NA_character_)
    .ai_api_json_write(res, paste0(stem, "-reply.json"))
    text <- .ai_api_reply_text(res)
    writeLines(enc2utf8(text), paste0(stem, "-reply.txt"), useBytes = TRUE)
    message(sprintf("  round %d: input %s + cache write %s + cache read %s, output %s tokens: %s; the run so far %s",
                    round, format(u[["input"]], big.mark = ","), format(u[["cache_write"]], big.mark = ","),
                    format(u[["cache_read"]], big.mark = ","), format(u[["output"]], big.mark = ","),
                    .ai_api_usd(cost$usd, cost$unpriced), .ai_api_usd(runs$total, runs$unpriced)))
    # 6-6-1-11: a refusal or a cut reply stops this request only
    if (stop_reason %in% c("refusal", "max_tokens")) {
      cur$reason <- if (identical(stop_reason, "refusal")) {
        sprintf("refused (%s)", as.character(res$stop_details$category %||% "no category"))
      } else sprintf("the reply reached the length limit (max_tokens %d)", as.integer(max_tokens))
      message("  stopped: ", cur$reason)
      .ai_api_run_row_set(log, runs, at, NA_character_, cur$reason)
      cur$reason <- back(cur$reason)
      break
    }
    files <- .ai_api_files(text)
    if (!is.null(fix)) {
      # (a reply has come: the send got through)
      .ai_api_fix_decide(study_dir, fix)
    }
    k <- .ai_api_drafts_keep(study_dir, files, ids, req, own)
    # (kept, but still the draft that passed: one this send never wrote --
    # nobody changed it since)
    if (!is.null(passed)) hand <- union(hand, setdiff(names(k), .ai_api_unchanged(passed)))
    kept <- c(kept, k[setdiff(names(k), names(kept))])
    # (the reply's questions before its files: a default's line in them names
    # its question by the number the reply gave it)
    new_q <- .ai_api_questions_number(.ai_api_questions(.ai_api_tag(text, "questions")),
                                      c(questions, if (!is.null(fix)) .ai_api_questions_of(study_dir, req)))
    wrote <- .ai_api_write_files(study_dir, files, ids, req, new_q)
    # (what this send wrote, noted before the check, which takes long: a draft
    # this reply did not write may be a person's by now, and is not `own`)
    just <- ids[paste0("WROTE ai/spec/outputs/", ids, ".yml") %in% wrote]
    written <- union(written, just)
    own[just] <- tools::md5sum(.ai_api_fix_draft(study_dir, just))
    if (is.null(fix)) .ai_api_written_note(study_dir, just)
    passed_note()
    writeLines(enc2utf8(if (length(wrote)) wrote else "(no file)"), paste0(stem, "-files.txt"), useBytes = TRUE)
    for (w in grep("^(REFUSED|R CODE|LEFT OUT) ", wrote, value = TRUE)) message("  ", w)
    wrote <- grep("^R CODE ", wrote, value = TRUE, invert = TRUE)
    questions <- c(questions, lapply(new_q$questions, function(x) c(x, list(round = round))))
    .ai_api_questions_write(study_dir, log, req, questions, answers, add = !is.null(fix))
    cur$n_questions <- length(questions)
    runs$current <- cur
    messages <- c(messages, list(.ai_api_assistant(res$content %||% list())))
    # the check, again only when the reply wrote something
    if (is.null(chk) || any(startsWith(wrote, "WROTE "))) chk <- .ai_api_check(study_dir, req, fix$id)
    v <- .ai_api_verdict(chk, req, questions, study_dir, ids, only = fix$id)
    nxt <- NULL
    note <- NULL
    if (identical(v$kind, "ok") && !is.null(passed) && reviewed) passed_over()
    left <- round <= max_repairs
    if (identical(v$kind, "ok")) {
      # 6-6-4-3: one review, within the limit
      rv <- if (!reviewed) .ai_api_review(study_dir, req, v$rows)
      if (!is.null(rv) && left) {
        nxt <- rv
        reviewed <- TRUE
        passed <- .ai_api_snapshot(study_dir, ids)
        passed_note()
      } else if (!is.null(rv)) {
        skipped <- if (max_repairs == 0L) "study.yml's ai: repair_rounds is 0" else "no round was left"
      }
    } else if ((identical(v$kind, "problem") || (identical(v$kind, "warning") && .ai_api_warn_repair(v$rows))) &&
               left &&
               # (warnings a repair's reply left as they were, with no draft
               # changed: kept, with its questions -- not sent again, 6-4-3-4)
               !(identical(v$kind, "warning") && repairs > 0L && !any(startsWith(wrote, "WROTE ")))) {
      nxt <- list(.ai_api_text(paste(c(
        .ai_api_repair(study_dir, req, chk, v, round),
        if (!is.null(fix)) sprintf("Only %s is to be mended: leave what is said of other reports.", ids)), collapse = "\n")))
      repairs <- repairs + 1L
    } else if (identical(v$kind, "warning") && !reviewed &&
               !is.null(.ai_api_review(study_dir, req, v$rows))) {
      skipped <- "the drafts ended with warnings"
    }
    if (!is.null(skipped) && is.null(nxt)) note <- paste("Review not done:", skipped)
    sent_text <- if (!is.null(nxt)) paste(vapply(nxt, function(b) b$text %||% "(an image)", ""), collapse = "\n")
    .ai_api_check_log(paste0(stem, "-check.md"), chk, v, sent_text, note)
    .ai_api_run_row_set(log, runs, at, v$kind, paste(sub(" .*$", "", wrote), collapse = " "))
    message(sprintf("  check: %s", v$kind))
    if (!is.null(nxt)) {
      messages <- .ai_api_add_user(messages, nxt)
      next
    }
    # the review's fixes failed and no round is left: the checked drafts back
    if (!identical(v$kind, "ok") && !is.null(passed)) {
      n_back <- length(give_back())
      chk <- .ai_api_check(study_dir, req, fix$id)
      v <- .ai_api_verdict(chk, req, questions, study_dir, ids, only = fix$id)
      if (n_back) cur$reason <- "the review's fixes did not pass; the checked drafts kept"
    }
    plural <- function(n) sprintf("%d repair round%s", n, if (n == 1L) "" else "s")
    cur$status <- switch(v$kind, ok = "ok", warning = "warning", no_package = "stopped",
                         blocked = "stopped", pc = "stopped", "could_not_fix")
    cur$reason <- switch(v$kind,
      warning = paste("warnings left after", plural(repairs)),
      problem = paste("problems left after", plural(repairs)),
      no_package = paste("R lacks a package:", chk$res$next_args[[req]]$package %||% "?"),
      blocked = paste("blocked (a question with no default):", paste(v$blocked, collapse = ", ")),
      pc = v$why,
      cur$reason)
    # 6-6-4-3: a review left out is said
    if (!is.null(skipped) && !reviewed) {
      cur$reason <- paste(c(if (!is.na(cur$reason)) cur$reason, paste("review not done:", skipped)),
                          collapse = "; ")
    }
    break
  }
  runs$current <- NULL
  if (!is.na(cur$reason)) message("  ", req, ": ", cur$status, " -- ", cur$reason) else
    message("  ", req, ": ", cur$status)
  cur
}

.ai_api_snapshot <- function(study_dir, ids) {
  f <- file.path(study_dir, "ai", "spec", "outputs", paste0(ids, ".yml"))
  f <- f[file.exists(f)]
  stats::setNames(lapply(f, function(x) readBin(x, "raw", file.info(x)$size)), f)
}

# The reports whose draft is still as `snap` holds it
.ai_api_unchanged <- function(snap) {
  same <- vapply(names(snap), function(f) file.exists(f) && identical(readBin(f, "raw", file.info(f)$size), snap[[f]]), NA)
  sub("[.]yml$", "", basename(names(snap)[same]))
}

# The drafts `snap` holds back in their places: those a reply has replaced
# since, as this send wrote them (`own`, md5 by report) and not changed by a
# person in between (`hand`, report ids).  Gives the ids put back
.ai_api_restore <- function(study_dir, snap, own, hand = character()) {
  ids <- sub("[.]yml$", "", basename(names(snap)))
  back <- vapply(seq_along(snap), function(i) {
    f <- names(snap)[i]
    if (ids[i] %in% hand || !file.exists(f) || !identical(unname(tools::md5sum(f)), unname(own[ids[i]])) ||
        identical(readBin(f, "raw", file.info(f)$size), snap[[i]])) return(FALSE)
    writeBin(snap[[i]], f)
    TRUE
  }, NA)
  ids[back]
}

# One round's row of run.csv, the file written again whole; the row's
# number (.ai_api_run_row_set() fills in its check later)
.ai_api_run_row <- function(log, runs, req, round, stop_reason, model, u, cost, check, files) {
  row <- data.frame(time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), request = req, round = round,
                    stop_reason = stop_reason, model = as.character(model %||% NA_character_),
                    input_tokens = u[["input"]], cache_write_tokens = u[["cache_write"]],
                    cache_read_tokens = u[["cache_read"]], output_tokens = u[["output"]],
                    cost_usd = round(cost, 6), check = check, files = files, stringsAsFactors = FALSE)
  runs$rows <- rbind(runs$rows, row)
  utils::write.csv(runs$rows, file.path(log, "run.csv"), row.names = FALSE, na = "")
  nrow(runs$rows)
}

.ai_api_run_row_set <- function(log, runs, at, check, files) {
  runs$rows$check[at] <- check
  runs$rows$files[at] <- files
  utils::write.csv(runs$rows, file.path(log, "run.csv"), row.names = FALSE, na = "")
}
