# ============================================================================
#  The AI API's request loop (spec 6-6-1, 6-6-4, 6-6-5, 6-6-6): each request
#  sent, its drafts written, checked, and the problems sent back
# ============================================================================
#
#  tfl_ai_api_run() sends each request of a study prepared for the agent
#  (tfl_ai_prepare()) to a connection (R/ai_api_connect.R), one request one
#  conversation:
#
#    system 1  the API preamble (inst/ai/prompts/api-preamble.md) and the
#              shared files of ai/ -- cached
#    system 2  the instructions of the request's kind -- cached
#    user 1    agent_prompt.md, the one-request batch line, decisions.md,
#              progress.md and the request, each after "=== FILE: <path> ==="
#
#  The reply's <file> blocks are written where they may go (6-6-1-10), the
#  drafts checked and built by tfl_ai_run(), and the repair it wrote sent
#  as the next user turn (6-6-1-2), up to study.yml's `ai: repair_rounds`
#  times (6-6-1-3).  A request that passes is reviewed once at the study's
#  `ai: review` depth (6-6-4-3).  Everything sent and received is logged in
#  ai/api/logs/<YYYYmmdd-HHMMSS>/ (6-6-1-8).  Every request goes through
#  .ai_api_send() / .ai_api_count() (R/ai_api_transport.R).

.ai_api_max_tokens <- 32000L
.ai_api_fallback_beta <- "server-side-fallback-2026-07-01"
.ai_api_efforts <- c("low", "medium", "high", "xhigh", "max")

# The shared files of ai/ in system 1 (paths from ai/), the company's
# reference when the study has it
.ai_api_common_files <- c("AGENTS.md", "study_facts.md", "adam_summary.md", "templates.md",
                          "reference/conventions.md", "reference/company_hints.yml")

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
  "claude-fable-5-1" = c(input = 10, output = 50, cache_write = 12.5, cache_read = 0.25)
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
# the file's other lines kept.  Only when tflspec takes the key.
.ai_api_study_connection_set <- function(study_dir, name) {
  .ai_api_connection_get(name)
  if (!.ai_api_takes_connection()) {
    .ai_api_stop("This tflspec does not take study.yml's `ai: connection` yet: ",
                 "give the connection to tfl_ai_api_run(connection = \"", name, "\").")
  }
  f <- file.path(study_dir, "study.yml")
  lines <- if (file.exists(f)) readLines(f, warn = FALSE, encoding = "UTF-8") else character()
  line <- paste0("  connection: ", name)
  at <- grep("^ai:[[:space:]]*$", lines)
  if (!length(at)) {
    lines <- c(lines, "ai:", line)
  } else {
    end <- at[1L] + 1L
    while (end <= length(lines) && (grepl("^[[:space:]]", lines[end]) || !nzchar(lines[end]))) end <- end + 1L
    block <- seq.int(at[1L] + 1L, length.out = end - at[1L] - 1L)
    have <- block[grepl("^  connection:", lines[block])]
    if (length(have)) lines[have[1L]] <- line else lines <- append(lines, line, after = at[1L])
  }
  tflspec::.ai_write_text(lines, f)
  invisible(f)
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

# system 1 and 2: the preamble and the shared files; the request kind's
# instructions
.ai_api_system <- function(study_dir, type) {
  ai <- file.path(study_dir, "ai")
  common <- unlist(lapply(.ai_api_common_files, function(f) .ai_api_file_block(ai, f, must = f == "AGENTS.md")))
  instr <- paste0("instructions-", type, ".md")
  if (!file.exists(file.path(ai, instr))) instr <- "instructions-table.md"
  list(.ai_api_text(paste(c(.ai_prompt_file("api-preamble"), common), collapse = "\n"), cache = TRUE),
       .ai_api_text(.ai_api_file_block(ai, instr, must = TRUE), cache = TRUE))
}

# user 1: the first message, the batch line, the decisions, the progress
# and the request
.ai_api_user1 <- function(study_dir, request) {
  ai <- file.path(study_dir, "ai")
  paste(c(.ai_api_file_block(ai, "agent_prompt.md"),
          sprintf(paste0("This run's batch is this one request: %s. Work it as AGENTS.md's ",
                         "*A batch* says, and reply as the API notes at the start say.\n"), request),
          .ai_api_file_block(ai, "decisions.md"), .ai_api_file_block(ai, "progress.md"),
          .ai_api_file_block(ai, file.path("requests", paste0(request, ".md")), must = TRUE)),
        collapse = "\n")
}

# The anthropic kind's server-side fallbacks (curl/examples.md; none for
# Haiku 5.5, whose refusals stay refused: model-migration.md)
.ai_api_fallbacks <- function(conn) {
  identical(conn$kind, "anthropic") && !grepl("^claude-haiku", conn$model)
}

.ai_api_body <- function(conn, system, messages, effort) {
  b <- list(model = conn$model, max_tokens = .ai_api_max_tokens, system = system,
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

# The reply's files written; the log lines (WROTE / REFUSED)
.ai_api_write_files <- function(study_dir, files, ids) {
  out <- character()
  for (i in seq_len(nrow(files))) {
    p <- .ai_api_path(files$path[i], ids)
    if (is.na(p[["path"]])) {
      out <- c(out, sprintf("REFUSED %s: %s", files$path[i], p[["why"]]))
      next
    }
    f <- file.path(study_dir, "ai", p[["path"]])
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    text <- sub("\n+$", "", files$text[i])
    # 6-6-6-3: the person's answers, given while the request was out, kept
    if (identical(p[["path"]], "decisions.md")) text <- .ai_api_keep_answers(f, text)
    tflspec::.ai_write_text(text, f)
    out <- c(out, sprintf("WROTE ai/%s", p[["path"]]))
  }
  out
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

# ---- tokens and cost -------------------------------------------------------------------

.ai_api_usage <- function(res) {
  u <- res$usage %||% list()
  n <- function(k) { v <- suppressWarnings(as.integer(u[[k]] %||% 0L)); if (length(v) && !is.na(v[1L])) v[1L] else 0L }
  c(input = n("input_tokens"), output = n("output_tokens"),
    cache_write = n("cache_creation_input_tokens"), cache_read = n("cache_read_input_tokens"))
}

# A round's cost in USD, NA for a model with no price
.ai_api_cost <- function(model, u) {
  m <- sub("^[a-z]+[.]", "", as.character(model %||% ""))
  hit <- names(.ai_api_prices)[startsWith(m, names(.ai_api_prices))]
  if (!length(hit)) return(NA_real_)
  p <- .ai_api_prices[[hit[which.max(nchar(hit))]]]
  # (Haiku 5.5: the long-prompt rates over 100K tokens)
  if (startsWith(m, "claude-haiku-5-5") && sum(u[c("input", "cache_write", "cache_read")]) > 100000) p <- p * 5
  sum(u[names(p)] * p) / 1e6
}

.ai_api_usd <- function(x) if (is.na(x)) "cost unknown (no price for the model)" else sprintf("$%.4f", x)

# The estimated input tokens of the first round of each body (6-6-5,
# 6-6-5-1: no cost): count_tokens for the anthropic kind when it can be
# reached, else characters / 3.5
.ai_api_estimate <- function(conn, bodies, count = TRUE) {
  chars <- function(b) nchar(paste(c(vapply(b$system, function(x) x$text, ""),
                                     unlist(lapply(b$messages, function(m) lapply(m$content, function(x) x$text)))),
                                   collapse = ""), type = "chars")
  n <- NULL
  if (count && identical(conn$kind, "anthropic")) {
    n <- tryCatch(vapply(bodies, function(b) .ai_api_count(conn, b), 0L), error = function(e) NULL)
  }
  how <- if (is.null(n)) "an estimate: characters / 3.5" else "count_tokens"
  if (is.null(n)) n <- vapply(bodies, function(b) as.integer(ceiling(chars(b) / 3.5)), 0L)
  message(sprintf("Input to send, first round of %d request%s: %s tokens (%s); the repairs add more.",
                  length(bodies), if (length(bodies) == 1L) "" else "s",
                  format(sum(n), big.mark = ","), how))
  invisible(list(tokens = n, how = how))
}

# ---- the check ---------------------------------------------------------------------------

# tfl_ai_run() of one request; its warnings kept for the log
.ai_api_check <- function(study_dir, request) {
  warns <- character()
  res <- tryCatch(withCallingHandlers(
    suppressMessages(tfl_ai_run(study_dir, requests = request)),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = function(e) e)
  list(res = res, warnings = unique(warns))
}

# A check's verdict for a request: "ok", "warning" (built, warnings only),
# "problem", "no_package", "blocked" (the rest ok, the reports the questions
# block not written), with the request's rows
.ai_api_verdict <- function(chk, request, questions) {
  if (inherits(chk$res, "error")) return(list(kind = "problem", rows = NULL))
  r <- chk$res$reports
  rows <- r[r$request == request, , drop = FALSE]
  bq <- vapply(Filter(function(q) isTRUE(q$blocker), questions), function(q) q$text, "")
  blocked <- rows$output_id[rows$status == "no answer" &
                              vapply(rows$output_id, function(id) any(grepl(id, bq, fixed = TRUE)), NA)]
  rest <- rows[!rows$output_id %in% blocked, , drop = FALSE]
  built <- !is.na(rest$built) & is.na(rest$rtf_problem)
  nk <- chk$res$next_kind[[request]] %||% NA_character_
  kind <- if (identical(nk, "no_package")) "no_package" else
    if (all(rest$status == "ok") && all(built)) "ok" else
      if (all(rest$status %in% c("ok", "warning")) && all(built)) "warning" else "problem"
  if (identical(kind, "ok") && length(blocked)) kind <- "blocked"
  list(kind = kind, rows = rows, blocked = blocked)
}

# The repair to send: tflplanner's repair files for the request, else
# what the check said (an unreadable draft: design 4.6)
.ai_api_repair <- function(study_dir, request, chk, v, round) {
  ai <- file.path(study_dir, "ai")
  head <- sprintf(paste0("The program checked and built your drafts for request %s (round %d). ",
                         "Problems are left: fix them and return each changed draft whole, in ",
                         "<file> blocks, as the API notes say.\n"), request, round)
  if (inherits(chk$res, "error")) {
    return(paste0(head, "\nThe check could not read the drafts: ",
                  tflspec::.ai_one_line(conditionMessage(chk$res)), "\n"))
  }
  rows <- v$rows
  files <- c(if (any(rows$status %in% c("error", "warning"))) file.path("repairs", paste0(request, ".md")),
             if (any(!is.na(rows$rtf_problem))) file.path("repairs", paste0(request, "-build.md")))
  blocks <- unlist(lapply(files, function(f) .ai_api_file_block(ai, f)))
  said <- rows[rows$status %in% c("error", "warning") & !is.na(rows$first), , drop = FALSE]
  if (!length(blocks) && nrow(said)) {
    blocks <- paste0(sprintf("- %s (%s): %s", said$output_id, said$status, said$first), collapse = "\n")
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
    if (lv >= 3L && identical(rows$type[i], "figure") && !is.na(png) && file.exists(png)) {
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

# Where tfl_ai_run() puts the reports it built (their program and facts)
.ai_api_out_dir <- function(study_dir) {
  st <- tryCatch(yaml::read_yaml(file.path(study_dir, "study.yml")), error = function(e) NULL)
  out <- (if (is.list(st)) st$settings$output_path) %||% "output"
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

.ai_api_versions <- function(log, conn, effort, rounds) {
  v <- function(p) tryCatch(format(utils::packageVersion(p)), error = function(e) "-")
  writeLines(c(sprintf("date: %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
               sprintf("connection: %s (%s)", conn$name, conn$kind),
               sprintf("model: %s", conn$model), sprintf("effort: %s", effort),
               sprintf("max_tokens: %d", .ai_api_max_tokens),
               sprintf("fallbacks: %s", if (.ai_api_fallbacks(conn)) "default" else "none"),
               sprintf("repair_rounds: %d", rounds),
               sprintf("tflplanner: %s", v("tflplanner")), sprintf("tflspec: %s", v("tflspec")),
               sprintf("rtfreporter: %s", v("rtfreporter")),
               sprintf("R: %s", R.version$version.string)), file.path(log, "versions.txt"))
}

.ai_api_questions_write <- function(study_dir, log, request, questions) {
  x <- list(request = request, questions = questions)
  yaml::write_yaml(x, file.path(log, paste0("questions-", request, ".yml")))
  d <- file.path(study_dir, "ai", "api")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  yaml::write_yaml(x, file.path(d, paste0("questions-", request, ".yml")))
}

.ai_api_check_log <- function(f, chk, v, sent_next) {
  rows <- v$rows
  lines <- if (inherits(chk$res, "error")) {
    c("The check stopped:", tflspec::.ai_one_line(conditionMessage(chk$res)))
  } else {
    cell <- function(x) ifelse(is.na(x), "", gsub("|", "/", x, fixed = TRUE))
    c("| report | status | built | first problem |", "|---|---|---|---|",
      sprintf("| %s | %s | %s | %s |", rows$output_id, rows$status, cell(rows$built),
              cell(ifelse(is.na(rows$rtf_problem), rows$first, rows$rtf_problem))))
  }
  writeLines(enc2utf8(c(sprintf("# Check: %s", v$kind), "", lines,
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
#' `ai/` (`AGENTS.md`, `study_facts.md`, `adam_summary.md`, `templates.md`)
#' -- cached --, the instructions of its kind -- cached --, then
#' `agent_prompt.md`, `decisions.md`, `progress.md` and the request.  The
#' model is asked to take its default where it would ask, and to list the
#' questions (spec 6-6-6).
#'
#' * Only `ai/spec/outputs/<id>.yml` (the request's reports),
#'   `ai/decisions.md`, `ai/questions-end.md` and `ai/defaults.md` are
#'   written from a reply; any other path is not, and the log says
#'   `REFUSED` (6-6-1-10).
#' * A request whose drafts have errors or warnings, or could not be built,
#'   gets the repair [tfl_ai_run()] wrote, up to study.yml's `ai:
#'   repair_rounds` times (default 2); still not right, it "could not be
#'   fixed" (6-6-1-3, 6-6-1-4).  Call again with `requests =` to send it
#'   anew (6-6-1-5).  A request that passes is reviewed once, at study.yml's
#'   `ai: review` depth (its program, its facts, a figure's picture),
#'   within the same limit (6-6-4-3).
#' * A refusal, a reply cut at the length limit or an API error after the
#'   retries stops that request only (6-6-1-11, 6-6-1-13).
#' * Before sending it shows the input tokens of the first round (no cost);
#'   after each round the cost so far, and at the end the total (6-6-5).
#'   There is no cost limit.
#' * Everything is logged in `ai/api/logs/<YYYYmmdd-HHMMSS>/` (6-6-1-8):
#'   each round's `<request>-round<n>-request.json` (the body sent: no
#'   header, no key), `-reply.json`, `-reply.txt`, `-files.txt` (what was
#'   written or refused) and `-check.md`; `questions-<request>.yml`
#'   (also kept as `ai/api/questions-<request>.yml`); `run.csv` (a row a
#'   round: tokens and cost); `versions.txt`.
#' * Ctrl-C stops the run; the logs written stay, `run.csv` up to the last
#'   round finished (6-6-1-7).
#'
#' @param study_dir The study folder, prepared with [tfl_ai_prepare()].
#' @param requests The requests to send (`"ae-1"`); `NULL`: all of them.
#' @param connection The connection's name; `NULL`: study.yml's `ai:
#'   connection` ([tfl_ai_api_study_connection()]).
#' @param dry_run `TRUE` to send nothing: the first round's bodies are
#'   written to the log folder and the tokens shown (6-6-1-12).  For the
#'   Anthropic API with a key, the tokens are counted by its count_tokens
#'   endpoint (free); otherwise estimated from the characters.
#' @param effort The model's effort, `"low"`, `"medium"` (`NULL`),
#'   `"high"`, `"xhigh"` or `"max"`.
#' @return A `tfl_ai_api_run` data frame, a row a request: `request`,
#'   `rounds` (the messages sent), `status` (`"ok"`, `"warning"` -- built,
#'   warnings left after the repairs --, `"could_not_fix"`, `"stopped"`,
#'   `"dry_run"`), `reason`, `n_questions`, `input_tokens` (all input,
#'   cached or not; a dry run's: the estimate), `output_tokens`,
#'   `cost_usd`; the log folder in the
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
                           effort = NULL) {
  effort <- effort %||% "medium"
  if (!is.character(effort) || length(effort) != 1L || !effort %in% .ai_api_efforts) {
    .ai_api_stop("`effort` is one of ", paste0("\"", .ai_api_efforts, "\"", collapse = ", "), ".")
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
  log <- .ai_api_log_dir(study_dir)
  .ai_api_versions(log, conn, effort, rounds)
  q <- all_req[match(requests, all_req$request), , drop = FALSE]
  first <- lapply(seq_len(nrow(q)), function(i) {
    .ai_api_body(conn, .ai_api_system(study_dir, q$type[i]),
                 .ai_api_add_user(list(), list(.ai_api_text(.ai_api_user1(study_dir, q$request[i])))), effort)
  })
  # 6-6-5: the input before sending, no cost; a dry run calls count_tokens only
  est <- .ai_api_estimate(conn, first, count = !identical(key, "none"))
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
    message("Dry run: nothing sent; the bodies are in ", log, ".")
    return(.ai_api_result(out, log))
  }
  runs <- new.env()
  runs$rows <- NULL
  runs$total <- 0
  i <- 0L
  tryCatch({
    for (i in seq_len(nrow(q))) {
      message(sprintf("Request %s (%d of %d)", q$request[i], i, nrow(q)))
      one <- .ai_api_request(study_dir, conn, q[i, , drop = FALSE], first[[i]], effort, rounds, log, runs)
      out[i, names(one)] <- one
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
  message(sprintf("Total cost: %s (%d request%s, %d round%s). Logs: %s", .ai_api_usd(runs$total),
                  nrow(q), if (nrow(q) == 1L) "" else "s", sum(out$rounds),
                  if (sum(out$rounds) == 1L) "" else "s", log))
  .ai_api_result(out, log)
}

.ai_api_result <- function(out, log) {
  rownames(out) <- NULL
  structure(out, class = c("tfl_ai_api_run", "data.frame"), log_dir = log)
}

#' @export
print.tfl_ai_api_run <- function(x, ...) {
  log <- attr(x, "log_dir")
  df <- as.data.frame(unclass(x), stringsAsFactors = FALSE)
  df$reason[is.na(df$reason)] <- ""
  if (nrow(df)) print.data.frame(df, row.names = FALSE, ...) else cat("No request sent.\n")
  sk <- attr(x, "skipped")
  if (!is.null(sk) && nrow(sk)) cat(paste0("Not sent again: ", sk$request, " -- ", sk$reason, "\n"), sep = "")
  cost <- sum(x$cost_usd)
  cat(sprintf("Total cost: %s. Logs: %s\n", if (is.na(cost)) "-" else sprintf("$%.4f", cost), log %||% "-"))
  invisible(x)
}

# One request's conversation: the row's columns (rounds, status, reason,
# n_questions, input_tokens, output_tokens, cost_usd).  `runs`: the run's
# rows of run.csv, its total, the request in hand (for an interrupt).
.ai_api_request <- function(study_dir, conn, rq, body, effort, max_repairs, log, runs) {
  req <- rq$request
  ids <- trimws(strsplit(rq$outputs, ",", fixed = TRUE)[[1L]])
  ids <- ids[nzchar(ids)]
  cur <- list(rounds = 0L, status = "stopped", reason = NA_character_, n_questions = 0L,
              input_tokens = 0L, output_tokens = 0L, cost_usd = 0)
  messages <- body$messages
  system <- body$system
  questions <- list()
  reviewed <- FALSE
  passed <- NULL
  chk <- NULL
  v <- NULL
  round <- 0L
  repeat {
    round <- round + 1L
    stem <- file.path(log, sprintf("%s-round%d", req, round))
    body <- .ai_api_body(conn, system, messages, effort)
    .ai_api_json_write(body, paste0(stem, "-request.json"))
    cur$rounds <- round
    runs$current <- cur
    sent <- tryCatch(.ai_api_send(conn, body), tflplanner_ai_api_error = function(e) e)
    if (inherits(sent, "error")) {
      writeLines(enc2utf8(conditionMessage(sent)), paste0(stem, "-error.txt"), useBytes = TRUE)
      cur$reason <- paste("API error:", conditionMessage(sent))
      message("  ", cur$reason)
      .ai_api_run_row(log, runs, req, round, "error", conn$model, c(input = 0L, output = 0L,
                      cache_write = 0L, cache_read = 0L), 0, NA_character_, cur$reason)
      break
    }
    res <- sent$response
    .ai_api_json_write(res, paste0(stem, "-reply.json"))
    text <- .ai_api_reply_text(res)
    writeLines(enc2utf8(text), paste0(stem, "-reply.txt"), useBytes = TRUE)
    u <- .ai_api_usage(res)
    cost <- .ai_api_cost(res$model %||% conn$model, u)
    cur$input_tokens <- cur$input_tokens + sum(u[c("input", "cache_write", "cache_read")])
    cur$output_tokens <- cur$output_tokens + u[["output"]]
    cur$cost_usd <- cur$cost_usd + cost
    runs$total <- runs$total + cost
    stop_reason <- as.character(res$stop_reason %||% NA_character_)
    message(sprintf("  round %d: input %s + cache write %s + cache read %s, output %s tokens: %s; the run so far %s",
                    round, format(u[["input"]], big.mark = ","), format(u[["cache_write"]], big.mark = ","),
                    format(u[["cache_read"]], big.mark = ","), format(u[["output"]], big.mark = ","),
                    .ai_api_usd(cost), .ai_api_usd(runs$total)))
    # 6-6-1-11: a refusal or a cut reply stops this request only
    if (stop_reason %in% c("refusal", "max_tokens")) {
      cur$reason <- if (identical(stop_reason, "refusal")) {
        sprintf("refused (%s)", as.character(res$stop_details$category %||% "no category"))
      } else sprintf("the reply reached the length limit (max_tokens %d)", .ai_api_max_tokens)
      message("  stopped: ", cur$reason)
      .ai_api_run_row(log, runs, req, round, stop_reason, res$model %||% conn$model, u, cost,
                      NA_character_, cur$reason)
      break
    }
    files <- .ai_api_files(text)
    wrote <- .ai_api_write_files(study_dir, files, ids)
    writeLines(enc2utf8(if (length(wrote)) wrote else "(no file)"), paste0(stem, "-files.txt"), useBytes = TRUE)
    for (w in grep("^REFUSED ", wrote, value = TRUE)) message("  ", w)
    new_q <- .ai_api_questions(.ai_api_tag(text, "questions"))
    if (length(new_q)) {
      questions <- c(questions, lapply(new_q, function(x) c(x, list(round = round))))
    }
    .ai_api_questions_write(study_dir, log, req, questions)
    cur$n_questions <- length(questions)
    messages <- c(messages, list(.ai_api_assistant(res$content %||% list())))
    # the check, again only when the reply wrote something
    if (is.null(chk) || any(startsWith(wrote, "WROTE "))) chk <- .ai_api_check(study_dir, req)
    v <- .ai_api_verdict(chk, req, questions)
    nxt <- NULL
    if (identical(v$kind, "ok") && !is.null(passed) && reviewed) passed <- NULL
    left <- round <= max_repairs
    if (identical(v$kind, "ok")) {
      # 6-6-4-3: one review, within the limit
      nxt <- if (!reviewed && left) .ai_api_review(study_dir, req, v$rows)
      if (!is.null(nxt)) {
        reviewed <- TRUE
        passed <- .ai_api_snapshot(study_dir, ids)
      }
    } else if (v$kind %in% c("warning", "problem") && left) {
      nxt <- list(.ai_api_text(.ai_api_repair(study_dir, req, chk, v, round)))
    }
    sent_text <- if (!is.null(nxt)) paste(vapply(nxt, function(b) b$text %||% "(an image)", ""), collapse = "\n")
    .ai_api_check_log(paste0(stem, "-check.md"), chk, v, sent_text)
    .ai_api_run_row(log, runs, req, round, stop_reason, res$model %||% conn$model, u, cost, v$kind,
                    paste(sub(" .*$", "", wrote), collapse = " "))
    message(sprintf("  check: %s", v$kind))
    if (!is.null(nxt)) {
      messages <- .ai_api_add_user(messages, nxt)
      runs$current <- cur
      next
    }
    # the review's fixes failed and no round is left: the checked drafts back
    if (!identical(v$kind, "ok") && !is.null(passed)) {
      .ai_api_restore(study_dir, passed)
      chk <- .ai_api_check(study_dir, req)
      v <- .ai_api_verdict(chk, req, questions)
      cur$reason <- "the review's fixes did not pass; the checked drafts kept"
    }
    cur$status <- switch(v$kind, ok = "ok", warning = "warning", no_package = "stopped",
                         blocked = "stopped", "could_not_fix")
    cur$reason <- switch(v$kind,
      warning = sprintf("warnings left after %d repair round%s", round - 1L, if (round == 2L) "" else "s"),
      problem = sprintf("problems left after %d repair round%s", round - 1L, if (round == 2L) "" else "s"),
      no_package = paste("R lacks a package:", chk$res$next_args[[req]]$package %||% "?"),
      blocked = paste("blocked (a question with no default):", paste(v$blocked, collapse = ", ")),
      cur$reason)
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

.ai_api_restore <- function(study_dir, snap) {
  for (f in names(snap)) writeBin(snap[[f]], f)
}

# One round's row of run.csv, the file written again whole (complete up to
# the last round finished)
.ai_api_run_row <- function(log, runs, req, round, stop_reason, model, u, cost, check, files) {
  row <- data.frame(time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), request = req, round = round,
                    stop_reason = stop_reason, model = as.character(model %||% NA_character_),
                    input_tokens = u[["input"]], cache_write_tokens = u[["cache_write"]],
                    cache_read_tokens = u[["cache_read"]], output_tokens = u[["output"]],
                    cost_usd = round(cost, 6), check = check, files = files, stringsAsFactors = FALSE)
  runs$rows <- rbind(runs$rows, row)
  utils::write.csv(runs$rows, file.path(log, "run.csv"), row.names = FALSE, na = "")
}
