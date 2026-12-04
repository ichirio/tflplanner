# ============================================================================
#  The API's run, for real: the kit sent, the drafts saved and checked, the
#  check's fix text sent back (2026-12-04)
# ----------------------------------------------------------------------------
#  A port of the API check's request loop (ai-api-check/api_check.py,
#  --transfer bedrock: no Files API, no batches, every file in each request,
#  a PDF as a base64 document block, explicit cache breakpoints), so the same
#  request goes to the Anthropic API and to Amazon Bedrock.  A request a
#  call:
#    system   the API preamble (inst/ai/api_preamble.md), the kit's shared
#             files (AGENTS.md, study_facts.md, adam_summary.md,
#             templates.md) and the study's documents (ai/docs) -- one cached
#             block -- then the kind's instructions (instructions-table.md /
#             -figure.md), another
#    message  agent_prompt.md, "this run's batch is this one request",
#             decisions.md, progress.md and the request (ai/requests/<r>.md);
#             the PDFs of ai/docs before it
#    reply    each file as <file path="spec/outputs/<id>.yml"> ... </file>,
#             then <questions> (YAML) and <summary>
#  The drafts go to ai/spec/outputs/ and are checked (.ai_live_check():
#  tflspec::tfl_check_spec() and tfl_ai_collect_answers()); a draft that does
#  not pass sends the fix text back, at most the study's max_rounds times.
#  .ai_live_step() moves a run (.ai_run_new(live = TRUE)) one event on; the
#  app's timer calls it, so the reply is waited for without blocking.
# ============================================================================

.ai_kit_common <- c("AGENTS.md", "study_facts.md", "adam_summary.md", "templates.md")

# A text file of the kit, UTF-8 (a define.xml in cp1252 read as Latin-1)
.ai_kit_read <- function(f) {
  x <- tryCatch(.ai_read_text(f), error = function(e) NULL)
  if (is.null(x)) {
    x <- paste(readLines(f, warn = FALSE, encoding = "latin1"), collapse = "\n")
    x <- enc2utf8(x)
  }
  x
}

.ai_file_block <- function(ai, rel) paste0("=== FILE: ", rel, " ===\n", .ai_kit_read(file.path(ai, rel)), "\n")

# The study's documents (ai/docs): text read as it is, a PDF as a document
# block, another kind (Word, Excel) as tflspec's text of it.  list(text =
# the file blocks, pdf = the document blocks, names, skipped)
.ai_kit_docs <- function(ai) {
  fs <- sort(list.files(file.path(ai, "docs"), full.names = FALSE))
  fs <- fs[!dir.exists(file.path(ai, "docs", fs))]
  out <- list(text = character(), pdf = list(), names = character(), skipped = character())
  for (f in fs) {
    rel <- paste0("docs/", f)
    p <- file.path(ai, rel)
    ext <- tolower(tools::file_ext(f))
    if (ext == "pdf") {
      b64 <- jsonlite::base64_enc(readBin(p, "raw", file.info(p)$size))
      out$pdf <- c(out$pdf, list(list(type = "document", title = rel, source = list(
        type = "base64", media_type = "application/pdf", data = gsub("\n", "", b64, fixed = TRUE)))))
    } else if (ext %in% c("md", "txt", "xml", "csv", "yml", "yaml", "json", "html")) {
      out$text <- c(out$text, .ai_file_block(ai, rel))
    } else {
      t <- tryCatch(tflspec::tfl_ai_doc_text(p), error = function(e) NULL)
      if (is.null(t) || !nzchar(t)) {
        out$skipped <- c(out$skipped, rel)
        next
      }
      out$text <- c(out$text, paste0("=== FILE: ", rel, " (as text) ===\n", t, "\n"))
    }
    out$names <- c(out$names, rel)
  }
  out
}

# A request's kinds: first its task as tflspec has it (tfl_ai_requests()'s
# `type`, the request's own context: what tfl_ai_collect_answers() checks it
# as), then any other kind whose instructions file (instructions-<kind>.md)
# the request names; table when neither says
.ai_request_kind <- function(ai, request) {
  rq <- tryCatch(tflspec::tfl_ai_requests(dirname(ai)), error = function(e) NULL)
  task <- if (is.data.frame(rq) && !is.null(rq$type)) rq$type[match(request, rq$request)] else NA_character_
  txt <- .ai_kit_read(file.path(ai, "requests", paste0(request, ".md")))
  k <- c("table", "figure", "listing")
  k <- k[vapply(k, function(x) grepl(paste0("instructions-", x, ".md"), txt, fixed = TRUE), NA)]
  k <- unique(c(if (length(task) && !is.na(task) && nzchar(task)) task, k))
  if (length(k)) k else "table"
}

# The system blocks of a kind (two cached blocks)
.ai_kit_system <- function(dir, kind = "table", ttl = "5m", docs = NULL) {
  ai <- file.path(dir, "ai")
  docs <- docs %||% .ai_kit_docs(ai)
  pre <- paste(readLines(system.file("ai", "api_preamble.md", package = "tflplanner"), warn = FALSE,
                         encoding = "UTF-8"), collapse = "\n")
  line <- if (length(docs$names)) paste0(
    "\n\nThe study's documents are here too: ", paste0("`", docs$names, "`", collapse = ", "),
    ". They are inputs: use them.\n",
    if (length(docs$pdf)) paste0("Of these, ", paste0("`", vapply(docs$pdf, function(b) b$title, ""), "`",
                                                      collapse = ", "),
                                 " comes as the original PDF: a document at the start of the first message, ",
                                 "its title that path.\n")) else ""
  shared <- .ai_kit_common[file.exists(file.path(ai, .ai_kit_common))]
  common <- paste0(pre, line, "\n\n", paste0(vapply(shared, function(f) .ai_file_block(ai, f), ""), collapse = ""),
                   paste0(docs$text, collapse = ""))
  # every instructions file the request names (a request of tables and a
  # figure: both), one cached block
  ins <- paste0("instructions-", unique(kind), ".md")
  ins <- ins[file.exists(file.path(ai, ins))]
  blocks <- list(.ai_block(common, cache = TRUE, ttl = ttl))
  if (length(ins)) {
    blocks <- c(blocks, list(.ai_block(paste0(vapply(ins, function(f) .ai_file_block(ai, f), ""), collapse = ""),
                                       TRUE, ttl)))
  }
  blocks
}

# The first message of a request (its content blocks); `rework`: the person
# answered the questions, so the request's drafts are written again
.ai_kit_message <- function(dir, request, rework = FALSE, ttl = "5m", docs = NULL) {
  ai <- file.path(dir, "ai")
  docs <- docs %||% .ai_kit_docs(ai)
  rd <- function(rel) if (file.exists(file.path(ai, rel))) .ai_file_block(ai, rel) else ""
  ap <- if (file.exists(file.path(ai, "agent_prompt.md"))) .ai_kit_read(file.path(ai, "agent_prompt.md")) else ""
  txt <- paste0(ap, "\n\nIn this API run the batch is this one request: ", request,
                ". Reply as the API preamble says.\n\n",
                if (isTRUE(rework)) paste0("The person has answered the questions: `decisions.md` holds the answers ",
                                           "(source `person`). Rework this request (AGENTS.md, *Rework by each ",
                                           "request*): write its drafts again, whole, with the answers.\n\n"),
                rd("decisions.md"), rd("progress.md"), rd(file.path("requests", paste0(request, ".md"))))
  pdf <- docs$pdf
  if (length(pdf)) pdf[[length(pdf)]]$cache_control <- .ai_cache_control(ttl)
  c(pdf, list(.ai_block(txt)))
}

# -- the reply ----------------------------------------------------------------

.ai_reply_allowed <- "^(spec/outputs/[^/\\\\]+\\.ya?ml|questions-end\\.md|defaults\\.md|decisions\\.md)$"

.ai_strip_fence <- function(s) {
  m <- regmatches(s, regexec("(?s)^\\s*```[a-zA-Z]*\n(.*?)\n```\\s*$", s, perl = TRUE))[[1L]]
  if (length(m)) m[2L] else s
}

# The files of a reply: list(path, body), in order
.ai_reply_files <- function(text) {
  m <- gregexpr("(?s)<file path=\"([^\"]+)\">\\s*\n?(.*?)</file>", text, perl = TRUE)
  hits <- regmatches(text, m)[[1L]]
  lapply(hits, function(h) {
    p <- sub("(?s)^<file path=\"([^\"]+)\">.*$", "\\1", h, perl = TRUE)
    b <- sub("^<file path=\"[^\"]+\">\\s*\n?", "", h, perl = TRUE)
    b <- sub("</file>$", "", b, perl = TRUE)
    list(path = p, body = b)
  })
}

# The reply's files written into the study's ai/ (only the paths the
# preamble allows): list(written, refused, ids)
.ai_reply_save <- function(dir, text) {
  out <- list(written = character(), refused = character(), ids = character())
  for (f in .ai_reply_files(text)) {
    rel <- sub("^\\./", "", trimws(f$path))
    if (!grepl(.ai_reply_allowed, rel, perl = TRUE) || grepl("..", rel, fixed = TRUE)) {
      out$refused <- c(out$refused, rel)
      next
    }
    dest <- file.path(dir, "ai", rel)
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    writeLines(enc2utf8(sub("\\s+$", "", .ai_strip_fence(f$body))), dest, useBytes = TRUE)
    out$written <- c(out$written, rel)
    if (startsWith(rel, "spec/outputs/")) out$ids <- c(out$ids, tools::file_path_sans_ext(basename(rel)))
  }
  out
}

# The reply's questions (its <questions> YAML): a data frame (request,
# output_id, question, default), NULL for none
.ai_reply_questions <- function(text, request) {
  m <- regmatches(text, regexec("(?s)<questions>(.*?)</questions>", text, perl = TRUE))[[1L]]
  if (!length(m)) return(NULL)
  y <- tryCatch(yaml::yaml.load(.ai_strip_fence(trimws(m[2L]))), error = function(e) NULL)
  if (is.null(y) || !length(y)) return(NULL)
  if (!is.null(names(y))) y <- list(y)
  rows <- lapply(y, function(q) {
    if (!is.list(q)) q <- list(question = as.character(q))
    one <- function(v) paste(as.character(unlist(v %||% "")), collapse = ", ")
    data.frame(request = request, output_id = one(q$report), question = one(q$question),
               default = one(q$default), stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# -- the check ------------------------------------------------------------------

# The drafts of a request checked: list(level (worst: OK / WARNING / ERROR),
# levels (by id), fix (the text to send back; "" when it passes))
.ai_live_check <- function(dir, ids, request, build = FALSE) {
  have <- ids[file.exists(file.path(dir, .ai_drafts_dir, paste0(ids, ".yml")))]
  if (!length(have)) {
    return(list(level = "ERROR", levels = stats::setNames(rep("ERROR", length(ids)), ids), fix = paste0(
      "No draft was saved from your reply: each file must be written whole as ",
      "<file path=\"spec/outputs/<id>.yml\"> ... </file> (the closing tag </file>), for each of ",
      paste(ids, collapse = ", "), ". Write the drafts again in that form.")))
  }
  ck <- .ai_check_drafts(dir, build = build)
  if (is.null(ck)) {
    return(list(level = "ERROR", levels = stats::setNames(rep("ERROR", length(ids)), ids), fix = paste0(
      "The check could not read the drafts. Write each file again as valid YAML in the form of the ",
      "instructions.")))
  }
  rep <- ck$reports
  lv <- stats::setNames(rep("ERROR", length(ids)), ids)
  if (is.data.frame(rep)) {
    k <- match(ids, rep$output_id)
    lv[!is.na(k)] <- rep$level[k[!is.na(k)]]
  }
  fix <- as.list(ck$fix[intersect(names(ck$fix), ids)])
  # the agent's own draft check (what tfl_ai_run() does first): a report it
  # refuses gets its repair text, whatever tfl_check_spec() says -- this
  # request's rows only: another request that lists the same report (a
  # general one) has its own repair text, about its own reports
  col <- tryCatch(suppressMessages(suppressWarnings(tflspec::tfl_ai_collect_answers(dir))), error = function(e) NULL)
  cr <- col$reports
  if (is.data.frame(cr)) {
    mine <- if (any(cr$request %in% request)) cr$request %in% request else rep(TRUE, nrow(cr))
    # (a request's repair file is about all its reports: sent once, under
    # its first refused report, not once a report)
    sent <- character()
    for (i in which(mine & cr$output_id %in% ids & cr$status %in% "error")) {
      id <- cr$output_id[i]
      lv[[id]] <- "ERROR"
      rf <- file.path(dir, .ai_repairs_dir, paste0(cr$request[i], ".md"))
      if (file.exists(rf)) {
        if (rf %in% sent) next
        sent <- c(sent, rf)
        txt <- .ai_kit_read(rf)
      } else {
        txt <- paste0("The draft ai/spec/outputs/", id, ".yml was refused by the draft check.")
      }
      fix[[id]] <- paste(c(fix[[id]], txt), collapse = "\n\n")
    }
  }
  miss <- setdiff(ids, have)
  for (id in miss) fix[[id]] <- paste0("No draft of ", id, " was in your reply: write spec/outputs/", id, ".yml.")
  fix <- unlist(fix)
  fix <- fix[nzchar(fix)]
  worst <- if (any(lv == "ERROR")) "ERROR" else if (any(lv == "WARNING")) "WARNING" else "OK"
  list(level = worst, levels = lv, fix = if (length(fix)) paste(unique(fix), collapse = "\n\n") else "")
}

# .ai_live_check() in a child R process (processx), so a long check or build
# does not hold the app's session: list(px, out, err, t0); .ai_check_poll()
# gives NULL until it is done, then the check's list
.ai_check_start <- function(dir, ids, request, build) {
  f <- tempfile("ai-check-")
  inp <- paste0(f, "-in.rds")
  out <- paste0(f, "-out.rds")
  err <- paste0(f, "-err.txt")
  script <- paste0(f, ".R")
  opts <- options()
  saveRDS(list(dir = dir, ids = ids, request = request, build = build,
               opts = opts[grepl("^(tflspec[.]|tflplanner[.]home$)", names(opts))]), inp)
  writeLines(c(
    "a <- commandArgs(TRUE)",
    "x <- readRDS(a[1L])",
    "options(x$opts)",
    "ck <- tryCatch(utils::getFromNamespace('.ai_live_check', 'tflplanner')(x$dir, x$ids, x$request, x$build),",
    "  error = function(e) list(level = 'ERROR', levels = character(),",
    "                           fix = paste('The check stopped:', conditionMessage(e))))",
    "saveRDS(ck, a[2L])"), script)
  px <- processx::process$new(file.path(R.home("bin"), "Rscript"), c(script, inp, out),
                              env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
                              stdout = NULL, stderr = err, cleanup = TRUE)
  list(px = px, out = out, err = err, files = c(inp, out, err, script), t0 = Sys.time())
}

.ai_check_poll <- function(cj, wait = 0.25) {
  if (cj$px$is_alive()) {
    cj$px$wait(wait * 1000)
    if (cj$px$is_alive()) return(NULL)
  }
  on.exit(unlink(cj$files), add = TRUE)
  if (file.exists(cj$out)) return(readRDS(cj$out))
  e <- if (file.exists(cj$err)) utils::tail(readLines(cj$err, warn = FALSE), 3L) else character()
  list(level = "ERROR", levels = character(),
       fix = paste("The check stopped:", paste(c(e, "(no result)"), collapse = " ")))
}

# -- the log and the ledger --------------------------------------------------------

# A row of the run's usage: the study's ai/api/logs/<stamp>/usage.csv, and
# the ledger named by options(tflplanner.ai_ledger) (a CSV the API checks
# share).  Token counts and cost only: no text, no secret.
.ai_usage_log <- function(st, request, round, rep, cost) {
  row <- data.frame(time = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), run_id = st$stamp,
                    phase = getOption("tflplanner.ai_phase", "gui"), model = rep$model %||% st$conn$model,
                    effort = st$conn$effort %||% "", request = request, round = round,
                    input_tokens = rep$usage$input_tokens, cache_write_tokens = rep$usage$cache_creation_input_tokens,
                    cache_read_tokens = rep$usage$cache_read_input_tokens, output_tokens = rep$usage$output_tokens,
                    usd = sprintf("%.4f", cost), seconds = sprintf("%.1f", rep$secs %||% 0),
                    stop_reason = rep$stop_reason %||% "", note = st$conn$kind %||% "", stringsAsFactors = FALSE)
  put <- function(f) {
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    utils::write.table(row, f, sep = ",", row.names = FALSE, col.names = !file.exists(f), append = file.exists(f),
                       qmethod = "double")
  }
  if (!is.null(st$dir)) put(file.path(st$dir, "ai", "api", "logs", st$stamp, "usage.csv"))
  led <- getOption("tflplanner.ai_ledger")
  if (is.character(led) && length(led) == 1L && nzchar(led)) put(led)
  invisible(row)
}

# A reply's text kept with the run's log (ai/api/logs/<stamp>/)
.ai_run_keep <- function(st, name, text) {
  if (is.null(st$dir)) return(invisible())
  d <- file.path(st$dir, "ai", "api", "logs", st$stamp)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  writeLines(enc2utf8(text %||% ""), file.path(d, name), useBytes = TRUE)
}

# A reply's content to send back as it came, its empty (null) fields left out
.ai_drop_nulls <- function(x) {
  if (!is.list(x)) return(x)
  x <- x[!vapply(x, is.null, TRUE)]
  lapply(x, .ai_drop_nulls)
}

# -- the run's step ---------------------------------------------------------------

# A live run moved one event on: start a request's sending, look whether its
# reply is in, check its drafts.  `start` / `poll` / `check` / `secret` are
# the tests' to replace.
.ai_live_step <- function(st, start = .ai_http_start, poll = .ai_http_poll, check = .ai_live_check,
                          secret = .ai_stores()$secret) {
  r <- st$reqs
  i <- which(!r$status %in% c("ok", "warning", "error", "stopped"))[1L]
  if (is.na(i)) {
    st$running <- FALSE
    return(.ai_run_log(st, sprintf("done: $%.2f", sum(r$cost))))
  }
  q <- r$request[i]
  s <- r$status[i]
  conn <- st$conn
  max_rounds <- as.integer(conn$max_rounds %||% 2L)
  ttl <- conn$cache_ttl %||% "5m"
  ids <- trimws(strsplit(r$outputs[i], ",", fixed = TRUE)[[1L]])
  fail <- function(st, msg) {
    st$reqs$status[i] <- "error"
    st$fixes[[q]] <- c(st$fixes[[q]], sprintf("ERROR %s: %s", ids[1L], msg))
    .ai_run_log(st, sprintf("%s: %s", q, msg))
  }
  if (s %in% c("queued", "resend")) {
    if (isTRUE(st$stop_asked) && identical(s, "queued")) {
      st$reqs$status[!st$reqs$status %in% c("ok", "warning", "error")] <- "stopped"
      st$running <- FALSE
      return(.ai_run_log(st, "stopped by the user"))
    }
    budget <- suppressWarnings(as.numeric(getOption("tflplanner.ai_budget_usd", Inf)))
    if (!is.na(budget) && sum(r$cost) >= budget) {
      st$reqs$status[!st$reqs$status %in% c("ok", "warning", "error")] <- "stopped"
      st$running <- FALSE
      return(.ai_run_log(st, sprintf("stopped: the cost $%.2f reached the budget $%.2f", sum(r$cost), budget)))
    }
    if (identical(s, "queued")) {
      docs <- tryCatch(.ai_kit_docs(file.path(st$dir, "ai")), error = function(e) list())
      kind <- tryCatch(.ai_request_kind(file.path(st$dir, "ai"), q), error = function(e) "table")
      msg <- tryCatch(list(system = .ai_kit_system(st$dir, kind, ttl, docs), messages = list(list(
        role = "user", content = .ai_kit_message(st$dir, q, isTRUE(r$again[i]), ttl, docs)))),
        error = function(e) e)
      if (inherits(msg, "error")) return(fail(st, paste("the kit could not be read:", conditionMessage(msg))))
      st$convo[[q]] <- msg
      if (length(docs$skipped)) st <- .ai_run_log(st, paste("not sent (no text):", paste(docs$skipped, collapse = ", ")))
    }
    cv <- st$convo[[q]]
    req <- tryCatch(.ai_http_req(conn, .ai_body(conn, cv$system, cv$messages), secret), error = function(e) e)
    if (inherits(req, "error")) return(fail(st, .ai_redact(conditionMessage(req))))
    job <- tryCatch(start(req), error = function(e) e)
    if (inherits(job, "error")) return(fail(st, .ai_redact(conditionMessage(job), req$secrets)))
    job$secrets <- req$secrets
    st$jobs[[q]] <- job
    st$reqs$round[i] <- r$round[i] + 1L
    st$reqs$status[i] <- "sending"
    return(.ai_run_log(st, sprintf("%s round %d: sent (%s KB, %s)", q, st$reqs$round[i] - 1L,
                                   format(round(length(req$body) / 1024)), req$auth)))
  }
  if (identical(s, "retry")) {
    left <- as.numeric(difftime(st$retry_at[[q]], Sys.time(), units = "secs"))
    if (left > 0) {
      Sys.sleep(min(left, 0.25))
      return(st)
    }
    st$reqs$status[i] <- "resend"
    return(st)
  }
  if (identical(s, "sending")) {
    job <- st$jobs[[q]]
    res <- poll(job)
    if (is.null(res)) return(st)
    st$jobs[[q]] <- NULL
    rep <- .ai_reply(res, job$secrets)
    st$clock <- st$clock + (rep$secs %||% 0)
    st$reqs$secs[i] <- r$secs[i] + (rep$secs %||% 0)
    if (!isTRUE(rep$ok)) {
      # busy or failing for a while (429, 5xx, overloaded): the same request
      # again after a wait, at most 4 times; its round not counted
      n <- (st$retries[[q]] %||% 0L) + 1L
      if (.ai_retryable(rep) && n <= 4L) {
        w <- .ai_retry_wait(rep, n)
        st$retries[[q]] <- n
        st$retry_at[[q]] <- Sys.time() + w
        st$reqs$round[i] <- r$round[i] - 1L
        st$reqs$status[i] <- "retry"
        return(.ai_run_log(st, sprintf("%s: %s -- trying again in %.0f s (%d of 4)", q, rep$error, w, n)))
      }
      return(fail(st, rep$error))
    }
    u <- rep$usage
    pr <- .ai_prices_of(conn)
    cost <- .ai_cost(u, pr, ttl)
    st$reqs$input[i] <- r$input[i] + u$input_tokens
    st$reqs$cache[i] <- r$cache[i] + u$cache_read_input_tokens + u$cache_creation_input_tokens
    st$reqs$output[i] <- r$output[i] + u$output_tokens
    st$reqs$cost[i] <- r$cost[i] + cost
    .ai_usage_log(st, q, r$round[i] - 1L, rep, cost)
    .ai_run_keep(st, sprintf("%s-round%d-reply.txt", q, r$round[i] - 1L), rep$text)
    saved <- .ai_reply_save(st$dir, rep$text)
    for (id in saved$ids) {
      st$drafts[[id]] <- paste(readLines(file.path(st$dir, .ai_drafts_dir, paste0(id, ".yml")), warn = FALSE,
                                         encoding = "UTF-8"), collapse = "\n")
    }
    qs <- .ai_reply_questions(rep$text, q)
    if (!is.null(qs)) {
      st$questions <- rbind(st$questions, qs)
      st$reqs$questions[i] <- nrow(qs) + if (is.na(r$questions[i])) 0L else r$questions[i]
    } else if (is.na(st$reqs$questions[i])) st$reqs$questions[i] <- 0L
    st$convo[[q]]$messages <- c(st$convo[[q]]$messages, list(list(role = "assistant", content = .ai_drop_nulls(rep$content))))
    st <- .ai_run_log(st, sprintf("%s round %d: reply in %.0f s, %s tokens out, $%.3f; files %s%s", q,
                                  r$round[i] - 1L, rep$secs %||% 0, format(u$output_tokens, big.mark = ","), cost,
                                  if (length(saved$written)) paste(saved$written, collapse = ", ") else "none",
                                  if (length(saved$refused)) paste0(" (refused: ", paste(saved$refused, collapse = ", "), ")")
                                  else ""))
    if (rep$stop_reason %in% c("refusal", "max_tokens")) return(fail(st, paste("stopped:", rep$stop_reason)))
    st$reqs$status[i] <- "checking"
    return(st)
  }
  if (identical(s, "checking")) {
    build <- isTRUE(st$build)
    if (identical(check, .ai_live_check) && isTRUE(getOption("tflplanner.ai_check_child", TRUE))) {
      # tflspec's check (and build) in a child R: the app's session goes on
      cj <- st$checkjobs[[q]]
      if (is.null(cj)) {
        st$checkjobs[[q]] <- .ai_check_start(st$dir, ids, q, build)
        return(st)
      }
      ck <- .ai_check_poll(cj)
      if (is.null(ck)) return(st)
      st$checkjobs[[q]] <- NULL
      st$clock <- st$clock + as.numeric(difftime(Sys.time(), cj$t0, units = "secs"))
    } else {
      t0 <- Sys.time()
      ck <- tryCatch(check(st$dir, ids, q, build), error = function(e) {
        list(level = "ERROR", levels = character(), fix = paste("The check stopped:", conditionMessage(e)))
      })
      st$clock <- st$clock + as.numeric(difftime(Sys.time(), t0, units = "secs"))
    }
    if (!nzchar(ck$fix)) {
      st$reqs$status[i] <- if (identical(ck$level, "WARNING")) "warning" else "ok"
      return(.ai_run_log(st, sprintf("%s: check %s", q, ck$level)))
    }
    st$fixes[[q]] <- c(st$fixes[[q]], sprintf("%s %s: %s", ck$level, paste(ids, collapse = ", "), ck$fix))
    if (r$round[i] <= max_rounds) {
      st$convo[[q]]$messages <- c(st$convo[[q]]$messages, list(list(role = "user", content = list(.ai_block(ck$fix)))))
      .ai_run_keep(st, sprintf("%s-round%d-sent.txt", q, r$round[i]), ck$fix)
      st$reqs$status[i] <- "resend"
      return(.ai_run_log(st, sprintf("%s round %d: check %s -> fix text sent", q, r$round[i] - 1L, ck$level)))
    }
    st$reqs$status[i] <- if (identical(ck$level, "WARNING")) "warning" else "error"
    return(.ai_run_log(st, sprintf("%s: check %s after %d resends", q, ck$level, max_rounds)))
  }
  st
}
