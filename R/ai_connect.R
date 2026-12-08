# ============================================================================
#  The AI connections and the API's sending (screens prototype, 2026-12-01)
# ----------------------------------------------------------------------------
#  A connection: a named way to reach an AI, kept per person (.ai_stores()'s
#  person store, never a key): an API (Claude's platforms, or another place
#  that takes the Messages API's shape) or an agent (VS Code + GitHub
#  Copilot, ...).  The study names one (study.yml's ai: connection); its
#  kind decides step 2.
#
#  The API is called by a live run (R/ai_api_run.R, R/ai_http.R: Anthropic
#  API and Amazon Bedrock).  Mock mode (.ai_mock_on(), and a run with no
#  study folder): .ai_mock_messages() stands for the Messages endpoint --
#  canned drafts, questions and token counts, so the progress, the log and
#  the cost move -- and no key is read.
# ============================================================================

# The kinds: id, group (api / agent), the label (English, tr()), tested
# (formally supported), and for an API its fields and auth choices
.ai_conn_kinds <- function() {
  data.frame(
    id = c("anthropic", "bedrock", "vertex", "foundry", "aws_platform", "other_api",
           "vscode_copilot", "copilot_app", "claude_app", "codex", "other_agent"),
    group = c(rep("api", 6L), rep("agent", 5L)),
    label = c("Anthropic API", "Amazon Bedrock", "Google Cloud Vertex AI", "Microsoft Foundry",
              "Claude Platform on AWS", "Other (entered by hand)",
              "VS Code + GitHub Copilot", "GitHub Copilot app", "Claude app (Claude Code)", "Codex",
              "Other agent"),
    tested = c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, TRUE, FALSE, FALSE),
    stringsAsFactors = FALSE)
}

.ai_kind_group <- function(kind) {
  k <- .ai_conn_kinds()
  g <- k$group[match(kind, k$id)]
  if (length(g) != 1L || is.na(g)) "agent" else g
}

# The fields an API kind uses (the others are not shown)
.ai_kind_fields <- function(kind) {
  switch(kind,
         anthropic = c("endpoint"),
         bedrock = c("region", "endpoint"),
         vertex = c("region", "project"),
         foundry = c("endpoint"),
         aws_platform = c("region"),
         other_api = c("endpoint"),
         character())
}

# The auth methods a kind can use (the first its default)
.ai_kind_auths <- function(kind) {
  switch(kind,
         anthropic = "api_key",
         bedrock = c("aws", "api_key"),
         vertex = "gcp_adc",
         foundry = c("entra", "api_key"),
         aws_platform = c("aws", "api_key"),
         other_api = c("api_key", "none"),
         character())
}

# The models offered (typed freely; these are suggestions)
.ai_kind_models <- function(kind) {
  switch(kind,
         anthropic = , aws_platform = , foundry = , vertex = c("claude-opus-5-5", "claude-sonnet-5-5", "claude-haiku-5-5"),
         # (Bedrock: an inference profile id -- global., or a geography's us. eu.
         # jp. au. -- as a model's base id alone fails in most regions)
         bedrock = c("global.anthropic.claude-opus-5-5", "global.anthropic.claude-sonnet-5-5",
                     "global.anthropic.claude-haiku-5-5", "jp.anthropic.claude-opus-5-5",
                     "jp.anthropic.claude-haiku-5-5"),
         character())
}

# The file an agent reads first (the kit itself stays ai/AGENTS.md)
.ai_kind_instructions <- function(kind) {
  switch(kind,
         vscode_copilot = , copilot_app = ".github/copilot-instructions.md",
         claude_app = "CLAUDE.md",
         codex = "AGENTS.md",
         "AGENTS.md")
}

# Built-in prices (USD per million tokens) of the Anthropic API's models:
# input, output, cache read; a cache write is 1.25 x input (5 minutes) or
# 2 x input (1 hour)
.ai_prices_builtin <- list(
  `claude-opus-5-5` = c(input = 4, output = 20, cache_read = 0.20),
  `claude-sonnet-5-5` = c(input = 2, output = 10, cache_read = 0.10),
  `claude-haiku-5-5` = c(input = 0.10, output = 0.50, cache_read = 0.01))

.ai_prices_of <- function(conn) {
  p <- conn$prices
  if (is.list(p) && length(p) && all(c("input", "output") %in% names(p)) &&
      !is.null(p$input) && !is.na(as.numeric(p$input))) {
    out <- c(input = as.numeric(p$input), output = as.numeric(p$output),
             cache_read = as.numeric(p$cache_read %||% (as.numeric(p$input) / 10)))
    return(out)
  }
  m <- sub("^[a-z]+\\.anthropic\\.|^anthropic\\.", "", conn$model %||% "")
  .ai_prices_builtin[[m]] %||% .ai_prices_builtin[["claude-opus-5-5"]]
}

# A new connection of a kind, with the defaults
.ai_conn_new <- function(name, kind = "anthropic") {
  if (identical(.ai_kind_group(kind), "agent")) {
    return(list(name = name, kind = kind, instructions = .ai_kind_instructions(kind)))
  }
  auth <- .ai_kind_auths(kind)[1L]
  list(name = name, kind = kind, endpoint = "", region = "", project = "", auth = auth,
       key_env = if (identical(auth, "api_key")) "ANTHROPIC_API_KEY" else "",
       aws_profile = "", model = .ai_kind_models(kind)[1L] %||% "", effort = "medium",
       cache_ttl = "5m", max_tokens = 32000L,
       prices = if (identical(kind, "anthropic")) list() else
         list(input = 4, output = 20, cache_read = 0.2))
}

# The person's connections (a list of lists), from the person store
.ai_conns <- function(stores = .ai_stores()) {
  x <- stores$person$get("connections")
  if (!is.list(x)) return(list())
  Filter(function(c) is.list(c) && length(c$name) == 1L && nzchar(c$name), x)
}

.ai_conns_write <- function(conns, stores = .ai_stores()) {
  stores$person$set("connections", unname(conns))
}

.ai_conn_get <- function(name, conns = .ai_conns()) {
  if (is.null(name) || !length(name) || !nzchar(name)) return(NULL)
  for (c in conns) if (identical(c$name, name)) return(c)
  NULL
}

# The study's connection's name (study.yml's ai: connection), or ""
.ai_study_conn <- function(dir, stores = .ai_stores()) {
  if (is.null(dir)) return("")
  v <- tryCatch(stores$study$get(dir, "connection"), error = function(e) NULL)
  if (is.character(v) && length(v) == 1L) v else ""
}

# -- the mock Messages endpoint ----------------------------------------------
# body: list(request, outputs, round, chars, system_tokens, ttl, max_tokens).
# Gives what the Messages API gives back, in its shape: list(id, model,
# content = list(list(type = "text", text)), stop_reason, usage =
# list(input_tokens, cache_creation_input_tokens, cache_read_input_tokens,
# output_tokens)), plus the questions the draft carries (`questions`, the
# prototype's: parsed from the text in the real one).
.ai_mock_messages <- function(body) {
  h <- sum(utf8ToInt(body$request %||% "x"))
  first <- isTRUE(body$first)
  sys <- body$system_tokens %||% 60000L
  ins <- as.integer(round((body$chars %||% 12000) / 3)) + if (isTRUE(body$round > 1L)) 800L else 0L
  out <- 6000L + (h %% 7L) * 1100L
  ids <- body$outputs %||% character()
  meta <- body$meta
  drafts <- vapply(ids, function(id) {
    k <- if (is.data.frame(meta)) match(id, meta$output_id) else NA
    title <- if (!is.na(k)) meta$title[k] else .ai_mock_title(id)
    pop <- if (!is.na(k)) .ai_pop_code(meta$population[k]) else "SAF"
    type <- if (!is.na(k) && nzchar(meta$type[k])) tolower(meta$type[k]) else "table"
    paste0("output_id: ", id, "\n", "type: ", type, "\n", "title: \"", title, "\"\n",
           if (nzchar(pop)) paste0("population: ", pop, "\n"), "data:\n  adsl: ADSL\n",
           "content:\n  - plan_summary(vars = c(AGE, SEX, RACE))\n")
  }, "")
  q <- .ai_mock_questions(body$request, ids, body$round)
  list(id = sprintf("msg_mock_%s_%d", body$request, body$round %||% 1L), model = body$model %||% "",
       content = list(list(type = "text", text = paste(drafts, collapse = "---\n"))),
       stop_reason = "end_turn",
       usage = list(input_tokens = ins,
                    cache_creation_input_tokens = if (first) sys else 0L,
                    cache_read_input_tokens = if (first) 0L else sys,
                    output_tokens = out),
       drafts = as.list(drafts), questions = q)
}

# A request's reports as its file lists them (ai/requests/<request>.md:
# "- <id> (...); title: ...; population: ...; Type: ..."): output_id, title,
# population, type; NULL when the file says nothing
.ai_request_meta <- function(dir, request) {
  if (is.null(dir)) return(NULL)
  f <- file.path(dir, "ai", "requests", paste0(request, ".md"))
  if (!file.exists(f)) return(NULL)
  x <- grep("^- [0-9A-Za-z.]+ \\(.*; title: ", readLines(f, warn = FALSE, encoding = "UTF-8"), value = TRUE)
  if (!length(x)) return(NULL)
  part <- function(key) {
    out <- rep("", length(x))
    has <- grepl(paste0("; ", key, ": "), x)
    out[has] <- sub(paste0("^.*?; ", key, ": ([^;]+).*$"), "\\1", x[has], perl = TRUE)
    trimws(out)
  }
  data.frame(output_id = sub("^- ([^ ]+) .*", "\\1", x), title = part("title"),
             population = part("population"), type = part("Type"), stringsAsFactors = FALSE)
}

# An analysis set's id from its name (the mock's; the real one reads study_facts.md)
.ai_pop_code <- function(name) {
  map <- c(`safety analysis set` = "SAF", `full analysis set` = "FAS", `intent-to-treat` = "ITT",
           `enrolled set` = "ENRL", `efficacy analysis set` = "EFF")
  v <- map[tolower(trimws(name %||% ""))]
  if (is.na(v)) "" else unname(v)
}

.ai_mock_title <- function(id) {
  titles <- c("Demographics", "Disposition", "TEAE by SOC/PT", "Lab summary", "Vital signs",
              "KM plot", "Exposure", "Medical history", "Concomitant medications")
  titles[(sum(utf8ToInt(id)) %% length(titles)) + 1L]
}

# The questions a mock reply carries (the first round only, some requests)
.ai_mock_questions <- function(request, ids, round) {
  if (isTRUE(round > 1L) || !length(ids)) return(NULL)
  bank <- list(
    c("Which analysis set is used?", "SAF"),
    c("How many decimals for the lab values?", "the template's"),
    c("Are subjects with no post-baseline value counted?", "No"),
    c("Is Total shown as a column?", "Yes"))
  k <- sum(utf8ToInt(request)) %% 5L
  if (k >= length(bank)) return(NULL)
  # (one bucket asks several: a request can ask more than one question)
  b <- if (k == 1L) list(bank[[2L]], bank[[1L]], c("Which visits are shown?", "Scheduled visits only")) else
    list(bank[[k + 1L]])
  data.frame(request = request, output_id = ids[1L], question = vapply(b, `[`, "", 1L),
             default = vapply(b, `[`, "", 2L), stringsAsFactors = FALSE)
}

# The mock chat about one question
.ai_mock_chat <- function(question, text) {
  list(text = "(mock) The request's shell names no population; the SAP's section 9 uses the safety set for this kind of report, so the draft took the default. If the efficacy set is meant, answer it here.", # nolint: line_length_linter.
       usage = list(input_tokens = 220L + nchar(text), cache_read_input_tokens = 61000L,
                    cache_creation_input_tokens = 0L, output_tokens = 140L))
}

# A reply's cost (USD)
.ai_cost <- function(usage, prices, ttl = "5m") {
  cw <- prices[["input"]] * if (identical(ttl, "1h")) 2 else 1.25
  (usage$input_tokens * prices[["input"]] + usage$cache_creation_input_tokens * cw +
     usage$cache_read_input_tokens * prices[["cache_read"]] + usage$output_tokens * prices[["output"]]) / 1e6
}

# What sending `chars` (the requests') would cost: tokens (shown 1.5 x the
# characters' estimate, which ran low) and a low / high cost (one round,
# every round)
.ai_estimate <- function(chars, conn, system_tokens = 60000L, depth = NULL) {
  n <- length(chars)
  if (!n) return(list(n = 0L, tokens = 0, low = 0, high = 0))
  pr <- .ai_prices_of(conn)
  # (the review depth: what tflplanner runs and sends back grows the input,
  # about 15% a level, the mean of the kinds' levels)
  lv <- suppressWarnings(as.numeric(depth))
  grow <- 1 + 0.15 * if (length(lv) && any(!is.na(lv))) mean(lv, na.rm = TRUE) else 0
  ins <- grow * 1.5 * chars / 3
  one <- function(i, first) {
    .ai_cost(list(input_tokens = ins[i], cache_creation_input_tokens = if (first) system_tokens else 0,
                  cache_read_input_tokens = if (first) 0 else system_tokens, output_tokens = 9000),
             pr, conn$cache_ttl %||% "5m")
  }
  low <- sum(vapply(seq_len(n), function(i) one(i, i == 1L), 0))
  rounds <- 1L + as.integer(conn$max_rounds %||% 2L)
  list(n = n, tokens = sum(ins) + n * system_tokens, low = low,
       high = low + (rounds - 1L) * sum(vapply(seq_len(n), function(i) one(i, FALSE), 0)))
}

# -- the run: requests sent one by one, checked, fixed, sent again -----------
# The state: reqs (a row a request), log, questions, fixes, drafts, clock.
# .ai_run_step() moves it one event on (the app calls it on a timer; the
# real one runs in another R process).

.ai_run_new <- function(req, conn, dir = NULL, live = !is.null(dir) && !.ai_mock_on()) {
  n <- nrow(req)
  st <- list(
    reqs = data.frame(request = req$request, outputs = req$outputs, chars = req$chars,
                      status = rep("queued", n), round = rep(0L, n), questions = rep(NA_integer_, n),
                      input = 0L, cache = 0L, output = 0L, cost = 0, secs = 0, outcome_i = 0L,
                      stringsAsFactors = FALSE),
    log = character(), questions = NULL, fixes = list(), drafts = list(),
    clock = 0, running = TRUE, stop_asked = FALSE, conn = conn,
    started = Sys.time(), dir = dir,
    meta = if (!is.null(dir)) do.call(rbind, lapply(req$request, function(q) .ai_request_meta(dir, q))),
    stamp = format(Sys.time(), "%Y%m%d-%H%M"),
    # (a live run: the API itself, R/ai_api_run.R; each request's
    # conversation, its reply's job; the drafts built when the study's review
    # depth asks for more than the check)
    live = isTRUE(live), convo = list(), jobs = list(), retries = list(), retry_at = list(), checkjobs = list(),
    build = isTRUE(live) && !is.null(dir) && .ai_run_build(dir))
  st$reqs$again <- rep(FALSE, n)
  st
}

# Whether a live run builds the drafts it checks: the study's review depth
# (ai: review) above 0 for any kind
.ai_run_build <- function(dir) {
  lv <- tryCatch(.ai_review_read(dir), error = function(e) .ai_review_default)
  any(suppressWarnings(as.integer(lv)) >= 1L, na.rm = TRUE)
}

# The canned outcomes of a request's rounds (the check after each)
.ai_mock_outcomes <- function(request) {
  switch(as.character(sum(utf8ToInt(request)) %% 4L),
         `0` = "ok",
         `1` = c("warning", "ok"),
         `2` = c("error", "warning", "warning"),
         "ok")
}

.ai_run_log <- function(st, msg) {
  t0 <- st$started + st$clock
  st$log <- c(st$log, paste(format(t0, "%H:%M:%S"), msg))
  if (!is.null(st$dir)) {
    d <- file.path(st$dir, "ai", "api", "logs", st$stamp)
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    cat(paste(format(t0, "%H:%M:%S"), msg), "\n", file = file.path(d, "run.log"), append = TRUE, sep = "")
  }
  st
}

.ai_run_step <- function(st, send = .ai_mock_messages) {
  if (!isTRUE(st$running)) return(st)
  if (isTRUE(st$live)) return(.ai_live_step(st))
  r <- st$reqs
  i <- which(!r$status %in% c("ok", "warning", "error", "stopped"))[1L]
  if (is.na(i)) {
    st$running <- FALSE
    return(.ai_run_log(st, "done"))
  }
  q <- r$request[i]
  s <- r$status[i]
  max_rounds <- as.integer(st$conn$max_rounds %||% 2L)
  if (s %in% c("queued", "resend")) {
    if (isTRUE(st$stop_asked) && identical(s, "queued")) {
      st$reqs$status[!st$reqs$status %in% c("ok", "warning", "error")] <- "stopped"
      st$running <- FALSE
      return(.ai_run_log(st, "stopped by the user"))
    }
    st$reqs$round[i] <- r$round[i] + 1L
    st$reqs$status[i] <- "sending"
    return(.ai_run_log(st, sprintf("%s round %d: sent%s", q, st$reqs$round[i] - 1L,
                                   if (sum(st$reqs$round) > 1L) " (system cached)" else "")))
  }
  if (identical(s, "sending")) {
    ids <- trimws(strsplit(r$outputs[i], ",", fixed = TRUE)[[1L]])
    first <- sum(st$reqs$input > 0L) == 0L && r$round[i] == 1L
    res <- send(list(request = q, outputs = ids, round = r$round[i], chars = r$chars[i], first = first,
                     model = st$conn$model, ttl = st$conn$cache_ttl, max_tokens = st$conn$max_tokens,
                     meta = st$meta))
    u <- res$usage
    secs <- 40 + (sum(utf8ToInt(q)) %% 50)
    st$clock <- st$clock + secs
    st$reqs$input[i] <- r$input[i] + u$input_tokens
    st$reqs$cache[i] <- r$cache[i] + u$cache_read_input_tokens + u$cache_creation_input_tokens
    st$reqs$output[i] <- r$output[i] + u$output_tokens
    st$reqs$cost[i] <- r$cost[i] + .ai_cost(u, .ai_prices_of(st$conn), st$conn$cache_ttl %||% "5m")
    st$reqs$secs[i] <- r$secs[i] + secs
    for (k in names(res$drafts)) st$drafts[[k]] <- res$drafts[[k]]
    if (!is.null(res$questions)) {
      old <- st$questions
      qs <- res$questions
      st$questions <- rbind(old, qs)
      st$reqs$questions[i] <- nrow(qs)
    } else if (is.na(st$reqs$questions[i])) st$reqs$questions[i] <- 0L
    st$reqs$status[i] <- "checking"
    return(.ai_run_log(st, sprintf("%s round %d: reply %s tokens out", q, r$round[i] - 1L,
                                   format(u$output_tokens, big.mark = ","))))
  }
  if (identical(s, "checking")) {
    oc <- .ai_mock_outcomes(q)
    k <- min(r$round[i], length(oc))
    lv <- oc[k]
    st$clock <- st$clock + 6
    if (!identical(lv, "ok") && r$round[i] <= max_rounds) {
      ids <- trimws(strsplit(r$outputs[i], ",", fixed = TRUE)[[1L]])
      fix <- sprintf("%s %s: %s", toupper(lv), ids[1L],
                     if (identical(lv, "error")) "content: plan_summary() has no argument 'by_var' (did you mean 'by'?)"
                     else "digits: the lab values' decimals are not set (format: digits)")
      st$fixes[[q]] <- c(st$fixes[[q]], fix)
      st$reqs$status[i] <- "resend"
      return(.ai_run_log(st, sprintf("%s round %d: check %s -> fix text sent", q, r$round[i] - 1L, toupper(lv))))
    }
    st$reqs$status[i] <- lv
    return(.ai_run_log(st, sprintf("%s: check %s", q, toupper(lv))))
  }
  st
}

# Run every step at once (the tests; a screen that wants the end state)
.ai_run_all <- function(st, send = .ai_mock_messages, max = 500L) {
  for (k in seq_len(max)) {
    if (!isTRUE(st$running)) break
    st <- .ai_run_step(st, send)
  }
  st
}

# A run's numbers: done / all, cost, elapsed seconds, questions (answered)
.ai_run_sum <- function(st, answered = 0L) {
  r <- st$reqs
  list(done = sum(r$status %in% c("ok", "warning", "error")), n = nrow(r), cost = sum(r$cost),
       secs = st$clock, ok = sum(r$status == "ok"), failed = sum(r$status %in% c("warning", "error")),
       questions = if (is.null(st$questions)) 0L else nrow(st$questions))
}

# The run as the check's result (step 3's table reads it): what
# .ai_collect() gives, its reports from the run's rows
.ai_run_collected <- function(st) {
  r <- st$reqs
  rows <- lapply(seq_len(nrow(r)), function(i) {
    ids <- trimws(strsplit(r$outputs[i], ",", fixed = TRUE)[[1L]])
    data.frame(output_id = ids, request = r$request[i],
               status = switch(r$status[i], ok = "ok", warning = "warning", error = "error", "no answer"),
               first = if (r$status[i] %in% c("warning", "error")) {
                 f <- st$fixes[[r$request[i]]]
                 sub("^[A-Z]+ [^:]+: ", "", f[length(f)])
               } else NA_character_,
               file = NA_character_, repair = NA_character_, rounds = r$round[i],
               questions = sum(!is.null(st$questions) & st$questions$output_id %in% ids),
               stringsAsFactors = FALSE)
  })
  rep <- do.call(rbind, rows)
  # (a report in two requests -- the conventions' and its own -- once: its own, the later)
  rep <- rep[!duplicated(rep$output_id, fromLast = TRUE), , drop = FALSE]
  rownames(rep) <- NULL
  lv <- c(ok = "OK", warning = "WARNING", error = "ERROR", `no answer` = "no draft")
  list(reports = rep, confirm = NULL, time = st$started + st$clock,
       checks = list(reports = data.frame(output_id = rep$output_id, level = unname(lv[rep$status]),
                                          stringsAsFactors = FALSE), fix = list()))
}

# The answers written into ai/decisions.md, in the kit's form (one line a
# decision: "- D<n> [<scope>] <topic>: <the decision> (<source>)").  The
# file's other lines are kept; the screen's own lines (source "person, Q<k>")
# are written again.
.ai_decisions_write <- function(dir, qs) {
  if (is.null(qs) || !nrow(qs)) return(invisible(FALSE))
  f <- file.path(dir, "ai", "decisions.md")
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  old <- if (file.exists(f)) readLines(f, warn = FALSE, encoding = "UTF-8") else c("# Decisions", "")
  old <- old[!grepl("\\(person, Q[0-9]+\\)$", old)]
  n <- suppressWarnings(as.integer(sub("^- D([0-9]+) .*", "\\1", grep("^- D[0-9]+ ", old, value = TRUE))))
  n0 <- if (length(n) && any(!is.na(n))) max(n, na.rm = TRUE) else 0L
  done <- which(qs$keep | nzchar(trimws(qs$answer)))
  new <- vapply(seq_along(done), function(j) {
    i <- done[j]
    sprintf("- D%d [%s] %s: %s (person, Q%d)", n0 + j, qs$output_id[i], qs$question[i],
            if (isTRUE(qs$keep[i])) qs$default[i] else trimws(qs$answer[i]), i)
  }, "")
  while (length(old) && !nzchar(old[length(old)])) old <- old[-length(old)]
  writeLines(enc2utf8(c(old, "", new)), f, useBytes = TRUE)
  invisible(TRUE)
}

# The decisions in ai/decisions.md (its "- D<n>" lines): id, scope, text
.ai_decisions_read <- function(dir) {
  if (is.null(dir)) return(NULL)
  f <- file.path(dir, "ai", "decisions.md")
  if (!file.exists(f)) return(NULL)
  x <- grep("^- D[0-9]+ ", readLines(f, warn = FALSE, encoding = "UTF-8"), value = TRUE)
  if (!length(x)) return(NULL)
  scope <- ifelse(grepl("^- D[0-9]+ \\[", x), sub("^- D[0-9]+ \\[([^]]*)\\].*", "\\1", x), "all")
  data.frame(id = sub("^- (D[0-9]+) .*", "\\1", x), scope = scope,
             text = sub("^- D[0-9]+ (\\[[^]]*\\] )?", "", x), stringsAsFactors = FALSE)
}

# The requests an answer changes (the answer differs from the default)
.ai_changed_requests <- function(qs) {
  if (is.null(qs) || !nrow(qs)) return(character())
  ch <- !qs$keep & nzchar(trimws(qs$answer)) & trimws(qs$answer) != qs$default
  unique(qs$request[ch])
}

# An agent's files in the study: the kit (ai/AGENTS.md) and the file the
# agent reads first (a short pointer to the kit)
.ai_conn_agent_files <- function(dir, conn) {
  f <- conn$instructions %||% .ai_kind_instructions(conn$kind)
  list(kit = file.exists(file.path(dir, "ai", "AGENTS.md")),
       file = f, pointer = identical(f, "ai/AGENTS.md") || file.exists(file.path(dir, f)))
}

.ai_pointer_text <- "Read ai/AGENTS.md first and follow it: it is this study's AI kit."

.ai_pointer_write <- function(dir, conn) {
  f <- file.path(dir, conn$instructions %||% .ai_kind_instructions(conn$kind))
  if (file.exists(f)) return(invisible(FALSE))
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  writeLines(.ai_pointer_text, f)
  invisible(TRUE)
}

# The agent's prompt for the requests ticked: when not every request is,
# a line naming them (the agent does only those)
.ai_prompt_only <- function(prompt, all, ticked) {
  tk <- intersect(all, ticked %||% character())
  if (!length(all) || setequal(tk, all) || !length(tk)) return(prompt)
  paste0(prompt, "\n\nProcess only these requests, in this order: ", paste(tk, collapse = ", "), ".")
}
