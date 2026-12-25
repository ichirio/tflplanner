# ============================================================================
#  "Talk it over with the AI" (spec 6-6-6-8, 6-6-6-8-1 to 6-6-6-8-7): what is
#  left of a study's AI drafts -- the AI's questions, the check's ERRORs and
#  WARNINGs --, one item at a time, each with its talk
# ============================================================================
#
#  An item is a question (R/ai_api_ask.R: "<request>:Q2") or one finding of
#  the last check ("finding:<report>:<hash of its text>").  Both are talked
#  about by the same code (tfl_ai_api_ask() and its process): only what is
#  sent and what a reply may hold differ.  A finding's reply may hold the
#  whole draft changed: it is kept in the talk's file with the md5 of the
#  draft it was made from, and written only by tfl_ai_talk_adopt().
#
#  The talk's file (ai/api/ask-*.yml, ai/api/talk-*.yml): the item's text,
#  turns, asking, error; `adopted` (the turn taken, when, what the check said
#  after), `left` (the reason to leave it as it is, when, the draft's md5).

# ---- the items ----------------------------------------------------------------

.ai_talk_key <- function(id, text) sprintf("finding:%s:%s", id, .ai_api_ask_hash(text))

# The last check's findings an AI could mend: item, level, output_id, text;
# `old` whether a draft has changed since that check
.ai_talk_findings <- function(study_dir) {
  none <- data.frame(item = character(), level = character(), output_id = character(), text = character(),
                     stringsAsFactors = FALSE)
  f <- .ai_check_keep_file(study_dir)
  x <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL)
  co <- if (is.list(x)) x$collected
  if (!is.list(co)) return(list(rows = none, state = "none"))
  p <- co$checks$problems
  rows <- none
  if (is.data.frame(p) && nrow(p)) {
    p <- p[!is.na(p$output_id) & p$level %in% c("error", "warning"), , drop = FALSE]
    where <- ifelse(is.na(p$item) | !nzchar(p$item), p$part, paste0(p$part, ", ", p$item))
    rows <- data.frame(item = character(nrow(p)), level = p$level, output_id = p$output_id,
                       text = paste0(where, ": ", p$message), stringsAsFactors = FALSE)
  }
  # (a draft that does not read: the collect's own words)
  r <- co$reports
  r <- r[r$status %in% c("error", "warning") & !r$output_id %in% rows$output_id & !is.na(r$first), , drop = FALSE]
  r <- r[!vapply(seq_len(nrow(r)), function(i) identical(r$first[i], .ai_other_error_text(r$request[i])), NA), , drop = FALSE]
  if (nrow(r)) {
    rows <- rbind(rows, data.frame(item = "", level = r$status, output_id = r$output_id,
                                   text = ifelse(is.na(r$problems_text), r$first, r$problems_text),
                                   stringsAsFactors = FALSE))
  }
  rows <- unique(rows)
  rows$item <- vapply(seq_len(nrow(rows)), function(i) .ai_talk_key(rows$output_id[i], rows$text[i]), "")
  rows <- rows[!duplicated(rows$item), , drop = FALSE]
  list(rows = rows, state = if (identical(x$sig, .ai_check_sig(study_dir))) "now" else "old")
}

# The md5 of the drafts an item is about: what "leave it as it is" was said of
.ai_talk_drafts_md5 <- function(study_dir, ids) {
  f <- .ai_api_fix_draft(study_dir, sort(ids))
  paste(ifelse(file.exists(f), unname(tools::md5sum(f)), "-"), collapse = " ")
}
.ai_talk_cost <- function(talk) {
  sum(vapply(talk$turns, function(x) as.numeric(x$cost_usd %||% 0), 0))
}
# (a reason holds while the draft is the one it was said of)
.ai_talk_left <- function(study_dir, talk, ids) {
  !is.null(talk$left) && identical(talk$left$drafts, .ai_talk_drafts_md5(study_dir, ids))
}

#' What is left of a study's AI drafts, one item at a time
#'
#' The AI's questions ([tfl_ai_api_questions()]) and the ERRORs and WARNINGs
#' of the last check of the drafts, as one list, and the talk with the AI
#' about each (spec 6-6-6-8).  `tfl_ai_talk_items()` lists them: the
#' questions that need an answer, the ERRORs, the WARNINGs, the other
#' questions.  `tfl_ai_talk()` sends one message about an item and gives the
#' reply; it writes nothing but the talk's own file under `ai/api/`.  A
#' reply may propose an answer (a question) or the draft changed (a finding).
#' `tfl_ai_talk_get()` reads a talk, with the proposal as the differences to
#' the present draft.  `tfl_ai_talk_adopt()` takes the proposal: the answer
#' goes into `ai/decisions.md` ([tfl_ai_api_answer()]); the draft is
#' replaced, the one before kept in `ai/.backup/<stamp>/`, and that report
#' checked at once.  A draft changed since the proposal was made is never
#' replaced.  `tfl_ai_talk_leave()` closes an item as it is, with the reason;
#' it comes back when the draft or the item's text changes.  An ERROR cannot
#' be left.
#'
#' @param study_dir The study folder.
#' @param item An item, as `tfl_ai_talk_items()` names it.
#' @param text Your message; `NULL` asks for an explanation.
#' @param connection The connection's name; `NULL`: the study's.
#' @param dry_run `TRUE`: nothing is sent, the estimate is returned (a list:
#'   `tokens`, `shared`).
#' @param reason Why the item stays as it is; `NULL` takes that back.
#' @return `tfl_ai_talk_items()`: a data frame, a row an item: `item`, `kind`
#'   (`"needed"`: a question a draft waits for, `"error"`, `"warning"`,
#'   `"question"`), `request`, `output_id`, `short`, `text`, `done`, `how`
#'   (`"answered"`, `"mended"`, `"left"`; `NA` while it is left to do), `by`
#'   (of a finding that went with another's mending: that one's text),
#'   `cost_usd`; its attribute `check` says whether the check is of the
#'   present drafts (`"now"`, `"old"`, `"none"`).
#'   `tfl_ai_talk()`: invisibly, as [tfl_ai_api_ask()], with `proposal`.
#'   `tfl_ai_talk_get()`: a list: `turns`, `asking`, `error`, `cost_usd`,
#'   `left`, `adopted` and `proposal` (`NULL`, or a list: `turn`, `kind`
#'   `"answer"` or `"draft"`, `answer`, `diff`, `old` -- whether the draft
#'   has changed since).
#'   `tfl_ai_talk_adopt()`: invisibly, a list: `kind`, and of a draft `level`
#'   (the check's, of the report), `gone` (whether the finding is) and `first`.
#' @seealso [tfl_ai_api_ask()], [tfl_ai_api_start()] (its `fix`).
#' @examples
#' \dontrun{
#' tfl_ai_talk_items("study")
#' # sends a message (with your key; it costs)
#' tfl_ai_talk("study", tfl_ai_talk_items("study")$item[1])
#' tfl_ai_talk_adopt("study", tfl_ai_talk_items("study")$item[1])
#' }
#' @export
tfl_ai_talk_items <- function(study_dir) {
  ids <- .ai_api_request_ids(study_dir)
  req_of <- function(id) c(names(ids)[vapply(ids, function(x) id %in% x, NA)], NA_character_)[1L]
  row <- function(item, kind, request, output_id, short, text, how, talk, by = NA_character_) {
    data.frame(item = item, kind = kind, request = request, output_id = output_id,
               short = tflspec::.ai_one_line(short), text = text, done = !is.na(how), how = how, by = by,
               cost_usd = .ai_talk_cost(talk), stringsAsFactors = FALSE)
  }
  q <- tfl_ai_api_questions(study_dir)
  q <- q[!is.na(q$id), , drop = FALSE]
  qs <- lapply(seq_len(nrow(q)), function(i) {
    talk <- .ai_api_ask_read(.ai_api_ask_file(study_dir, q$request[i], q$id[i], q$text[i]))
    rs <- ids[[q$request[i]]] %||% character()
    how <- if (q$answered[i]) "answered" else if (.ai_talk_left(study_dir, talk, rs)) "left" else NA_character_
    words <- if (is.na(q$question[i])) .ai_questions_label(q$text[i]) else q$question[i]
    row(paste0(q$request[i], ":", q$id[i]), if (q$blocker[i]) "needed" else "question", q$request[i],
        paste(rs, collapse = ", "), words, q$text[i], how, talk)
  })
  fd <- .ai_talk_findings(study_dir)
  f <- fd$rows
  now <- lapply(seq_len(nrow(f)), function(i) {
    talk <- .ai_api_ask_read(.ai_talk_file(study_dir, f$output_id[i], f$text[i]))
    how <- if (f$level[i] == "warning" && .ai_talk_left(study_dir, talk, f$output_id[i])) "left" else NA_character_
    row(f$item[i], f$level[i], req_of(f$output_id[i]), f$output_id[i], f$text[i], f$text[i], how, talk)
  })
  # (findings talked about that the check has no more: done, with what closed them)
  files <- list.files(file.path(study_dir, "ai", "api"), "^talk-.*[.]yml$", full.names = TRUE)
  talks <- Filter(is.list, lapply(files, .ai_api_ask_read))
  gone <- Filter(function(x) !.ai_talk_key(x$id, x$question) %in% f$item && x$id %in% unlist(ids), talks)
  was <- if (identical(fd$state, "now")) lapply(gone, function(x) {
    row(.ai_talk_key(x$id, x$question), x$level %||% "warning", req_of(x$id), x$id, x$question, x$question, "mended", x,
        as.character(x$gone_with %||% NA_character_))
  })
  out <- do.call(rbind, c(list(row("", "", "", "", "", "", NA_character_, NULL)[0L, ]), qs, now, was))
  out <- out[order(match(out$kind, c("needed", "error", "warning", "question")), method = "radix"), , drop = FALSE]
  rownames(out) <- NULL
  structure(out, check = fd$state)
}

# ---- an item as the asking code takes it ----------------------------------------

.ai_talk_is_finding <- function(item) is.character(item) && length(item) == 1L && !is.na(item) && startsWith(item, "finding:")

.ai_talk_file <- function(study_dir, id, text) {
  file.path(study_dir, "ai", "api", sprintf("talk-%s-%s.yml", id, .ai_api_ask_hash(text)))
}

# A finding as a row like a question's: request, id (the report), text,
# level.  One the check has no more: of its talk's file
.ai_talk_finding <- function(study_dir, item) {
  id <- sub("^finding:(.*):[0-9a-f]+$", "\\1", item)
  f <- .ai_talk_findings(study_dir)$rows
  at <- match(item, f$item)
  text <- if (!is.na(at)) f$text[at]
  level <- if (!is.na(at)) f$level[at]
  if (is.null(text)) {
    x <- .ai_api_ask_read(file.path(study_dir, "ai", "api", sprintf("talk-%s-%s.yml", id, sub("^.*:", "", item))))
    text <- x$question
    level <- x$level %||% "warning"
  }
  if (is.null(text)) .ai_api_stop("No such finding (", id, "): see tfl_ai_talk_items().")
  ids <- .ai_api_request_ids(study_dir)
  req <- names(ids)[vapply(ids, function(x) id %in% x, NA)]
  if (!length(req)) .ai_api_stop("No AI request has the report ", id, ".")
  data.frame(request = req[1L], id = id, text = text, blocker = FALSE, finding = TRUE, level = level,
             stringsAsFactors = FALSE)
}

# The body of a finding's turn: the request, the decisions, the present
# draft, the finding, the talk so far
.ai_talk_body <- function(study_dir, conn, q, turns, text) {
  reqs <- tfl_ai_requests(study_dir)
  at <- match(q$request, reqs$request)
  ai <- file.path(study_dir, "ai")
  first <- paste(c(
    .ai_api_file_block(ai, "decisions.md"),
    .ai_api_file_block(ai, file.path("requests", paste0(q$request, ".md")), must = TRUE),
    .ai_prompt_file("talk"),
    paste0("\nReply in ", .ai_language_name(.ai_api_study_ai(study_dir)$language), ".\n"),
    "=== THE PRESENT DRAFT ===", .ai_api_file_block(ai, file.path("spec", "outputs", paste0(q$id, ".yml")), must = TRUE),
    paste0("=== THE FINDING (", toupper(q$level), ", report ", q$id, ") ===\n", q$text, "\n")), collapse = "\n")
  messages <- list()
  said <- c(vapply(turns, function(x) paste(c(x$note, x$text), collapse = "\n\n"), ""), text)
  for (i in seq_along(said)) {
    messages <- .ai_api_add_user(messages, c(if (i == 1L) list(.ai_api_text(first)), list(.ai_api_text(said[i]))))
    if (i <= length(turns)) {
      re <- turns[[i]]$reply
      if (!is.null(turns[[i]]$proposal)) {
        re <- paste0(re, "\n\n<file path=\"spec/outputs/", q$id, ".yml\">\n", turns[[i]]$proposal$text, "\n</file>")
      }
      messages <- c(messages, list(list(role = "assistant", content = list(.ai_api_text(re)))))
    }
  }
  .ai_api_body(conn, .ai_api_system(study_dir, reqs$type[at]), messages, "medium", .ai_api_max_tokens)
}

# What a finding's reply proposes: the draft's text, or NULL (none, another
# report's file, or the draft as it is)
.ai_talk_proposal <- function(study_dir, q, full, base) {
  f <- .ai_api_files(full)
  at <- which(f$path %in% c(paste0("spec/outputs/", q$id, ".yml"), paste0("ai/spec/outputs/", q$id, ".yml")))
  if (!length(at)) return(NULL)
  text <- sub("\n+$", "", f$text[at[length(at)]])
  if (identical(text, sub("\n+$", "", .aitab_read_text(.ai_api_fix_draft(study_dir, q$id))))) return(NULL)
  list(text = text, base = base)
}

# What the check said after a proposal was taken: told to the AI with the
# next message (a proposal that did not mend it is not repeated)
.ai_talk_note <- function(talk) {
  a <- talk$adopted
  if (is.null(a) || isTRUE(a$told)) return(NULL)
  sprintf("(The person took the change you proposed. The check of the report then said: %s%s)", toupper(a$level),
          if (is.null(a$first)) "" else paste0(": ", a$first))
}

# ---- the talk -------------------------------------------------------------------

#' @rdname tfl_ai_talk_items
#' @export
tfl_ai_talk <- function(study_dir, item, text = NULL, connection = NULL, dry_run = FALSE) {
  tfl_ai_api_ask(study_dir, item, text = text, connection = connection, dry_run = dry_run)
}

.ai_talk_read <- function(study_dir, item) {
  q <- .ai_api_ask_question(study_dir, item)
  f <- .ai_api_ask_file_of(study_dir, q)
  list(q = q, file = f, talk = .ai_api_ask_read(f))
}

# The last proposal not taken yet: list(turn, kind, answer / text, base)
.ai_talk_open <- function(talk, finding) {
  k <- vapply(talk$turns, function(x) !is.null(if (finding) x$proposal else x$answer), NA)
  k <- which(k)
  if (!length(k)) return(NULL)
  k <- k[length(k)]
  if (!is.null(talk$adopted) && talk$adopted$turn >= k) return(NULL)
  x <- talk$turns[[k]]
  if (finding) list(turn = k, kind = "draft", text = x$proposal$text, base = x$proposal$base) else
    list(turn = k, kind = "answer", answer = x$answer)
}

# The differences of a proposed draft to the present one, as step 4 shows
# them: where, change, now, new
.ai_talk_diff <- function(study_dir, id, text) {
  f <- tempfile("talk-", fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  writeLines(enc2utf8(text), f, useBytes = TRUE)
  new <- tryCatch(.ai_yaml_paths(f), error = function(e) NULL)
  old <- tryCatch(.ai_yaml_paths(.ai_api_fix_draft(study_dir, id)), error = function(e) character())
  # (a proposal that is no YAML: said by the screen, never taken)
  if (is.null(new)) return(NULL)
  keys <- union(names(old), names(new))
  o <- unname(old[keys])
  n <- unname(new[keys])
  keep <- is.na(o) | is.na(n) | o != n
  data.frame(where = keys[keep], change = ifelse(is.na(o), "added", ifelse(is.na(n), "removed", "changed"))[keep],
             now = o[keep], new = n[keep], stringsAsFactors = FALSE)
}

#' @rdname tfl_ai_talk_items
#' @export
tfl_ai_talk_get <- function(study_dir, item) {
  x <- .ai_talk_read(study_dir, item)
  finding <- isTRUE(x$q$finding)
  st <- .ai_api_ask_state(study_dir, x$q)
  p <- .ai_talk_open(x$talk, finding)
  if (!is.null(p) && finding) {
    p$old <- !identical(p$base, .ai_talk_drafts_md5(study_dir, x$q$id))
    p["diff"] <- list(if (!p$old) .ai_talk_diff(study_dir, x$q$id, p$text))
    p$text <- p$base <- NULL
  }
  ids <- if (finding) x$q$id else .ai_api_request_ids(study_dir)[[x$q$request]]
  c(st, list(cost_usd = .ai_talk_cost(x$talk), proposal = p, adopted = x$talk$adopted,
             left = if (.ai_talk_left(study_dir, x$talk, ids)) x$talk$left$reason))
}

# ---- taking a proposal, leaving an item --------------------------------------------

# One report checked and built again, and the kept check brought up to it
# (step 3 shows the same); the report's row of it
.ai_check_again <- function(study_dir, id) {
  f <- .ai_check_keep_file(study_dir)
  co <- if (file.exists(f)) tryCatch(readRDS(f)$collected, error = function(e) NULL)
  if (!is.list(co)) co <- list(checks = list())
  fresh <- suppressMessages(tfl_ai_collect_answers(study_dir))
  new <- .ai_check_drafts(study_dir, build = TRUE, output_id = id)
  old <- co$checks
  put <- function(a, b) {
    if (is.null(a)) return(b)
    a <- a[!a$output_id %in% id, , drop = FALSE]
    if (is.null(b)) a else rbind(a, b[b$output_id %in% id, names(a), drop = FALSE])
  }
  ck <- list(reports = put(old$reports, new$reports),
             fix = c(old$fix[!names(old$fix) %in% id], new$fix[names(new$fix) %in% id]),
             problems = put(old$problems, new$problems), settled = put(old$settled, new$settled))
  co[names(fresh)] <- fresh
  co$time <- Sys.time()
  co$confirm <- .ai_confirm(study_dir)
  co$checks <- ck
  co$reports <- .ai_merge_levels(fresh$reports, ck)
  .ai_check_keep(study_dir, co)
  co$reports[match(id, co$reports$output_id), ]
}

#' @rdname tfl_ai_talk_items
#' @export
tfl_ai_talk_adopt <- function(study_dir, item) {
  x <- .ai_talk_read(study_dir, item)
  finding <- isTRUE(x$q$finding)
  p <- .ai_talk_open(x$talk, finding)
  if (is.null(p)) .ai_api_stop("The talk has no proposal to take.")
  at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  if (!finding) {
    tfl_ai_api_answer(study_dir, data.frame(request = x$q$request, id = x$q$id, answer = p$answer))
    x$talk$adopted <- list(turn = p$turn, at = at)
    .ai_api_ask_write(x$file, x$talk)
    return(invisible(list(kind = "answer")))
  }
  id <- x$q$id
  if (!identical(p$base, .ai_talk_drafts_md5(study_dir, id))) {
    .ai_api_stop("The draft of ", id, " has changed since this proposal was made: nothing was written. Ask again.")
  }
  if (is.null(.ai_talk_diff(study_dir, id, p$text))) .ai_api_stop("The proposal is no draft that can be read: nothing was written. Ask again.")
  before <- .ai_talk_findings(study_dir)$rows
  .ai_api_fix_keep(study_dir, id)
  .ai_api_write_files(study_dir, data.frame(path = paste0("spec/outputs/", id, ".yml"), text = p$text), id)
  r <- .ai_check_again(study_dir, id)
  now <- .ai_talk_findings(study_dir)$rows
  gone <- !item %in% now$item
  x$talk$adopted <- list(turn = p$turn, at = at, level = .ai_check_level(r$status) %||% "", gone = gone, told = FALSE)
  if (!is.na(r$first)) x$talk$adopted$first <- r$first
  .ai_api_ask_write(x$file, x$talk)
  # (the report's other findings that went with it: done, and by what)
  for (i in which(before$output_id == id & before$item != item & !before$item %in% now$item)) {
    f <- .ai_talk_file(study_dir, id, before$text[i])
    t2 <- .ai_api_ask_read(f) %||% list(request = x$q$request, id = id, question = before$text[i],
                                        level = before$level[i], turns = list())
    t2$gone_with <- x$q$text
    .ai_api_ask_write(f, t2)
  }
  invisible(list(kind = "draft", level = .ai_check_level(r$status), gone = gone, first = r$first))
}

#' @rdname tfl_ai_talk_items
#' @export
tfl_ai_talk_leave <- function(study_dir, item, reason) {
  x <- .ai_talk_read(study_dir, item)
  if (identical(x$q$level, "error")) .ai_api_stop("An ERROR cannot be left as it is: the report cannot be made.")
  talk <- x$talk %||% .ai_api_ask_new(x$q)
  if (is.null(reason)) talk$left <- NULL else {
    if (!is.character(reason) || length(reason) != 1L || is.na(reason) || !nzchar(trimws(reason))) {
      .ai_api_stop("`reason` is one text: why the item stays as it is.")
    }
    ids <- if (isTRUE(x$q$finding)) x$q$id else .ai_api_request_ids(study_dir)[[x$q$request]]
    talk$left <- list(reason = .ai_gate(study_dir)(trimws(reason), quoted = FALSE),
                      at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), drafts = .ai_talk_drafts_md5(study_dir, ids))
  }
  .ai_api_ask_write(x$file, talk)
  invisible(item)
}

# Whether the shared text is still in the provider's cache: something of this
# study went to the AI less than five minutes ago (a turn of a talk, a round
# of a send); not known: no
.ai_talk_warm <- function(study_dir, now = Sys.time()) {
  d <- file.path(study_dir, "ai", "api")
  fs <- list.files(d, "^(ask|talk)-.*[.]yml$", full.names = TRUE)
  at <- lapply(fs, function(f) {
    x <- .ai_api_ask_read(f)$turns
    if (length(x)) as.POSIXct(as.character(x[[length(x)]]$at), format = "%Y-%m-%d %H:%M:%S")
  })
  runs <- file.path(d, "logs", max(c("", list.files(file.path(d, "logs")))), "run.csv")
  at <- c(unlist(lapply(at, as.numeric)), if (file.exists(runs)) as.numeric(file.mtime(runs)))
  at <- at[!is.na(at) & at <= as.numeric(now)]
  length(at) > 0L && as.numeric(now) - max(at) < 270
}
