# ============================================================================
#  "Talk it over with the AI" (spec 6-6-6-8, 6-6-6-8-1 to 6-6-6-8-7): what is
#  left of a study's AI drafts -- the AI's questions, the check's ERRORs and
#  WARNINGs -- in one talk with the AI
# ============================================================================
#
#  An item is a question ("<request>:Q2") or one finding of the last check
#  ("<report>#<hash of its text>").  A send is about some of them, or all
#  that are left; the reply has a part for each, and proposals: an answer to
#  a question, a changed draft of a report (one for all its findings).  A
#  part that is not whole in the reply (it was cut) is not there: the item
#  has no explanation yet, and the rest of the reply is used.
#
#  Two files, each with one writer: ai/api/talk.yml, the asking (turns,
#  asking, error), written before a send and by the process that sends;
#  ai/api/talk-items.yml, what the person did (items: left; reports: taken).
#
#  A turn with `example: yes` was made up for a study that shows the screen:
#  marked on the screen, never sent as something the AI said, no cost.
#
#  Every send is one message of its own behind the shared text (the same
#  bytes for the whole study, .ai_talk_system()): the drafts as they are
#  now, what is left as it is, what the check said since, the talk so far.

.ai_talk_files <- function(study_dir) {
  d <- file.path(study_dir, "ai", "api")
  list(talk = file.path(d, "talk.yml"), items = file.path(d, "talk-items.yml"))
}
.ai_talk_read <- function(study_dir) .ai_api_ask_read(.ai_talk_files(study_dir)$talk) %||% list(turns = list())
.ai_talk_state <- function(study_dir) {
  .ai_api_ask_read(.ai_talk_files(study_dir)$items) %||% list(items = list(), reports = list())
}

# The questions as they are asked now: their text on one line, by item
.ai_talk_questions <- function(study_dir, q = tfl_ai_api_questions(study_dir)) {
  q <- q[!is.na(q$id), , drop = FALSE]
  short <- vapply(seq_len(nrow(q)), function(i) {
    tflspec::.ai_one_line(if (is.na(q$question[i])) .ai_questions_label(q$text[i]) else q$question[i])
  }, "")
  stats::setNames(short, paste0(q$request, ":", q$id))
}

.ai_talk_before <- "(before)"
.ai_talk_is_before <- function(k) endsWith(k, .ai_talk_before)

# The talk as it holds now.  A new send numbers its questions from Q1 again:
# a part about a question that is no longer asked (`q`, its text) is one of
# before, and says nothing about the new question of that number
.ai_talk_talk <- function(study_dir) {
  talk <- .ai_talk_read(study_dir)
  now <- .ai_talk_questions(study_dir)
  talk$turns <- lapply(talk$turns, function(x) {
    k <- names(x$parts)
    old <- vapply(k, function(i) !is.null(x$parts[[i]]$q) && !identical(x$parts[[i]]$q, unname(now[i])), NA)
    names(x$parts)[old] <- paste(k[old], .ai_talk_before)
    x$items <- setdiff(unlist(x$items), k[old])
    x
  })
  talk
}

# ---- the items ----------------------------------------------------------------

.ai_talk_key <- function(id, text) sprintf("%s#%s", id, .ai_api_ask_hash(text))
.ai_talk_is_finding <- function(item) grepl("#[0-9a-f]{8}$", item)
.ai_talk_report <- function(item) sub("#[0-9a-f]{8}$", "", item)

# The last check's findings an AI could mend: item, level, output_id, text;
# `state` whether the check is of the present drafts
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

# The md5 of drafts: what a proposal was made from, and "leave it" said of
.ai_talk_md5 <- function(study_dir, ids) {
  f <- .ai_api_fix_draft(study_dir, sort(ids))
  paste(ifelse(file.exists(f), unname(tools::md5sum(f)), "-"), collapse = " ")
}
# (a reason holds while the drafts are those it was said of)
.ai_talk_left <- function(study_dir, state, item, ids, text) {
  x <- state$items[[item]]$left
  if (!is.null(x) && identical(x$drafts, .ai_talk_md5(study_dir, ids)) && identical(x$text, .ai_api_ask_hash(text))) x$reason
}

# Which of the questions `q` (tfl_ai_api_questions()) are left as they are;
# never one a draft waits for: without its answer there is no draft
.ai_talk_left_q <- function(study_dir, q) {
  if (is.null(q) || !nrow(q) || !file.exists(.ai_talk_files(study_dir)$items)) return(logical(NROW(q)))
  state <- .ai_talk_state(study_dir)
  ids <- .ai_api_request_ids(study_dir)
  vapply(seq_len(nrow(q)), function(i) {
    !q$answered[i] && !q$blocker[i] && !is.na(q$id[i]) &&
      !is.null(.ai_talk_left(study_dir, state, paste0(q$request[i], ":", q$id[i]), ids[[q$request[i]]] %||% character(), q$text[i]))
  }, NA)
}

#' Talk over what is left of a study's AI drafts
#'
#' The AI's questions ([tfl_ai_api_questions()]) and the ERRORs and WARNINGs
#' of the last check of the drafts, talked over with the AI in one talk for
#' the study (spec 6-6-6-8).  `tfl_ai_talk_items()` lists them: the questions
#' that need an answer, the ERRORs, the WARNINGs, the other questions.
#' `tfl_ai_talk()` sends one message about some of them, or about all that
#' are left, and keeps the reply; it writes nothing but the talk's file
#' under `ai/api/`.  The reply has a part for each item, and may propose an
#' answer to a question or a report's draft changed.  `tfl_ai_talk_get()`
#' reads the talk.  `tfl_ai_talk_adopt()` takes proposals: an answer goes into
#' `ai/decisions.md` ([tfl_ai_api_answer()]); a draft is replaced, the one
#' before kept in `ai/.backup/<stamp>/`, and the report checked at once.  A
#' draft changed since the proposal was made is never replaced.
#' `tfl_ai_talk_leave()` closes an item as it is, with the reason; it comes
#' back when the draft or the item's text changes.  An ERROR cannot be left, nor
#' a question a draft waits for: without the answer there is no draft.
#'
#' @param study_dir The study folder.
#' @param items Items as `tfl_ai_talk_items()` names them; `NULL`: all that
#'   are left.
#' @param text Your message; `NULL` asks for an explanation.
#' @param connection The connection's name; `NULL`: the study's.
#' @param dry_run `TRUE`: nothing is sent; a list: `tokens` (the input,
#'   estimated), `shared` (of them the text every message shares), `warm`
#'   (whether that was sent a moment ago and is cheap now), `cost_usd` (what
#'   to expect; `NA`: no price for the model), `items`.
#' @param what The proposals to take: reports' ids (their drafts) and
#'   questions' items.
#' @param item One item.
#' @param reason Why it stays as it is; `NULL` takes that back.
#' @return `tfl_ai_talk_items()`: a data frame, a row an item: `item`, `kind`
#'   (`"needed"`: a question a draft waits for, `"error"`, `"warning"`,
#'   `"question"`), `request`, `output_id`, `short`, `text`, `done`, `how`
#'   (`"answered"`, `"mended"`, `"left"`; `NA` while it is left to do), `by`
#'   (of a finding mended with others: when), `explained`, `proposal`
#'   (`"answer"`, `"draft"`, `NA`); its attribute `check` says whether the
#'   check is of the present drafts (`"now"`, `"old"`, `"none"`).
#'   `tfl_ai_talk()`: invisibly, the turn as kept.
#'   `tfl_ai_talk_get()`: a list: `turns`, `asking`, `error`, `cost_usd`,
#'   `answers` (the open answers by item) and `drafts` (the open drafts by
#'   report: `turn`, `mends`, `old` -- whether the draft has changed since --,
#'   `diff`), `taken` (by report: `turn`, `at`, `level`, `first`).
#'   `tfl_ai_talk_adopt()`: invisibly, a data frame, a row a proposal:
#'   `what`, `kind`, `ok`, `level` (the check's, of the report), `left` (how
#'   many of its findings are still there), `message` (why it failed).
#' @seealso [tfl_ai_api_start()] (its `fix`: one report mended as a job).
#' @examples
#' \dontrun{
#' tfl_ai_talk_items("study")
#' # sends messages (with your key; it costs)
#' tfl_ai_talk("study")
#' tfl_ai_talk("study", items = "T-LB-SUM:Q2", text = "Only ALT and AST?")
#' tfl_ai_talk_adopt("study", c("14.3.4.2", "T-LB-SUM:Q2"))
#' }
#' @export
tfl_ai_talk_items <- function(study_dir) {
  ids <- .ai_api_request_ids(study_dir)
  req_of <- function(id) c(names(ids)[vapply(ids, function(x) id %in% x, NA)], NA_character_)[1L]
  state <- .ai_talk_state(study_dir)
  talk <- .ai_talk_talk(study_dir)
  told <- unique(unlist(lapply(talk$turns, function(x) names(x$parts))))
  open <- .ai_talk_open(talk, state)
  row <- function(item, kind, request, output_id, short, text, how, by = NA_character_) {
    prop <- if (!is.null(open$answers[[item]])) "answer" else
      if (.ai_talk_is_finding(item) && item %in% unlist(open$drafts[[output_id]]$mends)) "draft" else NA_character_
    data.frame(item = item, kind = kind, request = request, output_id = output_id, short = tflspec::.ai_one_line(short),
               text = text, done = !is.na(how), how = how, by = by, explained = item %in% told,
               proposal = if (is.na(how)) prop else NA_character_, stringsAsFactors = FALSE)
  }
  left <- function(item, of, text) if (is.null(.ai_talk_left(study_dir, state, item, of, text))) NA_character_ else "left"
  q <- tfl_ai_api_questions(study_dir)
  q <- q[!is.na(q$id), , drop = FALSE]
  short <- .ai_talk_questions(study_dir, q)
  lq <- .ai_talk_left_q(study_dir, q)
  qs <- lapply(seq_len(nrow(q)), function(i) {
    item <- paste0(q$request[i], ":", q$id[i])
    rs <- ids[[q$request[i]]] %||% character()
    row(item, if (q$blocker[i]) "needed" else "question", q$request[i], paste(rs, collapse = ", "),
        short[[i]], q$text[i], if (q$answered[i]) "answered" else if (lq[i]) "left" else NA_character_)
  })
  fd <- .ai_talk_findings(study_dir)
  f <- fd$rows
  now <- lapply(seq_len(nrow(f)), function(i) {
    row(f$item[i], f$level[i], req_of(f$output_id[i]), f$output_id[i], f$text[i], f$text[i],
        if (f$level[i] == "warning") left(f$item[i], f$output_id[i], f$text[i]) else NA_character_)
  })
  # (findings once talked about that the check has no more: done)
  gone <- state$items[!names(state$items) %in% c(f$item, vapply(qs, function(x) x$item, ""))]
  gone <- Filter(function(x) !is.null(x$level) && x$output_id %in% unlist(ids), gone)
  was <- if (identical(fd$state, "now")) lapply(names(gone), function(k) {
    x <- gone[[k]]
    row(k, x$level, req_of(x$output_id), x$output_id, x$text, x$text, "mended",
        as.character(state$reports[[x$output_id]]$at %||% NA_character_))
  })
  out <- do.call(rbind, c(list(row("", "", "", "", "", "", NA_character_)[0L, ]), qs, now, was))
  out <- out[order(match(out$kind, c("needed", "error", "warning", "question")), method = "radix"), , drop = FALSE]
  rownames(out) <- NULL
  structure(out, check = fd$state)
}

# The items a send is about: rows of tfl_ai_talk_items()
.ai_talk_pick <- function(study_dir, items) {
  d <- tfl_ai_talk_items(study_dir)
  if (is.null(items)) return(d[!d$done, , drop = FALSE])
  bad <- setdiff(items, d$item)
  if (length(bad)) .ai_api_stop("No such item: ", paste(bad, collapse = ", "), " (tfl_ai_talk_items()).")
  d[d$item %in% items, , drop = FALSE]
}

# An item's name in one message (i1, i2 ...): short, so that the AI copies it
# right; .ai_talk_parse() turns it back
.ai_talk_ref <- function(d) sprintf("i%d", seq_len(nrow(d)))

# ---- what is sent ----------------------------------------------------------------

# The shared text: the same bytes for every message of the study's talk,
# whatever it is about -- the study's part and the table instructions as a
# send of table requests has them, then the figure's -- each with its mark
.ai_talk_system <- function(study_dir) {
  s <- .ai_api_system(study_dir, "table")
  fig <- .ai_api_file_block(file.path(study_dir, "ai"), "instructions-figure.md")
  c(s, if (!is.null(fig)) list(.ai_api_text(fig, cache = TRUE)))
}

# What was said about `items` before: the person's words, the AI's parts
.ai_talk_history <- function(talk, items, refs, reports, max_turns = 8L) {
  # (a turn made up as an example was never the AI's)
  said <- lapply(Filter(function(x) !isTRUE(x$example), talk$turns), function(x) {
    hit <- intersect(names(x$parts), items)
    if (!length(hit) && !length(intersect(unlist(x$items), items)) && !nzchar(x$reply %||% "")) return(NULL)
    c(paste0("PERSON: ", x$text),
      vapply(hit, function(k) sprintf("YOU, on %s: %s", refs[match(k, items)], x$parts[[k]]$text), ""),
      if (nzchar(x$reply %||% "")) paste0("YOU: ", x$reply),
      if (length(intersect(names(x$drafts), reports)))
        sprintf("YOU proposed a changed draft of %s.", paste(intersect(names(x$drafts), reports), collapse = ", ")))
  })
  unlist(utils::tail(Filter(length, said), max_turns))
}

.ai_talk_message <- function(study_dir, d, text) {
  ai <- file.path(study_dir, "ai")
  talk <- .ai_talk_talk(study_dir)
  state <- .ai_talk_state(study_dir)
  open <- .ai_talk_open(talk, state)
  finding <- .ai_talk_is_finding(d$item)
  reports <- unique(d$output_id[finding])
  all <- tfl_ai_talk_items(study_dir)
  keep <- all[all$how %in% "left" & all$output_id %in% reports, , drop = FALSE]
  taken <- state$reports[intersect(names(state$reports), reports)]
  history <- .ai_talk_history(talk, d$item, .ai_talk_ref(d), reports)
  asked <- open$drafts[intersect(names(open$drafts), reports)]
  asked <- asked[vapply(names(asked), function(id) identical(asked[[id]]$base, .ai_talk_md5(study_dir, id)), NA)]
  paste(c(
    .ai_prompt_file("talk"),
    paste0("\nReply in ", .ai_language_name(.ai_api_study_ai(study_dir)$language), ".\n"),
    .ai_api_file_block(ai, "decisions.md"),
    unlist(lapply(unique(stats::na.omit(d$request)), function(r) .ai_api_file_block(ai, file.path("requests", paste0(r, ".md"))))),
    if (length(reports)) "=== THE PRESENT DRAFTS ===",
    unlist(lapply(reports, function(id) .ai_api_file_block(ai, file.path("spec", "outputs", paste0(id, ".yml"))))),
    if (length(asked)) "=== YOUR LAST PROPOSALS, NOT TAKEN YET ===",
    unlist(lapply(names(asked), function(id) sprintf("<draft report=\"%s\">\n%s\n</draft>", id, asked[[id]]$text))),
    if (nrow(keep)) c("=== LEFT AS IT IS BY THE PERSON: DO NOT CHANGE ===", vapply(seq_len(nrow(keep)), function(i) {
      sprintf("- %s: %s\n  the reason: %s", keep$output_id[i], keep$text[i],
              .ai_talk_left(study_dir, state, keep$item[i], .ai_talk_report(keep$item[i]), keep$text[i]))
    }, "")),
    if (length(taken)) c("=== TAKEN BEFORE, AND WHAT THE CHECK SAID THEN ===", vapply(names(taken), function(id) {
      sprintf("- %s: %s%s", id, taken[[id]]$level, if (is.null(taken[[id]]$first)) "" else paste0(": ", taken[[id]]$first))
    }, "")),
    if (length(history)) c("=== THE TALK SO FAR ===", history),
    if (nrow(d)) c("=== THE ITEMS NOW ===", vapply(seq_len(nrow(d)), function(i) {
      sprintf("id: %s\nkind: %s\nreport: %s\n%s\n", .ai_talk_ref(d)[i],
              c(needed = "question, an answer is needed", error = "ERROR of the check", warning = "WARNING of the check",
                question = "question")[[d$kind[i]]], d$output_id[i], d$text[i])
    }, "")),
    "=== THE PERSON ===", text), collapse = "\n")
}

.ai_talk_explain <- "Explain each of these items to me, and propose how to settle it."

.ai_talk_body <- function(study_dir, conn, d, text) {
  .ai_api_body(conn, .ai_talk_system(study_dir),
               .ai_api_add_user(list(), list(.ai_api_text(.ai_talk_message(study_dir, d, text)))), "medium")
}

# Whether the shared text is still in the provider's cache: this talk's last
# message, or a round of a send of the study, less than five minutes ago;
# not known: no
.ai_talk_warm <- function(study_dir, now = Sys.time()) {
  x <- Filter(function(x) !isTRUE(x$example), .ai_talk_read(study_dir)$turns)
  logs <- list.files(file.path(study_dir, "ai", "api", "logs"), full.names = TRUE)
  runs <- if (length(logs)) file.path(max(logs), "run.csv") else ""
  # (the times as written: a copied study's files have the time of the copy)
  at <- c(if (length(x)) as.character(x[[length(x)]]$at),
          if (file.exists(runs)) tryCatch(utils::tail(utils::read.csv(runs, colClasses = "character")$time, 1L),
                                          error = function(e) NULL))
  at <- as.numeric(as.POSIXct(at, format = "%Y-%m-%d %H:%M:%S"))
  at <- at[!is.na(at)]
  length(at) > 0L && as.numeric(now) - max(at) < 270
}

# What a message takes: tokens as estimated, and the amount to expect -- the
# shared text written to the cache or read from it, the reply at the length
# such replies have (a part an item, a draft a report to be explained)
.ai_talk_estimate <- function(study_dir, conn, body, d, explain) {
  e <- .ai_api_ask_estimate(conn, body)
  warm <- .ai_talk_warm(study_dir)
  reports <- unique(d$output_id[.ai_talk_is_finding(d$item)])
  size <- file.size(.ai_api_fix_draft(study_dir, reports))
  out <- min(.ai_api_max_tokens, 800 + if (explain) 350 * nrow(d) + sum(size, na.rm = TRUE) / 3 else 700)
  u <- c(input = 0, output = out, cache_write = e$tokens - if (warm) e$shared else 0, cache_read = if (warm) e$shared else 0)
  c(e, list(warm = warm, cost_usd = .ai_api_cost(conn$model, u), items = d$item))
}

# ---- the reply --------------------------------------------------------------------

# `parts` by item (text, answer), `drafts` by report (mends, text), `broken`
# the reports whose draft is not whole, `reply` the text outside them; only
# items and reports the message was about.  Read as it is meant where that
# does no harm: a missing end mark, a code fence, another order, an id
# written in another way.  Not for a draft: it has its end mark, reads as
# YAML and has the report's own id, or it is not offered.  `cut`: the reply
# stopped before its end, so a last part with no end mark is not whole
.ai_talk_parse <- function(full, d, cut = FALSE) {
  attr_of <- function(tag, name) {
    m <- regmatches(tag, regexec(sprintf("%s\\s*=\\s*(\"[^\"]*\"|'[^']*'|[^\\s>]+)", name), tag, perl = TRUE))[[1L]]
    if (length(m)) trimws(gsub("[\"']", "", m[2L])) else ""
  }
  refs <- .ai_talk_ref(d)
  item_of <- function(x) {
    n <- regmatches(x, gregexpr("[0-9]+", x))[[1L]]
    if (grepl("^\\s*[iI]?\\s*[0-9]+\\s*$", x)) d$item[match(paste0("i", n), refs)] else NA_character_
  }
  finding <- .ai_talk_is_finding(d$item)
  full <- gsub("\r\n?", "\n", full)

  # the drafts first, wherever they stand
  drafts <- list()
  broken <- character()
  open <- "<draft\\s[^>]*>"
  for (b in regmatches(full, gregexpr(sprintf("(?s)%s(?:(?!<draft\\s).)*?(?:</draft>|(?=<draft\\s|<item\\s)|$)", open), full, perl = TRUE))[[1L]]) {
    head <- regmatches(b, regexpr(open, b, perl = TRUE))
    id <- attr_of(head, "report")
    if (!id %in% d$output_id[finding]) next
    text <- if (endsWith(b, "</draft>")) .ai_talk_draft_text(substr(b, nchar(head) + 1L, nchar(b) - nchar("</draft>")), id)
    if (is.null(text)) {
      broken <- c(broken, id)
      next
    }
    mine <- d$item[d$output_id == id & finding]
    said <- vapply(strsplit(attr_of(head, "mends"), "[,;[:space:]]+")[[1L]], item_of, "", USE.NAMES = FALSE)
    said <- intersect(said, mine)
    drafts[[id]] <- list(mends = as.list(if (length(said)) said else mine), text = text)
  }
  rest <- gsub(sprintf("(?s)%s(?:(?!<draft\\s).)*?(?:</draft>|(?=<draft\\s|<item\\s)|$)", open), "\n", full, perl = TRUE)
  rest <- gsub("(?m)^[ \t]*```[A-Za-z]*[ \t]*$", "", rest, perl = TRUE)

  # then the items: each up to its end mark, or to the next one
  at <- gregexpr("<item\\s[^>]*>", rest, perl = TRUE)[[1L]]
  reply <- rest
  parts <- list()
  if (at[1L] > 0L) {
    reply <- substr(rest, 1L, at[1L] - 1L)
    to <- c(at[-1L] - 1L, nchar(rest))
    for (i in seq_along(at)) {
      seg <- substr(rest, at[i], to[i])
      head <- regmatches(seg, regexpr("<item\\s[^>]*>", seg, perl = TRUE))
      seg <- substr(seg, nchar(head) + 1L, nchar(seg))
      end <- regexpr("</item>", seg, fixed = TRUE)
      id <- item_of(attr_of(head, "id"))
      if (end < 0L && cut && i == length(at)) next
      # (an answer behind the end mark is this item's all the same)
      ans <- .ai_api_tag(seg, "answer")
      drop_answer <- function(x) trimws(gsub("(?s)<answer>.*?</answer>", "", x, perl = TRUE))
      if (end > 0L) reply <- paste0(reply, "\n", drop_answer(substr(seg, end + nchar("</item>"), nchar(seg))))
      if (is.na(id)) next
      parts[[id]] <- c(list(text = drop_answer(if (end > 0L) substr(seg, 1L, end - 1L) else seg)),
                       if (!.ai_talk_is_finding(id) && !is.na(ans) && nzchar(trimws(ans))) list(answer = tflspec::.ai_one_line(ans)))
    }
  }
  c(list(parts = parts, drafts = drafts), if (length(broken <- setdiff(broken, names(drafts)))) list(broken = as.list(broken)),
    list(reply = trimws(gsub("\n{3,}", "\n\n", reply))))
}

# A draft's text out of its marks, without a code fence around it; NULL when
# it is not the report's whole draft
.ai_talk_draft_text <- function(x, id) {
  fence <- regmatches(x, gregexpr("(?s)(?:^|\n)[ \t]*```[A-Za-z]*[ \t]*\n.*?\n[ \t]*```", x, perl = TRUE))[[1L]]
  if (length(fence) > 1L) return(NULL)
  if (length(fence)) x <- sub("(?s)\n[ \t]*```$", "", sub("(?s)^\\s*```[A-Za-z]*[ \t]*\n", "", fence, perl = TRUE), perl = TRUE)
  x <- sub("\\s+$", "", sub("^([ \t]*\n)+", "", x))
  f <- tempfile("talk-", fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  writeLines(enc2utf8(x), f, useBytes = TRUE)
  k <- tryCatch(.ai_yaml_paths(f), error = function(e) NULL)
  if (length(k) && identical(unname(k["id"]), id)) x
}

# The proposals not taken yet: `answers` by item (turn, answer), `drafts` by
# report (turn, mends, text, base); the newest of each
.ai_talk_open <- function(talk, state) {
  answers <- drafts <- list()
  for (i in seq_along(talk$turns)) {
    x <- talk$turns[[i]]
    for (k in names(x$parts)) if (!is.null(x$parts[[k]]$answer) && !.ai_talk_is_before(k)) answers[[k]] <- list(turn = i, answer = x$parts[[k]]$answer)
    for (id in names(x$drafts)) drafts[[id]] <- c(list(turn = i), x$drafts[[id]])
  }
  after <- function(p, id) p$turn > (state$reports[[id]]$turn %||% 0L)
  list(answers = answers, drafts = drafts[vapply(names(drafts), function(id) after(drafts[[id]], id), NA)])
}

# ---- one message ------------------------------------------------------------------

#' @rdname tfl_ai_talk_items
#' @export
tfl_ai_talk <- function(study_dir, items = NULL, text = NULL, connection = NULL, dry_run = FALSE) {
  d <- .ai_talk_pick(study_dir, items)
  explain <- is.null(text)
  if (explain && !nrow(d)) .ai_api_stop("Nothing is left to be explained.")
  said <- if (explain) .ai_talk_explain else .ai_api_ask_text(study_dir, text)
  conn <- if (is.null(connection)) tfl_ai_api_study_connection(study_dir) else .ai_api_connection_get(connection)
  if (.ai_api_fallbacks(conn)) conn$beta <- .ai_api_fallback_beta
  body <- .ai_talk_body(study_dir, conn, d, said)
  if (isTRUE(dry_run)) return(.ai_talk_estimate(study_dir, conn, body, d, explain))
  if (identical(.ai_api_secret(conn)$where, "none")) .ai_api_fail_no_key(conn)
  reports <- unique(d$output_id[.ai_talk_is_finding(d$item)])
  base <- stats::setNames(lapply(reports, function(id) .ai_talk_md5(study_dir, id)), reports)
  # (a finding talked about is known when the check has it no more)
  state <- .ai_talk_state(study_dir)
  for (i in which(.ai_talk_is_finding(d$item))) {
    state$items[[d$item[i]]] <- utils::modifyList(state$items[[d$item[i]]] %||% list(), list(
      level = d$kind[i], output_id = d$output_id[i], text = d$text[i]))
  }
  .ai_api_ask_write(.ai_talk_files(study_dir)$items, state)
  res <- .ai_api_send(conn, body)$response
  u <- .ai_api_usage(res, conn$model)
  cost <- .ai_api_round_cost(res, conn$model)
  why <- as.character(res$stop_reason %||% NA_character_)
  x <- .ai_talk_parse(.ai_api_reply_text(res), d, cut = why %in% "max_tokens")
  for (id in names(x$drafts)) x$drafts[[id]]$base <- base[[id]]
  for (k in names(x$parts)) if (!.ai_talk_is_finding(k)) x$parts[[k]]$q <- d$short[match(k, d$item)]
  turn <- c(list(at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), items = as.list(d$item), text = said, explain = explain),
            x, list(cut = if (why %in% c("max_tokens", "refusal")) why, model = as.character(res$model %||% conn$model),
                    input_tokens = sum(u[c("input", "cache_write", "cache_read")]), output_tokens = u[["output"]],
                    cost_usd = if (cost$unpriced == 0L) cost$usd))
  turn <- turn[!vapply(turn, is.null, NA)]
  f <- .ai_talk_files(study_dir)$talk
  talk <- .ai_talk_read(study_dir)
  talk$turns <- c(talk$turns, list(turn))
  talk$asking <- NULL
  talk$error <- NULL
  .ai_api_ask_write(f, talk)
  invisible(turn)
}

# The same in a process of its own, for the screen: `asking` in the talk's
# file meanwhile (items, text, the process), the reply or the error after,
# also when the app was closed in between
.ai_talk_start <- function(study_dir, items = NULL, text = NULL) {
  if (!is.null(.ai_talk_now(study_dir)$asking)) .ai_api_stop("The AI is still being asked.")
  d <- .ai_talk_pick(study_dir, items)
  if (!is.null(text)) text <- .ai_api_ask_text(study_dir, text)
  conn <- tfl_ai_api_study_connection(study_dir)
  if (identical(.ai_api_secret(conn)$where, "none")) .ai_api_fail_no_key(conn)
  f <- .ai_talk_files(study_dir)$talk
  dir <- sub("[.]yml$", "-run", f)
  unlink(dir, recursive = TRUE)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  saveRDS(list(study_dir = study_dir, items = d$item, text = text, connection = conn$name, file = f,
               options = .ai_api_spawn_options(), dev = .ai_api_dev_path()), file.path(dir, "ask-in.rds"))
  talk <- .ai_talk_read(study_dir)
  talk$error <- NULL
  talk$asking <- c(list(at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), items = as.list(d$item)), if (!is.null(text)) list(text = text))
  .ai_api_ask_write(f, talk)
  .ai_talk_spawn(dir, study_dir)
  invisible(f)
}
.ai_talk_spawn <- function(dir, study_dir) .ai_api_spawn(dir, "ask", ".ai_talk_main", study_dir)

.ai_talk_main <- function(dir) {
  inp <- readRDS(file.path(dir, "ask-in.rds"))
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  talk <- .ai_api_ask_read(inp$file)
  talk$asking$pid <- Sys.getpid()
  talk$asking$created <- .proc_created(Sys.getpid())
  .ai_api_ask_write(inp$file, talk)
  tryCatch(tfl_ai_talk(inp$study_dir, inp$items, inp$text, connection = inp$connection), error = function(e) {
    talk$error <- c(talk$asking[c("items", "text")], list(
      at = format(Sys.time(), "%Y-%m-%d %H:%M"), stage = e$stage %||% "other",
      message = .ai_gate(inp$study_dir)(tflspec::.ai_one_line(conditionMessage(e)))))
    talk$error <- talk$error[!vapply(talk$error, is.null, NA)]
    if (length(e$status) && !is.na(e$status)) talk$error$status <- e$status
    talk$asking <- NULL
    .ai_api_ask_write(inp$file, talk)
  })
  invisible()
}

# asking and error as they are now: a process that is gone with nothing
# written is an error of the stage "gone", never an endless wait
.ai_talk_now <- function(study_dir, talk = .ai_talk_read(study_dir)) {
  a <- talk$asking
  # (the first minute the process may not have said its pid yet)
  alive <- !is.null(a) && if (is.null(a$pid)) {
    isTRUE(difftime(Sys.time(), as.POSIXct(a$at), units = "secs") < 60)
  } else .ai_api_job_alive(a)
  list(asking = if (alive) a, error = talk$error %||% if (!is.null(a) && !alive) {
    c(a[intersect(c("items", "text"), names(a))], list(at = a$at, stage = "gone", message = ""))
  })
}

# ---- reading, taking, leaving -----------------------------------------------------

# The differences of a proposed draft to the present one, as step 4 shows
# them: where, change, now, new; NULL when it is no YAML
.ai_talk_diff <- function(study_dir, id, text) {
  f <- tempfile("talk-", fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  writeLines(enc2utf8(text), f, useBytes = TRUE)
  new <- tryCatch(.ai_yaml_paths(f), error = function(e) NULL)
  if (is.null(new) || !length(new)) return(NULL)
  old <- tryCatch(.ai_yaml_paths(.ai_api_fix_draft(study_dir, id)), error = function(e) character())
  keys <- union(names(old), names(new))
  o <- unname(old[keys])
  n <- unname(new[keys])
  keep <- is.na(o) | is.na(n) | o != n
  data.frame(where = keys[keep], change = ifelse(is.na(o), "added", ifelse(is.na(n), "removed", "changed"))[keep],
             now = o[keep], new = n[keep], stringsAsFactors = FALSE)
}

#' @rdname tfl_ai_talk_items
#' @export
tfl_ai_talk_get <- function(study_dir) {
  talk <- .ai_talk_talk(study_dir)
  state <- .ai_talk_state(study_dir)
  open <- .ai_talk_open(talk, state)
  drafts <- lapply(stats::setNames(names(open$drafts), names(open$drafts)), function(id) {
    p <- open$drafts[[id]]
    old <- !identical(p$base, .ai_talk_md5(study_dir, id))
    list(turn = p$turn, mends = unlist(p$mends), old = old, diff = if (!old) .ai_talk_diff(study_dir, id, p$text))
  })
  c(list(turns = talk$turns), .ai_talk_now(study_dir, talk),
    list(cost_usd = sum(vapply(talk$turns, function(x) as.numeric(x$cost_usd %||% 0), 0)),
         answers = open$answers, drafts = drafts, taken = state$reports))
}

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

.ai_talk_take <- function(study_dir, id, p) {
  if (!identical(p$base, .ai_talk_md5(study_dir, id))) {
    .ai_api_stop("The draft of ", id, " has changed since this proposal was made: nothing was written. Ask again.")
  }
  if (is.null(.ai_talk_diff(study_dir, id, p$text))) {
    .ai_api_stop("The proposal for ", id, " is no draft that can be read: nothing was written. Ask again.")
  }
  # (the report's findings, known when the check has them no more)
  state <- .ai_talk_state(study_dir)
  f <- .ai_talk_findings(study_dir)$rows
  for (i in which(f$output_id == id)) {
    state$items[[f$item[i]]] <- utils::modifyList(state$items[[f$item[i]]] %||% list(), list(
      level = f$level[i], output_id = id, text = f$text[i]))
  }
  .ai_api_fix_keep(study_dir, id)
  .ai_api_write_files(study_dir, data.frame(path = paste0("spec/outputs/", id, ".yml"), text = p$text), id)
  r <- .ai_check_again(study_dir, id)
  level <- .ai_check_level(r$status)
  state$reports[[id]] <- c(list(turn = p$turn, at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), level = level),
                           if (!is.na(r$first)) list(first = r$first))
  .ai_api_ask_write(.ai_talk_files(study_dir)$items, state)
  list(level = level, left = sum(.ai_talk_findings(study_dir)$rows$output_id == id))
}

#' @rdname tfl_ai_talk_items
#' @export
tfl_ai_talk_adopt <- function(study_dir, what) {
  open <- .ai_talk_open(.ai_talk_talk(study_dir), .ai_talk_state(study_dir))
  rows <- lapply(unique(what), function(w) {
    draft <- !is.null(open$drafts[[w]])
    r <- tryCatch({
      if (draft) .ai_talk_take(study_dir, w, open$drafts[[w]]) else {
        if (is.null(open$answers[[w]])) .ai_api_stop("The talk has no proposal for ", w, " that is not taken yet.")
        suppressMessages(tfl_ai_api_answer(study_dir, data.frame(
          request = sub(":[^:]*$", "", w), id = sub("^.*:", "", w), answer = open$answers[[w]]$answer)))
        list()
      }
    }, error = function(e) list(message = conditionMessage(e)))
    data.frame(what = w, kind = if (draft) "draft" else "answer", ok = is.null(r$message),
               level = r$level %||% NA_character_, left = r$left %||% NA_integer_,
               message = r$message %||% NA_character_, stringsAsFactors = FALSE)
  })
  invisible(do.call(rbind, rows))
}

#' @rdname tfl_ai_talk_items
#' @export
tfl_ai_talk_leave <- function(study_dir, item, reason) {
  d <- .ai_talk_pick(study_dir, item)
  if (identical(d$kind, "error")) .ai_api_stop("An ERROR cannot be left as it is: the report cannot be made.")
  if (identical(d$kind, "needed")) .ai_api_stop("This question cannot be left as it is: without its answer the draft is not written.")
  state <- .ai_talk_state(study_dir)
  x <- state$items[[item]] %||% list()
  if (.ai_talk_is_finding(item)) x[c("level", "output_id", "text")] <- list(d$kind, d$output_id, d$text)
  x$left <- NULL
  if (!is.null(reason)) {
    if (!is.character(reason) || length(reason) != 1L || is.na(reason) || !nzchar(trimws(reason))) {
      .ai_api_stop("`reason` is one text: why the item stays as it is.")
    }
    ids <- if (.ai_talk_is_finding(item)) d$output_id else .ai_api_request_ids(study_dir)[[d$request]]
    x$left <- list(reason = .ai_gate(study_dir)(trimws(reason), quoted = FALSE),
                   at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), drafts = .ai_talk_md5(study_dir, ids), text = .ai_api_ask_hash(d$text))
  }
  state$items[[item]] <- x
  .ai_api_ask_write(.ai_talk_files(study_dir)$items, state)
  invisible(item)
}
