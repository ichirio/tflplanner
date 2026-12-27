# ============================================================================
#  The AI API's questions answered (spec 6-6-6-3, 6-6-6-4, 6-6-6-6,
#  6-6-6-7): the questions of the requests sent, the person's answers into
#  ai/decisions.md, and the requests the answers change sent again
# ============================================================================
#
#  tfl_ai_api_run() keeps each request's questions in
#  ai/api/questions-<request>.yml (id, text, blocker), and the reply records
#  each default it took in ai/decisions.md as a decision from
#  `(default, Q<n>)` (AGENTS.md, *A batch*).  An answer replaces that line's
#  decision, its source then `(answer, Q<n>, <request>)`; a question with
#  no default line (a BLOCKER) gets a new line.  Answering sends nothing
#  (6-6-6-6); tfl_ai_api_resend_answered() sends, when called, the requests
#  with an answer that differs from the default taken (6-6-6-7).  A
#  request sent again writes its questions anew, so its answered questions
#  leave the list.  A question is known by its request and its number
#  everywhere: every request counts its own from Q1.  The defaults' sources
#  get the request when a reply is taken in: `(default, Q<n>, <request>)`.

# The source of an answer's line
.ai_api_answer_source <- function(id, request) sprintf("answer, %s, %s", id, request)

# An answer whose question is no longer asked (6-6-6-4-2): its line stays a
# decision of the file, its source says it was given before
.ai_api_before_source <- function(id, request) sprintf("answered before, %s, %s", id, request)

# A question's text for "is it the same question": its number, BLOCKER and
# the default it took aside, blanks and case aside.  Of a question in the
# form of api-preamble.md the question alone, with its reports: the AI may
# word the places and the choices otherwise when it is sent again
.ai_api_question_key <- function(text) {
  x <- sub("(?is)\\n\\s*(?:--\\s*)?(?:where|choices?|default taken|no default)\\s*[:\uff1a].*$", "", as.character(text),
           perl = TRUE)
  x <- sub("--\\s*default taken:.*$", "", x, ignore.case = TRUE)
  x <- sub("^\\s*(-\\s*)?Q[0-9]+\\s+(BLOCKER\\s+)?", "", x)
  tolower(trimws(gsub("\\s+", " ", x)))
}

# What each answer was the answer to (ai/api/answers.yml; by the id of its
# line in decisions.md): request, id (the question's number then), question
.ai_api_answers_file <- function(study_dir) file.path(study_dir, "ai", "api", "answers.yml")
.ai_api_answers_read <- function(study_dir) {
  f <- .ai_api_answers_file(study_dir)
  y <- if (file.exists(f)) tryCatch(yaml::read_yaml(f), error = function(e) NULL)
  if (is.list(y) && is.list(y$answers)) y$answers else list()
}
.ai_api_answers_write <- function(study_dir, rec) {
  f <- .ai_api_answers_file(study_dir)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  yaml::write_yaml(list(answers = rec), f)
}

# The answers a request is sent with: the lines of decisions.md that are a
# person's answer to one of its questions (id, decision), read just before
# its message is made
.ai_api_answers_sent <- function(study_dir, request) {
  dec <- tfl_ai_decisions_read(study_dir)
  rx <- "^answer,\\s*(Q[0-9]+),\\s*(.*)$"
  src <- ifelse(is.na(dec$source), "", dec$source)
  dec[grepl(rx, src) & trimws(sub(rx, "\\2", src)) == request, c("id", "decision"), drop = FALSE]
}

# The questions a new reply does not ask, whose answer was saved (or
# changed) after the request was sent (6-6-6-4-2): the drafts were written
# without that answer, so the question stays, `late`, with a number the new
# ones do not use, and its request can be sent again.  `sent`:
# .ai_api_answers_sent(); NULL (not known): none.
.ai_api_questions_late <- function(study_dir, request, questions, sent) {
  if (is.null(sent)) return(list())
  now <- .ai_api_answers_sent(study_dir, request)
  now <- now[!paste(now$id, now$decision) %in% paste(sent$id, sent$decision), , drop = FALSE]
  if (!nrow(now)) return(list())
  dec <- tfl_ai_decisions_read(study_dir)
  old <- .ai_api_questions_read(study_dir)
  old <- old[old$request == request & !is.na(old$id), , drop = FALSE]
  src <- dec$source[match(now$id, dec$id)]
  old <- old[.ai_api_answer_source(old$id, request) %in% src, , drop = FALSE]
  text <- vapply(questions, function(q) as.character(q$text %||% "")[1L], "")
  old <- old[!.ai_api_question_key(old$text) %in% .ai_api_question_key(text), , drop = FALSE]
  used <- vapply(questions, function(q) as.character(q$id %||% NA_character_)[1L], "")
  lapply(seq_len(nrow(old)), function(i) {
    id <- old$id[i]
    if (id %in% used) {
      n <- suppressWarnings(as.integer(sub("^Q", "", c(used, old$id))))
      id <- paste0("Q", max(n, na.rm = TRUE) + 1L)
    }
    used <<- c(used, id)
    list(id = id, text = sub("^(\\s*(?:-\\s*)?)Q[0-9]+", paste0("\\1", id), old$text[i], perl = TRUE),
         blocker = old$blocker[i], late = TRUE)
  })
}

# A request's questions are written anew (a reply came): each answer given
# to it stays with its question when the new reply asks the same question
# -- under its new number --, else it becomes an answer "given before"
# (6-6-6-4-2).  `questions`: the new ones (list(id, text)).  Called under
# the lock, before the questions file is written (the old file is read).
.ai_api_answers_rebind <- function(study_dir, request, questions) {
  dec <- tfl_ai_decisions_read(study_dir)
  rx <- "^answer,\\s*(Q[0-9]+),\\s*(.*)$"
  src <- ifelse(is.na(dec$source), "", dec$source)
  mine <- which(grepl(rx, src) & trimws(sub(rx, "\\2", src)) == request & grepl("^D[0-9]+$", dec$id))
  if (!length(mine)) return(invisible(0L))
  old <- .ai_api_questions_read(study_dir)
  old <- old[old$request == request, , drop = FALSE]
  rec <- .ai_api_answers_read(study_dir)
  new_id <- vapply(questions, function(q) as.character(q$id %||% NA_character_)[1L], "")
  new_key <- .ai_api_question_key(vapply(questions, function(q) as.character(q$text %||% "")[1L], ""))
  changed <- list()
  for (k in mine) {
    qid <- sub(rx, "\\1", src[k])
    text <- rec[[dec$id[k]]]$question %||% old$text[match(qid, old$id)]
    j <- if (length(text) && !is.na(text)) match(.ai_api_question_key(text), new_key) else NA_integer_
    if (!is.na(j) && is.na(new_id[j])) j <- NA_integer_
    to <- if (is.na(j)) .ai_api_before_source(qid, request) else .ai_api_answer_source(new_id[j], request)
    if (length(text) && !is.na(text)) {
      rec[[dec$id[k]]] <- c(list(request = request, id = if (is.na(j)) qid else new_id[j], question = text),
                            rec[[dec$id[k]]]["default"][length(rec[[dec$id[k]]]$default) > 0L])
    }
    if (identical(to, src[k])) next
    changed[[length(changed) + 1L]] <- data.frame(id = dec$id[k], scope = dec$scope[k], topic = dec$topic[k],
                                                  decision = dec$decision[k], source = to, stringsAsFactors = FALSE)
  }
  if (length(changed)) tfl_ai_decisions_write(study_dir, do.call(rbind, changed))
  .ai_api_answers_write(study_dir, rec)
  invisible(length(changed))
}

# The answers given before (6-6-6-4-2): the lines of decisions.md that are a
# person's answer to a question no longer asked -- request, id (the number
# it had), topic, question (NA for a line of before this was kept), answer,
# decision (the line's id).  They are still decisions of the file.
.ai_api_answers_before <- function(study_dir) {
  dec <- tfl_ai_decisions_read(study_dir)
  src <- ifelse(is.na(dec$source), "", dec$source)
  rx <- "^(answered before|answer),\\s*(Q[0-9]+),\\s*(.*)$"
  at <- which(grepl(rx, src))
  q <- .ai_api_questions_read(study_dir)
  asked <- paste(q$request, q$id)
  req <- trimws(sub(rx, "\\3", src[at]))
  qid <- sub(rx, "\\2", src[at])
  keep <- grepl("^answered before", src[at]) | !paste(req, qid) %in% asked
  rec <- .ai_api_answers_read(study_dir)
  at <- at[keep]
  out <- data.frame(request = req[keep], id = qid[keep], topic = dec$topic[at],
                    question = vapply(dec$id[at], function(d) as.character(rec[[d]]$question %||% NA_character_)[1L], ""),
                    answer = dec$decision[at], decision = dec$id[at], stringsAsFactors = FALSE)
  rownames(out) <- NULL
  out
}

# Questions just answered (`q`: request, text) that were answered before and
# are asked again: the older answer's line goes from decisions.md, the new one
# in its place (the AI would be sent both).  Gives `rec` (what each answer
# answers) without the lines gone.  Called under the lock
.ai_api_older_answers_drop <- function(study_dir, rec, q) {
  b <- .ai_api_answers_before(study_dir)
  key <- function(request, text) paste(request, .ai_api_question_key(text))
  gone <- b$decision[!is.na(b$question) & key(b$request, b$question) %in% key(q$request, q$text)]
  gone <- gone[!is.na(gone)]
  if (!length(gone)) return(rec)
  dec <- tfl_ai_decisions_read(study_dir)
  f <- file.path(study_dir, "ai", "decisions.md")
  .ai_decisions_put(readLines(f, warn = FALSE, encoding = "UTF-8")[-dec$line[dec$id %in% gone]], f)
  rec[setdiff(names(rec), gone)]
}

# The default a question says it took ("-- default taken: <x>"; on a line of
# its own also without the dashes), NA when none
.ai_api_default_taken <- function(text) {
  m <- regmatches(text, regexec("(?:--\\s*|\n\\s*)default taken\\s*[:\uff1a]\\s*([^\n]*)", text, ignore.case = TRUE, perl = TRUE))
  vapply(m, function(x) if (length(x)) trimws(x[2L]) else NA_character_, "")
}

# A question in the form of api-preamble.md, as data:
#   Q<n> [<request>] <reports>: <the question>
#     where: <sources, at most two lines>
#     choices: (a) <choice>: <what it changes>; (b) <choice>: <...>
#     -- default taken: <choice>          (a BLOCKER: no default: <why>)
# list(question, where, choices, no_default); choices a data frame of text,
# effect (NA: none given), default, the default first.  A model may keep to
# it by half: each part is taken when it is there, five choices stay five,
# and the default need not be among them.  The old one-line form (neither
# `where:` nor `choices:`): NA and no rows, the text is shown as it stands.
.ai_api_question_parts <- function(text, default = .ai_api_default_taken(text)) {
  none <- list(question = NA_character_, where = NA_character_, no_default = NA_character_,
               choices = data.frame(text = character(), effect = character(), default = logical(),
                                    stringsAsFactors = FALSE))
  text <- gsub("\r", "", text)
  key <- "(?i)^\\s*(?:--\\s*)?(where|choices?|default taken|no default)\\s*[:\uff1a]\\s*"
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  at <- grepl(key, lines, perl = TRUE)
  k <- ifelse(at, tolower(sub(paste0(key, ".*$"), "\\1", lines, perl = TRUE)), NA_character_)
  if (!any(k %in% c("where", "choices", "choice"))) return(none)
  part <- cumsum(at)
  of <- function(name) {
    g <- part[which(k %in% name)[1L]]
    if (is.na(g)) return(NA_character_)
    x <- lines[part == g]
    x[1L] <- sub(key, "", x[1L], perl = TRUE)
    x <- trimws(x)
    x <- paste(x[nzchar(x)], collapse = "\n")
    if (nzchar(x)) x else NA_character_
  }
  head <- paste(trimws(lines[part == 0L]), collapse = " ")
  head <- sub("^Q[0-9]+(\\s+BLOCKER)?\\s*(\\[[^]]*\\])?\\s*", "", head)
  # (the reports before the question: ids alone, then a colon)
  head <- sub("^[A-Za-z0-9._, -]+(:\\s+|\uff1a\\s*)", "", head)
  out <- none
  out$question <- if (nzchar(trimws(head))) trimws(head) else NA_character_
  out$where <- of("where")
  out$no_default <- of("no default")
  out$choices <- .ai_api_choices(of(c("choices", "choice")), default)
  out
}

# "(a) TRT01A: the columns ...; (b) TRT01P: ..." as rows; full-width brackets
# and colons too.  The effect is after the first colon that a space (or a
# full-width colon) follows.
.ai_api_choices <- function(x, default) {
  none <- .ai_api_question_parts("")$choices
  if (is.na(x)) return(none)
  mark <- "(?:^|(?<=[\\s;\uff1b\u3001\u3002]))[(\uff08]([a-zA-Z])[)\uff09]\\s*"
  m <- gregexpr(mark, x, perl = TRUE)[[1L]]
  if (m[1L] < 0L) return(none)
  at <- as.integer(m)
  from <- at + attr(m, "match.length")
  id <- tolower(gsub("[^a-zA-Z]", "", substring(x, at, from - 1L)))
  # (the letters in their order: an "(N)" in an effect is not a choice)
  use <- integer()
  for (i in seq_along(id)) if (identical(id[i], letters[length(use) + 1L])) use <- c(use, i)
  if (!length(use)) return(none)
  at <- at[use]
  from <- from[use]
  id <- id[use]
  to <- c(at[-1L] - 1L, nchar(x))
  ch <- gsub("\\s+", " ", trimws(substring(x, from, to)))
  ch <- sub("\\s*[;\uff1b]$", "", ch)
  sep <- regexpr(":(?=\\s)|\uff1a", ch, perl = TRUE)
  has <- sep > 0L
  out <- data.frame(text = trimws(ifelse(has, substr(ch, 1L, sep - 1L), ch)),
                    effect = ifelse(has, trimws(substring(ch, sep + 1L)), NA_character_), stringsAsFactors = FALSE)
  d <- sub("^[(\uff08]([a-zA-Z])[)\uff09]\\s*", "", default %||% NA_character_)
  letter <- if (!is.na(default)) regmatches(default, regexec("^[(\uff08]?([a-zA-Z])[)\uff09]?$", trimws(default)))[[1L]][2L] else NA
  out$default <- .ai_api_same(out$text, d) | (!is.na(letter) & id == tolower(letter))
  if (sum(out$default) > 1L) out$default <- seq_len(nrow(out)) == which(out$default)[1L]
  out <- out[nzchar(out$text), , drop = FALSE]
  out <- out[order(!out$default), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Whether an answer is the default (spaces, case, quotes around it and a
# full stop after it aside)
.ai_api_same <- function(a, b) {
  norm <- function(x) tolower(sub("[.]$", "", gsub("\\s+", " ", trimws(gsub("`", "", x)))))
  !is.na(a) & !is.na(b) & norm(a) == norm(b)
}

# The questions of ai/api/questions-*.yml: request, id, text, blocker, late
# (answered after its request was sent: .ai_api_questions_late())
.ai_api_questions_read <- function(study_dir) {
  fs <- sort(list.files(file.path(study_dir, "ai", "api"), "^questions-.*[.]yml$", full.names = TRUE))
  rows <- lapply(fs, function(f) {
    y <- tryCatch(yaml::read_yaml(f), error = function(e) NULL)
    qs <- if (is.list(y)) y$questions else NULL
    if (!length(qs)) return(NULL)
    one <- function(q, k, na) { v <- q[[k]]; if (length(v)) as.character(v[[1L]]) else na }
    data.frame(request = as.character(y$request %||% sub("^questions-(.*)[.]yml$", "\\1", basename(f))),
               id = vapply(qs, one, "", k = "id", na = NA_character_),
               text = vapply(qs, one, "", k = "text", na = ""),
               blocker = vapply(qs, function(q) isTRUE(q$blocker), NA),
               late = vapply(qs, function(q) isTRUE(q$late), NA), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, c(list(data.frame(request = character(), id = character(), text = character(),
                                          blocker = logical(), late = logical(), stringsAsFactors = FALSE)), rows))
  rownames(out) <- NULL
  out
}

# The reports of each request (from its `outputs`)
.ai_api_request_ids <- function(study_dir) {
  r <- tfl_ai_requests(study_dir)
  stats::setNames(lapply(strsplit(r$outputs, ",", fixed = TRUE), function(x) { x <- trimws(x); x[nzchar(x)] }),
                  r$request)
}

# The source of a default's line: its question and, since it is written so, its
# request
.ai_api_default_source <- function(id, request) sprintf("default, %s, %s", id, request)

# The line of decisions.md (`dec`, tfl_ai_decisions_read()) that the answer to
# question `i` of `q` (.ai_api_questions_read()'s) goes to: its answer's, else
# its default's; else NA.  A question is its request and its number, never the
# number alone: every request has a Q1.  A default's line of before the
# request was written in it ("default, Q1") is the question's when its scope
# has one of the request's reports (`ids`: every request's) -- or, on no
# report by name (a dataset, "all"), when no other request has a question of
# that number that took a default.  A BLOCKER took none
.ai_api_decision_of <- function(dec, q, i, ids) {
  request <- q$request[i]
  id <- q$id[i]
  src <- ifelse(is.na(dec$source), "", dec$source)
  hit <- which(src == .ai_api_answer_source(id, request))
  if (length(hit)) return(hit[1L])
  if (isTRUE(q$blocker[i])) return(NA_integer_)
  hit <- which(src == .ai_api_default_source(id, request))
  if (length(hit)) return(hit[1L])
  rx <- sprintf("^default\\s*,\\s*%s\\b\\s*,?\\s*", id)
  hit <- which(grepl("^D[0-9]+$", dec$id) & grepl(rx, src) & !sub(rx, "", src) %in% names(ids))
  scope <- lapply(strsplit(dec$scope[hit], ",", fixed = TRUE), trimws)
  mine <- hit[vapply(scope, function(s) any(s %in% ids[[request]]), NA)]
  if (length(mine)) return(mine[1L])
  open <- hit[!vapply(scope, function(s) any(s %in% unlist(ids, use.names = FALSE)), NA)]
  others <- any(q$request != request & q$id %in% id & !q$blocker)
  if (length(open) == 1L && !others) open else NA_integer_
}

#' The questions of a study's AI API requests, and their answers
#'
#' `tfl_ai_api_questions()` lists the questions of the requests sent with
#' [tfl_ai_api_run()] (each kept in `ai/api/questions-<request>.yml`) and
#' what `ai/decisions.md` already answers.  `tfl_ai_api_answer()` writes
#' answers into `ai/decisions.md` (spec 6-6-6-4) and sends nothing: call it
#' at any time, also while other requests are being sent (6-6-6-3).
#' [tfl_ai_api_resend_answered()] sends the requests the answers change,
#' when you call it (6-6-6-6).
#'
#' Where the AI would have asked, it took a default and recorded it in
#' `ai/decisions.md` as a decision from `(default, Q<n>)`.  An answer
#' replaces that line's decision, in its place, through
#' [tfl_ai_decisions_write()]; its source becomes `(answer, Q<n>,
#' <request>)`.  A question with no such line (a BLOCKER: there was no
#' default) gets a new line, its scope the request's reports.  The file's
#' other lines are kept.  Answering a question again replaces its answer,
#' also when the AI asked it anew and the answer given before was kept.
#' `tfl_ai_api_answer_withdraw()` takes answers back: the default the AI
#' took is the decision again, in its words; the line of a question with no
#' default goes.  It sends nothing either: a draft the AI has written with
#' the answer stays as it is until its request is sent again.
#'
#' @param study_dir The study folder.
#' @param answers The answers: a data frame with `id` (`"Q2"`), `answer`
#'   and, where two requests have a question of that number, `request`; or
#'   a named list or character vector, `list(Q2 = "...")` (a name may be
#'   `"<request>:Q2"`).
#' @param questions The questions whose answers are taken back: `"Q2"` or
#'   `"<request>:Q2"`, several in a vector, or a data frame with `id` and
#'   `request`.  One with no answer is left as it is.
#' @return `tfl_ai_api_questions()`: a data frame, a row a question:
#'   `request`, `id`, `text`, `blocker`, `default_taken` (the default the
#'   AI took; `NA` for a BLOCKER), `answered`, `answer`; `late`: answered
#'   after its request was sent, so the drafts are written without the
#'   answer; the question taken
#'   apart: `question` (alone), `where` (the places in the documents),
#'   `choices` (a list of data frames: `text`, `effect`, `default`, the
#'   default first) and, of a BLOCKER, `no_default` (why there is none) --
#'   `NA` and no rows for a question the AI wrote in one line; and
#'   `ask_tokens`, `ask_cost_usd`: what asking about it took so far
#'   ([tfl_ai_api_ask()]).
#'   `tfl_ai_api_answer()`: invisibly, a row a request the answers touch:
#'   `request`, `questions` (the ids answered), `differs` (`TRUE` when an
#'   answer differs from the default taken, or answers a BLOCKER: the
#'   request is sent again by [tfl_ai_api_resend_answered()]).
#'   `tfl_ai_api_answer_withdraw()`: invisibly, a data frame of the answers
#'   taken back: `request`, `id`, `default` (what holds again, `NA` for none).
#' @seealso [tfl_ai_api_run()], [tfl_ai_decisions_read()].
#' @examples
#' \dontrun{
#' tfl_ai_api_questions("study")
#' tfl_ai_api_answer("study", list(Q1 = "TRT01P", Q3 = "the safety population"))
#' tfl_ai_api_answer_withdraw("study", "Q3")
#' tfl_ai_api_resend_answered("study")
#' }
#' @export
tfl_ai_api_questions <- function(study_dir) {
  q <- .ai_api_questions_read(study_dir)
  if (nrow(q)) {
    reqs <- tryCatch(tfl_ai_requests(study_dir)$request, error = function(e) character())
    q <- q[order(match(q$request, reqs), method = "radix"), , drop = FALSE]
  }
  ids <- if (nrow(q)) .ai_api_request_ids(study_dir) else list()
  dec <- tfl_ai_decisions_read(study_dir)
  q$default_taken <- .ai_api_default_taken(q$text)
  q$default_taken[q$blocker] <- NA_character_
  q$answered <- rep(FALSE, nrow(q))
  q$answer <- rep(NA_character_, nrow(q))
  for (i in seq_len(nrow(q))) {
    if (is.na(q$id[i])) next
    at <- .ai_api_decision_of(dec, q, i, ids)
    if (is.na(at)) next
    if (identical(dec$source[at], .ai_api_answer_source(q$id[i], q$request[i]))) {
      q$answered[i] <- TRUE
      q$answer[i] <- dec$decision[at]
    } else if (is.na(q$default_taken[i]) && !q$blocker[i]) {
      q$default_taken[i] <- dec$decision[at]
    }
  }
  p <- lapply(seq_len(nrow(q)), function(i) .ai_api_question_parts(q$text[i], q$default_taken[i]))
  # (the default given by its letter, "(a)" or "(a) TRT01A": the choice's text)
  for (i in seq_along(p)) {
    d <- p[[i]]$choices
    if (!q$blocker[i] && any(d$default) && grepl("^[(\uff08]?[a-zA-Z]([)\uff09]|$)", q$default_taken[i])) {
      q$default_taken[i] <- d$text[d$default]
    }
  }
  for (k in c("question", "where", "no_default")) q[[k]] <- vapply(p, `[[`, "", k)
  q$choices <- lapply(p, `[[`, "choices")
  q <- cbind(q, .ai_api_ask_cost(study_dir, q))
  rownames(q) <- NULL
  q
}

# The answers as a data frame: request (NA: any), id, answer
.ai_api_answers_frame <- function(answers) {
  if (is.data.frame(answers)) {
    a <- as.data.frame(answers, stringsAsFactors = FALSE)
    if (!all(c("id", "answer") %in% names(a))) .ai_api_stop("`answers` has the columns `id` and `answer`.")
    if (!"request" %in% names(a)) a$request <- NA_character_
  } else {
    if (!length(answers) || is.null(names(answers)) || any(!nzchar(names(answers)))) {
      .ai_api_stop("`answers` is a data frame (id, answer) or a named list: list(Q1 = \"...\").")
    }
    nm <- names(answers)
    has <- grepl(":", nm, fixed = TRUE)
    a <- data.frame(request = ifelse(has, trimws(sub(":[^:]*$", "", nm)), NA_character_),
                    id = trimws(sub("^.*:", "", nm)), answer = vapply(answers, function(x) as.character(x)[1L], ""),
                    stringsAsFactors = FALSE)
  }
  a$request <- as.character(a$request)
  a$id <- as.character(a$id)
  # (6-6-6-4-3: a decision is one line of the file: an answer's lines are joined, " / "
  # between them, so that a list of points keeps its sense)
  a$answer <- gsub("\\s*[\r\n]+\\s*", " / ", trimws(as.character(a$answer)))
  a[, c("request", "id", "answer")]
}

#' @rdname tfl_ai_api_questions
#' @export
tfl_ai_api_answer <- function(study_dir, answers) {
  a <- .ai_api_answers_frame(answers)
  # (no default of a send comes between the read and the write)
  unlock <- .ai_decisions_lock(study_dir)
  on.exit(unlock(), add = TRUE)
  q <- tfl_ai_api_questions(study_dir)
  at <- .ai_api_question_at(q, a)
  dec <- tfl_ai_decisions_read(study_dir)
  ids <- .ai_api_request_ids(study_dir)
  rows <- lapply(seq_len(nrow(a)), function(i) {
    r <- q$request[at[i]]
    id <- q$id[at[i]]
    k <- .ai_api_decision_of(dec, q, at[i], ids)
    data.frame(id = if (is.na(k)) NA_character_ else dec$id[k],
               scope = if (is.na(k)) paste(ids[[r]] %||% "all", collapse = ", ") else dec$scope[k],
               topic = if (is.na(k) || is.na(dec$topic[k])) paste(r, id) else dec$topic[k],
               decision = a$answer[i], source = .ai_api_answer_source(id, r), stringsAsFactors = FALSE)
  })
  # (a default's words as the AI wrote them, for an answer taken back)
  k <- match(vapply(rows, `[[`, "", "id"), dec$id, incomparables = NA)
  default <- lapply(k, function(k) if (grepl("^default\\s*,", dec$source[k])) list(decision = dec$decision[k], source = dec$source[k]))
  # 6-6-6-4: into decisions.md, the defaults' lines replaced
  tfl_ai_decisions_write(study_dir, do.call(rbind, rows))
  # (what each answer answers, kept with it: 6-6-6-4-2)
  now <- tfl_ai_decisions_read(study_dir)
  rec <- .ai_api_answers_read(study_dir)
  for (i in seq_len(nrow(a))) {
    k <- match(.ai_api_answer_source(q$id[at[i]], q$request[at[i]]), now$source)
    if (!is.na(k) && !is.na(now$id[k])) {
      kept <- default[[i]] %||% rec[[now$id[k]]]$default
      rec[[now$id[k]]] <- c(list(request = q$request[at[i]], id = q$id[at[i]], question = q$text[at[i]]),
                            if (length(kept)) list(default = kept))
    }
  }
  .ai_api_answers_write(study_dir, .ai_api_older_answers_drop(study_dir, rec, q[at, , drop = FALSE]))
  # 6-6-6-7: the same as the default taken, or not (a BLOCKER had none)
  differs <- q$blocker[at] | q$late[at] | !.ai_api_same(a$answer, q$default_taken[at])
  reqs <- unique(q$request[at])
  out <- data.frame(request = reqs,
                    questions = vapply(reqs, function(r) paste(q$id[at][q$request[at] == r], collapse = ", "), ""),
                    differs = vapply(reqs, function(r) any(differs[q$request[at] == r]), NA),
                    stringsAsFactors = FALSE)
  rownames(out) <- NULL
  # (the number said is what the file holds, read anew: an answer not there,
  # each under its own request, is an error)
  is <- tfl_ai_api_questions(study_dir)
  is <- is$answer[match(paste(q$request[at], q$id[at], sep = "\r"), paste(is$request, is$id, sep = "\r"))]
  gone <- unique(at)[!vapply(unique(at), function(j) isTRUE(.ai_api_same(is[match(j, at)], a$answer[max(which(at == j))])), NA)]
  if (length(gone)) {
    .ai_api_stop("Not every answer is in ai/decisions.md after the write: ", paste0(q$id[gone], " of ", q$request[gone], collapse = ", "),
                 ". Look at the file, and answer again.")
  }
  message(sprintf("Answered %d question%s in ai/decisions.md. Nothing was sent: ", length(unique(at)),
                  if (length(unique(at)) == 1L) "" else "s"),
          "tfl_ai_api_resend_answered() sends the requests an answer changes",
          if (any(out$differs)) paste0(" (", paste(out$request[out$differs], collapse = ", "), ")") else
            " (none: every answer is the default taken)", ".")
  invisible(out)
}

# The answers of a study that stand at another request's reports: earlier
# versions looked a default's line up by the question's number alone, and
# wrote the answer over another request's.  A data frame: request, id,
# decision (the line's id), at (its reports), own (the request's), other (the
# request whose question of that number lost its default, NA for none).  An
# answer that was lost altogether has left no trace: its question stands there
# without an answer
.ai_api_answers_misplaced <- function(study_dir) {
  dec <- tfl_ai_decisions_read(study_dir)
  ids <- .ai_api_request_ids(study_dir)
  rx <- "^(?:answered before|answer),\\s*(Q[0-9]+),\\s*(.*)$"
  src <- ifelse(is.na(dec$source), "", dec$source)
  at <- which(grepl(rx, src, perl = TRUE))
  request <- trimws(sub(rx, "\\2", src[at], perl = TRUE))
  scope <- lapply(strsplit(dec$scope[at], ",", fixed = TRUE), trimws)
  bad <- vapply(seq_along(at), function(i) {
    own <- ids[[request[i]]]
    length(own) > 0L && length(scope[[i]]) > 0L && !any(scope[[i]] %in% own) && all(scope[[i]] %in% unlist(ids, use.names = FALSE))
  }, NA)
  at <- at[bad]
  id <- sub(rx, "\\1", src[at], perl = TRUE)
  q <- if (length(at)) tfl_ai_api_questions(study_dir)
  other <- vapply(seq_along(at), function(i) {
    r <- names(ids)[vapply(ids, function(x) any(scope[[which(bad)[i]]] %in% x), NA)]
    hit <- r[r %in% q$request[q$id %in% id[i] & !q$answered & !q$blocker]]
    if (length(hit)) hit[1L] else NA_character_
  }, "")
  data.frame(request = request[bad], id = id, decision = dec$id[at], at = dec$scope[at],
             own = vapply(request[bad], function(r) paste(ids[[r]], collapse = ", "), "", USE.NAMES = FALSE),
             other = other, stringsAsFactors = FALSE)
}

# The rows of `q` (tfl_ai_api_questions()) that `a` (request -- NA: any --, id)
# names: one each, else a stop
.ai_api_question_at <- function(q, a) {
  vapply(seq_len(nrow(a)), function(i) {
    hit <- which(!is.na(q$id) & q$id == a$id[i] & (is.na(a$request[i]) | q$request == a$request[i]))
    if (!length(hit)) {
      .ai_api_stop("No question ", a$id[i], if (!is.na(a$request[i])) paste0(" of request ", a$request[i]),
                   ": see tfl_ai_api_questions().")
    }
    if (length(hit) > 1L) {
      .ai_api_stop("Requests ", paste(q$request[hit], collapse = ", "), " each have a question ", a$id[i],
                   ": give its request (\"<request>:", a$id[i], "\", or a `request` column).")
    }
    hit
  }, 0L)
}

#' @rdname tfl_ai_api_questions
#' @export
tfl_ai_api_answer_withdraw <- function(study_dir, questions) {
  if (!is.data.frame(questions)) {
    questions <- stats::setNames(rep(list(""), length(questions)), as.character(questions))
  } else questions$answer <- rep("", nrow(questions))
  a <- .ai_api_answers_frame(questions)
  unlock <- .ai_decisions_lock(study_dir)
  on.exit(unlock(), add = TRUE)
  q <- tfl_ai_api_questions(study_dir)
  at <- unique(.ai_api_question_at(q, a))
  at <- at[q$answered[at]]
  dec <- tfl_ai_decisions_read(study_dir)
  rec <- .ai_api_answers_read(study_dir)
  out <- data.frame(request = q$request[at], id = q$id[at], default = rep(NA_character_, length(at)), stringsAsFactors = FALSE)
  k <- match(.ai_api_answer_source(out$id, out$request), dec$source)
  source <- character(length(at))
  for (i in seq_along(at)) {
    was <- rec[[dec$id[k[i]]]]$default
    out$default[i] <- if (length(was$decision)) as.character(was$decision)[1L] else q$default_taken[at[i]]
    source[i] <- as.character(was$source %||% .ai_api_default_source(out$id[i], out$request[i]))[1L]
  }
  back <- !is.na(out$default) & nzchar(out$default)
  # (the default's line again, where it was; a question with none: no line)
  if (any(back)) {
    x <- dec[k[back], c("id", "scope", "topic"), drop = FALSE]
    x$decision <- out$default[back]
    x$source <- source[back]
    tfl_ai_decisions_write(study_dir, x)
  }
  if (any(!back)) {
    f <- file.path(study_dir, "ai", "decisions.md")
    .ai_decisions_put(readLines(f, warn = FALSE, encoding = "UTF-8")[-dec$line[k[!back]]], f)
  }
  if (length(at)) .ai_api_answers_write(study_dir, rec[setdiff(names(rec), dec$id[k])])
  message(sprintf("Took back %d answer%s in ai/decisions.md. Nothing was sent.", nrow(out), if (nrow(out) == 1L) "" else "s"))
  invisible(out)
}

#' Send again the AI API requests whose answers changed
#'
#' Sends again, with [tfl_ai_api_run()], each request with an answer
#' ([tfl_ai_api_answer()]) that differs from the default the AI took, or
#' that answers a BLOCKER (there was no default, so its report was not
#' written).  A request whose answers are all the defaults it took is not
#' sent (spec 6-6-6-7), nor one with no answer; both are listed with why.
#' Nothing is sent again until you call this (6-6-6-6).  The requests sent
#' get `ai/decisions.md` with the answers, and write their questions anew.
#'
#' @inheritParams tfl_ai_api_run
#' @return [tfl_ai_api_run()]'s data frame, of the requests sent (no rows
#'   when none is), with the requests not sent and why in the attribute
#'   `skipped` (a data frame: `request`, `reason`).
#' @seealso [tfl_ai_api_questions()].
#' @examples
#' \dontrun{
#' tfl_ai_api_answer("study", list(Q1 = "TRT01P"))
#' tfl_ai_api_resend_answered("study", dry_run = TRUE)
#' tfl_ai_api_resend_answered("study")
#' }
#' @export
tfl_ai_api_resend_answered <- function(study_dir, connection = NULL, dry_run = FALSE, effort = NULL,
                                       unread_ok = NULL) {
  a <- .ai_api_answered(study_dir)
  send <- a$send
  skipped <- a$skipped
  for (i in seq_len(nrow(skipped))) message("Not sent again: ", skipped$request[i], " -- ", skipped$reason[i])
  if (!length(send)) {
    message("No request to send again.")
    out <- data.frame(request = character(), rounds = integer(), status = character(), reason = character(),
                      n_questions = integer(), input_tokens = integer(), output_tokens = integer(),
                      cost_usd = numeric(), stringsAsFactors = FALSE)
    res <- .ai_api_result(out, NULL)
  } else {
    res <- tfl_ai_api_run(study_dir, requests = send, connection = connection, dry_run = dry_run, effort = effort,
                          unread_ok = unread_ok)
  }
  attr(res, "skipped") <- skipped
  res
}

# The requests an answer changes (6-6-6-6): list(send, skipped), skipped a
# data frame (request, reason)
.ai_api_answered <- function(study_dir) {
  q <- tfl_ai_api_questions(study_dir)
  q <- q[!is.na(q$id), , drop = FALSE]
  # (late: the drafts were written without the answer, whatever it is)
  q$differs <- q$answered & (q$blocker | q$late | !.ai_api_same(q$answer, q$default_taken))
  reqs <- unique(q$request)
  send <- reqs[vapply(reqs, function(r) any(q$differs[q$request == r]), NA)]
  rest <- setdiff(reqs, send)
  skipped <- data.frame(request = rest, reason = vapply(rest, function(r) {
    if (any(q$answered[q$request == r])) "every answer is the default it took" else "no question answered"
  }, ""), stringsAsFactors = FALSE)
  rownames(skipped) <- NULL
  list(send = send, skipped = skipped)
}
