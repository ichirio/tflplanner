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
#  leave the list.
#
#  A question is its request, its words and its reports (.ai_api_question_id());
#  its number is only what is shown: a request sent again counts from Q1 anew.
#  Nothing is taken for the same question because it is alike.  So
#  ai/api/answers.yml keeps, by the id of each line of decisions.md that
#  answers a question or holds its default, the question; the lines follow it
#  to its new number when a reply comes in (.ai_api_answers_rebind()).
#  Which line holds where two speak of one matter is said once, in AGENTS.md:
#  a person's before a default, of the answers the newest -- each has its date.

# The sources of the lines: an answer; one whose question is not asked any more
# (6-6-6-4-2: still a decision of the file); one the person has changed since
# (it stays in the file for the person and is not sent); a default; one whose
# question is not asked any more.  `when`: when the answer was given
.ai_api_line_source <- function(kind, id, request, when = NA_character_) {
  paste0(kind, ", ", id, ", ", request, ifelse(is.na(when), "", paste0(", ", when)))
}
.ai_api_answer_when <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S")

# A question's words: its number, BLOCKER, its request, the places, the choices
# and the default it took aside
.ai_api_question_words <- function(text) {
  x <- sub("(?is)\\n\\s*(?:--\\s*)?(?:where|choices?|default taken|no default)\\s*[:\uff1a].*$", "", as.character(text),
           perl = TRUE)
  x <- sub("--\\s*default taken:.*$", "", x, ignore.case = TRUE)
  trimws(gsub("[\\s\u2028\u2029]+", " ", sub("^\\s*(-\\s*)?Q[0-9]+[:.]?\\s+(BLOCKER[:.]?\\s+)?", "", x), perl = TRUE))
}

# The same for "is it the same question" as it is typed: blanks and case aside.
# The AI may word the places and the choices otherwise when it is sent again
.ai_api_question_key <- function(text) tolower(.ai_api_question_words(text))

# What a question asks of what, within its request: list(reports, words).  The
# reports are those before the first colon, or in brackets, when only reports
# of the request stand there (`ids`); none named: all of them.  The request's
# own name in brackets is dropped (`request`; not known: the first brackets)
.ai_api_question_split <- function(text, ids = character(), request = NULL) {
  x <- .ai_api_question_words(text)
  m <- regmatches(x, regexec("^\\[([^]]*)\\]\\s*(.*)$", x))[[1L]]
  if (length(m) && (is.null(request) || identical(tolower(trimws(m[2L])), tolower(request)))) x <- m[3L]
  reports <- function(s) {
    of <- strsplit(trimws(s), "\\s*(?:,|\u3001|\u30fb|/|&|\\band\\b)\\s*", perl = TRUE)[[1L]]
    match(tolower(of[nzchar(of)]), tolower(ids))
  }
  m <- regmatches(x, regexec("^\\[([^]]*)\\]\\s*[:\uff1a]?(.*)$", x))[[1L]]
  if (!length(m)) m <- regmatches(x, regexec("^([^:\uff1a]*)[:\uff1a](.*)$", x))[[1L]]
  of <- if (length(m)) reports(m[2L])
  if (!length(of) || anyNA(of)) return(list(reports = ids, words = x))
  list(reports = ids[sort(unique(of))], words = trimws(m[3L]))
}

# A question, within its request, as one text to compare: its reports and its
# words
.ai_api_question_id <- function(text, ids = character(), request = NULL) {
  vapply(as.character(text), function(x) {
    q <- .ai_api_question_split(x, ids, request)
    paste0(paste(sort(tolower(q$reports)), collapse = ","), "|", tolower(q$words))
  }, "", USE.NAMES = FALSE)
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
# person's answer to one of its questions (id, decision; q: its number), read
# just before its message is made
.ai_api_answers_sent <- function(study_dir, request) {
  dec <- tfl_ai_decisions_read(study_dir)
  src <- .ai_api_sources(dec$source)
  at <- which(src$kind %in% "answer" & src$request %in% request)
  data.frame(dec[at, c("id", "decision"), drop = FALSE], q = src$id[at])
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
  old <- .ai_api_questions_read(study_dir)
  old <- old[old$request == request & old$id %in% now$q, , drop = FALSE]
  text <- vapply(questions, function(q) as.character(q$text %||% "")[1L], "")
  ids <- .ai_api_request_ids(study_dir)[[request]]
  old <- old[!.ai_api_question_id(old$text, ids, request) %in% .ai_api_question_id(text, ids, request), , drop = FALSE]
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

# The sources of decisions.md's lines taken apart: `kind` ("answer", "answered
# before", "replaced", "default", "default before"; NA another source), `id`
# the question's number, `request`, `when`.  Read as a person or an agent may
# write them, too: any case, blanks aside.  A default's request is NA in a line
# of before it was written (or of an agent on this PC), as is what is no
# request of `requests`
.ai_api_sources <- function(source, requests = character()) {
  rx <- paste0("(?i)^\\s*(answered before|answer|replaced|default before|default)\\s*,\\s*(Q[0-9]+)\\b\\s*,?\\s*(.*?)\\s*",
               "(?:,\\s*([0-9]{4}-[0-9]{2}-[0-9]{2}(?:[ T][0-9:]{5,8})?))?\\s*$")
  src <- ifelse(is.na(source), "", source)
  hit <- grepl(rx, src, perl = TRUE)
  get <- function(k) {
    x <- ifelse(hit, sub(rx, k, src, perl = TRUE), NA_character_)
    ifelse(nzchar(x), x, NA_character_)
  }
  out <- data.frame(kind = tolower(get("\\1")), id = toupper(get("\\2")), request = get("\\3"), when = get("\\4"), stringsAsFactors = FALSE)
  out$request[out$kind %in% "default" & !out$request %in% requests] <- NA_character_
  out
}

# What ai/api/answers.yml keeps of the line `k` of `dec`, when it is that
# line's: an id may have been given again after a line was taken out by hand
.ai_api_line_rec <- function(rec, dec, src, k) {
  r <- rec[[dec$id[k] %||% ""]]
  if (is.null(r) || is.na(src$kind[k]) || !identical(as.character(r$id %||% NA)[1L], src$id[k])) return(NULL)
  if (!is.na(src$request[k]) && !identical(as.character(r$request %||% NA)[1L], src$request[k])) return(NULL)
  r
}

# The question each line of `dec` is for (.ai_api_question_id()); NA where it
# is not kept
.ai_api_line_questions <- function(rec, dec, src, ids) {
  vapply(seq_len(nrow(dec)), function(k) {
    r <- .ai_api_line_rec(rec, dec, src, k)
    if (length(r$question)) .ai_api_question_id(r$question, ids[[r$request]], r$request)[1L] else NA_character_
  }, "")
}

# The words of a request's questions kept with their lines, before a reply
# numbers them anew: `rec` with those not known yet.  `fresh`: lines a reply
# just wrote, too (no: they are for the questions not written yet)
.ai_api_lines_tie <- function(study_dir, request, rec = .ai_api_answers_read(study_dir), fresh = TRUE) {
  q <- .ai_api_questions_read(study_dir)
  dec <- tfl_ai_decisions_read(study_dir)
  ids <- .ai_api_request_ids(study_dir)
  src <- .ai_api_sources(dec$source, names(ids))
  for (i in which(q$request == request & !is.na(q$id))) {
    for (k in .ai_api_lines_of(dec, q, i, ids, rec, fresh)$at) {
      if (is.na(dec$id[k]) || length(.ai_api_line_rec(rec, dec, src, k)$question)) next
      rec[[dec$id[k]]] <- list(request = request, id = q$id[i], question = q$text[i])
    }
  }
  rec
}

# A request's questions are written anew (a reply came): each of its lines in
# decisions.md follows its question.  An answer or a default whose question is
# asked now gets its number; else it is "answered before", or a "default
# before": still a decision, as the drafts were made with it, but no
# number's.  A default the reply just wrote (`new` in ai/api/answers.yml,
# .ai_api_merge()) is its own question's; so is a line of the file it says
# again under a number of its own (`says`), when the line's question is not
# asked.  Of one question: an answer takes the place of a default (which is
# kept with it, for when it is taken back), a new default that of the older.
# `questions`: the new ones (list(id, text)).  Called under the lock, before
# the questions file is written (the old file is read).
.ai_api_answers_rebind <- function(study_dir, request, questions) {
  rec <- .ai_api_lines_tie(study_dir, request, fresh = FALSE)
  dec <- tfl_ai_decisions_read(study_dir)
  ids <- .ai_api_request_ids(study_dir)
  src <- .ai_api_sources(dec$source, names(ids))
  of <- lapply(seq_len(nrow(dec)), function(k) .ai_api_line_rec(rec, dec, src, k))
  own <- vapply(seq_len(nrow(dec)), function(k) {
    from <- if (is.na(src$request[k])) of[[k]]$request else src$request[k]
    grepl("^D[0-9]+$", dec$id[k]) && identical(as.character(from), request) && !src$kind[k] %in% c(NA, "replaced")
  }, NA)
  if (!any(own)) return(invisible(0L))
  new_id <- vapply(questions, function(q) as.character(q$id %||% NA_character_)[1L], "")
  new_text <- vapply(questions, function(q) as.character(q$text %||% "")[1L], "")
  is_new <- vapply(of, function(r) isTRUE(r$new), NA)
  is_answer <- src$kind %in% c("answer", "answered before")
  # (the question each line is for now, by its place in `questions`)
  at <- match(.ai_api_line_questions(rec, dec, src, ids), .ai_api_question_id(new_text, ids[[request]], request))
  at[is_new] <- match(src$id[is_new], new_id)
  at[!own | is.na(new_id[at])] <- NA_integer_
  for (k in which(own & !is_answer & is.na(at))) {
    j <- match(of[[k]]$says %||% NA_character_, new_id)
    if (!is.na(j) && !j %in% at) at[k] <- j
  }
  kind <- ifelse(is_answer, ifelse(is.na(at), "answered before", "answer"), ifelse(is.na(at), "default before", "default"))
  gone <- rep(FALSE, nrow(dec))
  for (j in unique(at[!is.na(at)])) {
    a <- which(at %in% j & is_answer)
    d <- which(at %in% j & !is_answer)
    if (length(a)) {
      # (an answer that comes back beside a newer one of the same question)
      last <- a[order(src$when[a], a, na.last = FALSE)][length(a)]
      kind[a[dec$decision[a] != dec$decision[last]]] <- "replaced"
      # (the newest default: the one this reply took, else the one there)
      d1 <- c(d[is_new[d]], if (!length(of[[last]]$default)) d)
      if (length(d1)) of[[last]]$default <- .ai_api_default_kept(dec[d1[1L], ])
      gone[d] <- TRUE
    } else gone[d[!is_new[d] & dec$scope[d] %in% dec$scope[d[is_new[d]]]]] <- TRUE
  }
  to <- .ai_api_line_source(kind, ifelse(is.na(at), src$id, new_id[at]), request, src$when)
  for (k in which(own)) {
    r <- of[[k]]
    text <- if (is.na(at[k])) r$question else new_text[at[k]]
    rec[[dec$id[k]]] <- c(list(request = request, id = .ai_api_sources(to[k], request)$id), if (length(text)) list(question = text),
                          if (length(r$default)) list(default = r$default),
                          # (its question came back after another was asked: .ai_api_answers_newer())
                          if (kind[k] == "answer" && (isTRUE(r$back) || src$kind[k] == "answered before")) list(back = TRUE))
  }
  changed <- which(own & to != dec$source)
  if (length(changed)) {
    dec$source[changed] <- to[changed]
    tfl_ai_decisions_write(study_dir, dec[changed, , drop = FALSE])
  }
  if (any(gone)) {
    .ai_api_lines_drop(study_dir, dec$line[gone])
    rec <- rec[setdiff(names(rec), dec$id[gone])]
  }
  .ai_api_answers_write(study_dir, rec)
  invisible(length(changed))
}

# A default's line as it is kept with the answer that takes its place
.ai_api_default_kept <- function(d) list(decision = d$decision, source = d$source, topic = d$topic)

# Lines of decisions.md taken out (`line`: their places)
.ai_api_lines_drop <- function(study_dir, line) {
  f <- file.path(study_dir, "ai", "decisions.md")
  .ai_decisions_put(readLines(f, warn = FALSE, encoding = "UTF-8")[-line], f)
}

# The answers given before (6-6-6-4-2): the lines of decisions.md that are a
# person's answer to a question no longer asked -- request, id (the number
# it had), topic, question (NA for a line of before this was kept), answer,
# when (NA: not known), decision (the line's id).  They are still decisions
# of the file.
.ai_api_answers_before <- function(study_dir) {
  dec <- tfl_ai_decisions_read(study_dir)
  src <- .ai_api_sources(dec$source)
  q <- .ai_api_questions_read(study_dir)
  rec <- .ai_api_answers_read(study_dir)
  at <- which(src$kind %in% "answered before" | (src$kind %in% "answer" & !paste(src$request, src$id) %in% paste(q$request, q$id)))
  out <- data.frame(request = src$request[at], id = src$id[at], topic = dec$topic[at],
                    question = vapply(at, function(k) as.character(.ai_api_line_rec(rec, dec, src, k)$question %||% NA_character_)[1L], ""),
                    answer = dec$decision[at], when = src$when[at], decision = dec$id[at], stringsAsFactors = FALSE)
  rownames(out) <- NULL
  out
}

# The answers whose question came back in its old words while a newer answer
# of the request stands among those given before, which the AI goes by:
# request, id, when (the newer one's)
.ai_api_answers_newer <- function(study_dir, before = .ai_api_answers_before(study_dir)) {
  dec <- tfl_ai_decisions_read(study_dir)
  src <- .ai_api_sources(dec$source)
  rec <- .ai_api_answers_read(study_dir)
  out <- data.frame(request = character(), id = character(), when = character(), stringsAsFactors = FALSE)
  for (k in which(src$kind %in% "answer")) {
    if (!isTRUE(.ai_api_line_rec(rec, dec, src, k)$back)) next
    w <- before$when[before$request %in% src$request[k] & !is.na(before$when)]
    if (!is.na(src$when[k])) w <- w[w > src$when[k]]
    if (length(w)) out[nrow(out) + 1L, ] <- list(src$request[k], src$id[k], max(w))
  }
  out
}

# ai/decisions.md as it is sent: without the answers a newer one has replaced
.ai_api_decisions_block <- function(ai_dir) {
  f <- file.path(ai_dir, "decisions.md")
  if (!file.exists(f)) return(NULL)
  dec <- tfl_ai_decisions_read(dirname(ai_dir))
  gone <- dec$line[.ai_api_sources(dec$source)$kind %in% "replaced"]
  text <- .ai_api_file_block(ai_dir, "decisions.md")
  if (!length(gone)) return(text)
  # (the block has one line, the file's name, before the file's)
  paste0(paste(strsplit(text, "\n", fixed = TRUE)[[1L]][-(gone + 1L)], collapse = "\n"), "\n")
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
.ai_api_question_parts <- function(text, default = .ai_api_default_taken(text), ids = NULL, request = NULL) {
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
  if (is.null(ids)) head <- sub("^Q[0-9]+(\\s+BLOCKER)?\\s*(\\[[^]]*\\])?\\s*", "", head)
  # (the reports before the question, then a colon: the request's (`ids`), or
  # what reads like some where they are not known)
  head <- if (is.null(ids)) sub("^[A-Za-z0-9._, -]+(:\\s+|\uff1a\\s*)", "", head) else .ai_api_question_split(head, ids, request)$words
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

# The lines of decisions.md (`dec`, tfl_ai_decisions_read()) of question `i` of
# `q` (.ai_api_questions_read()'s): list(kind, at) -- its answer's, else its
# default's (several: one a report), else none.  A line is the question's when
# ai/api/answers.yml (`rec`) says so (.ai_api_question_id()).  One of which it
# says nothing (an earlier version's, an agent's on this PC, a person's own) is
# the question's by the request and the number in its source.  A default's
# without a request ("default, Q1"): when its scope has one of the request's
# reports (`ids`: every request's) -- or, on no report by name (a dataset,
# "all"), when no other request has a question of that number that took a
# default.  Several such lines that say different things: none is taken.
# A BLOCKER took none
.ai_api_lines_of <- function(dec, q, i, ids, rec, fresh = TRUE) {
  request <- q$request[i]
  src <- .ai_api_sources(dec$source, names(ids))
  of <- .ai_api_line_questions(rec, dec, src, ids)
  mine <- .ai_api_question_id(q$text[i], ids[[request]], request)
  # (one a reply just wrote, whose questions are not written yet, only where
  # the question has no other)
  is_new <- vapply(seq_len(nrow(dec)), function(k) isTRUE(.ai_api_line_rec(rec, dec, src, k)$new), NA)
  named <- function(kind) {
    at <- which(src$kind %in% kind & src$request %in% request)
    if (any(of[at] %in% mine)) return(at[of[at] %in% mine])
    at <- at[is.na(of[at]) & src$id[at] == q$id[i]]
    if (any(!is_new[at])) at[!is_new[at]] else if (fresh) at else integer()
  }
  at <- named("answer")
  if (length(at)) return(list(kind = "answer", at = at))
  none <- list(kind = "none", at = integer())
  if (isTRUE(q$blocker[i])) return(none)
  one <- function(at) if (length(unique(paste(dec$topic[at], dec$decision[at]))) > 1L) integer() else at
  at <- one(named("default"))
  if (!length(at)) {
    open <- which(grepl("^D[0-9]+$", dec$id) & src$kind %in% "default" & is.na(src$request) &
                    ((is.na(of) & src$id == q$id[i]) | of %in% mine))
    scope <- lapply(strsplit(dec$scope[open], ",", fixed = TRUE), trimws)
    has <- function(x) vapply(scope, function(s) any(s %in% x), NA)
    others <- any(q$request != request & q$id %in% q$id[i] & !q$blocker)
    at <- if (any(has(ids[[request]]))) one(open[has(ids[[request]])]) else if (!others) one(open[!has(unlist(ids, use.names = FALSE))])
  }
  if (length(at)) list(kind = "default", at = at) else none
}

# A question in the words of a decision's topic: an answer's line says what it
# answers, to the AI too (6-6-6-4).  With its reports where they are not all of
# the request's (`ids`); one line, and no colon in it (it ends the topic)
.ai_api_question_topic <- function(text, request, id, ids = character()) {
  q <- .ai_api_question_split(text, ids, request)
  x <- if (length(q$reports) < length(ids)) paste0(paste(q$reports, collapse = " and "), ", ", q$words) else q$words
  x <- trimws(gsub(":", ",", x, fixed = TRUE))
  # (a very long one: its beginning and its end, where the point often is)
  if (nchar(x) > 600L) x <- paste(substr(x, 1L, 350L), "...", substring(x, nchar(x) - 243L))
  if (nzchar(x)) x else paste(request, id)
}

# The topic of an answer's line: the AI's own, where it had a default for the
# question, and the question's words (`words`) -- two questions may have one topic
.ai_api_answer_topic <- function(topic, words) {
  if (is.na(topic) || grepl("^\\S+ Q[0-9]+$", topic) || identical(topic, words)) return(words)
  if (grepl(" -- ", topic, fixed = TRUE)) topic else paste(topic, "--", words)
}

# The answers' lines of before, without their question's words, given them
# before a request is sent: the AI is sent the file
.ai_api_topics_in_words <- function(study_dir) {
  unlock <- .ai_decisions_lock(study_dir)
  on.exit(unlock(), add = TRUE)
  dec <- tfl_ai_decisions_read(study_dir)
  src <- .ai_api_sources(dec$source)
  rec <- .ai_api_answers_read(study_dir)
  q <- .ai_api_questions_read(study_dir)
  ids <- .ai_api_request_ids(study_dir)
  topic <- dec$topic
  for (k in which(src$kind %in% c("answer", "answered before"))) {
    text <- .ai_api_line_rec(rec, dec, src, k)$question
    if (!length(text) && src$kind[k] == "answer") text <- q$text[q$request %in% src$request[k] & q$id %in% src$id[k]]
    if (length(text) == 1L) topic[k] <- .ai_api_answer_topic(topic[k], .ai_api_question_topic(text, src$request[k], src$id[k], ids[[src$request[k]]]))
  }
  new <- which(topic != dec$topic)
  dec$topic <- topic
  if (length(new)) tfl_ai_decisions_write(study_dir, dec[new, , drop = FALSE])
  invisible(length(new))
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
#' default) gets a new line, its scope the question's reports and its topic
#' the question's words.  A question is its request, its words and its
#' reports: its answer follows it when the request is sent again and the
#' questions get other numbers.  The file's
#' other lines are kept.  Answering a question again replaces its answer,
#' also when the AI asked it anew and the answer given before was kept: the
#' older one stays in the file, marked `replaced`, and is not sent.  Each
#' answer's line has its date; of two answers on one matter the AI goes by
#' the newest.  The same text given again gets a new date where another
#' answer of the request has been given since: it holds from now on.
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
#'   `request`.  One with no answer is left as it is.  An answer to a
#'   question not asked any more: the id of its line in `ai/decisions.md`
#'   (`"D3"`).
#' @return `tfl_ai_api_questions()`: a data frame, a row a question:
#'   `request`, `id`, `text`, `blocker`, `default_taken` (the default the
#'   AI took; `NA` for a BLOCKER), `answered`, `answer`, `answered_at` (when;
#'   `NA`, not known: an earlier version's); `late`: answered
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
    # (the study was prepared again without the request: nobody asks it now)
    if (length(reqs)) q <- q[q$request %in% reqs, , drop = FALSE]
    q <- q[order(match(q$request, reqs), method = "radix"), , drop = FALSE]
  }
  ids <- if (nrow(q)) .ai_api_request_ids(study_dir) else list()
  dec <- tfl_ai_decisions_read(study_dir)
  rec <- if (nrow(q)) .ai_api_answers_read(study_dir)
  q$default_taken <- .ai_api_default_taken(q$text)
  q$default_taken[q$blocker] <- NA_character_
  q$answered <- rep(FALSE, nrow(q))
  q$answer <- rep(NA_character_, nrow(q))
  q$answered_at <- rep(NA_character_, nrow(q))
  for (i in seq_len(nrow(q))) {
    if (is.na(q$id[i])) next
    l <- .ai_api_lines_of(dec, q, i, ids, rec)
    at <- l$at[1L]
    if (is.na(at)) next
    if (identical(l$kind, "answer")) {
      q$answered[i] <- TRUE
      q$answer[i] <- dec$decision[at]
      q$answered_at[i] <- .ai_api_sources(dec$source[at])$when
    } else if (is.na(q$default_taken[i]) && !q$blocker[i]) {
      q$default_taken[i] <- dec$decision[at]
    }
  }
  p <- lapply(seq_len(nrow(q)), function(i) .ai_api_question_parts(q$text[i], q$default_taken[i], as.character(ids[[q$request[i]]]), q$request[i]))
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
  a$question <- if ("question" %in% names(a)) as.character(a$question) else rep(NA_character_, nrow(a))
  a[, c("request", "id", "answer", "question")]
}

#' @rdname tfl_ai_api_questions
#' @export
tfl_ai_api_answer <- function(study_dir, answers) {
  a <- .ai_api_answers_frame(answers)
  no <- is.na(a$answer) | !nzchar(a$answer)
  if (any(no)) .ai_api_stop("No text for ", paste(a$id[no], collapse = ", "), ": nothing was written. tfl_ai_api_answer_withdraw() takes an answer back.")
  # (no default of a send comes between the read and the write)
  unlock <- .ai_decisions_lock(study_dir)
  on.exit(unlock(), add = TRUE)
  q <- tfl_ai_api_questions(study_dir)
  at <- .ai_api_question_at(q, a, study_dir)
  dec <- tfl_ai_decisions_read(study_dir)
  ids <- .ai_api_request_ids(study_dir)
  rec <- .ai_api_answers_read(study_dir)
  src <- .ai_api_sources(dec$source, names(ids))
  none <- unique(q$request[at][lengths(ids[q$request[at]]) == 0L])
  if (length(none)) .ai_api_stop("The study has no request ", paste(none, collapse = ", "), " with reports: nothing was written.")
  # (a question given twice in one call: the last answer)
  for (i in which(!duplicated(at, fromLast = TRUE))) {
    r <- q$request[at[i]]
    id <- q$id[at[i]]
    l <- .ai_api_lines_of(dec, q, at[i], ids, rec)
    k <- l$at
    if (l$kind == "answer" && all(dec$decision[k] == a$answer[i])) {
      # (the same text again: it holds from now on, when the person has given
      # another answer of the request since)
      since <- src$kind %in% c("answer", "answered before") & src$request %in% r & !seq_along(src$when) %in% k & !is.na(src$when)
      if (any(since & (is.na(src$when[k[1L]]) | src$when > src$when[k[1L]]), na.rm = TRUE)) {
        x <- dec[k, , drop = FALSE]
        x$source <- .ai_api_line_source("answer", id, r, .ai_api_answer_when())
        tfl_ai_decisions_write(study_dir, x)
        for (d in dec$id[k]) rec[[d]]$back <- NULL
        dec <- tfl_ai_decisions_read(study_dir)
        src <- .ai_api_sources(dec$source, names(ids))
      }
      next
    }
    words <- .ai_api_question_topic(q$text[at[i]], r, id, ids[[r]])
    kept <- lapply(k, function(k) if (l$kind == "default") .ai_api_default_kept(dec[k, ]) else .ai_api_line_rec(rec, dec, src, k)$default)
    x <- if (length(k)) dec[k, , drop = FALSE] else
      data.frame(id = NA_character_, scope = paste(.ai_api_question_split(q$text[at[i]], ids[[r]], r)$reports, collapse = ", "), topic = NA_character_, decision = NA_character_, source = NA_character_, line = NA_integer_)
    x$topic <- vapply(x$topic, .ai_api_answer_topic, "", words = words)
    x$decision <- a$answer[i]
    x$source <- .ai_api_line_source("answer", id, r, .ai_api_answer_when())
    # 6-6-6-4: into decisions.md: in a default's place; an answer changed gets a
    # line of its own, the older one stays for the person
    if (l$kind == "answer") {
      old <- dec[k, , drop = FALSE]
      old$source <- .ai_api_line_source("replaced", src$id[k], r, src$when[k])
      x$id <- NA_character_
      x$line <- NA_integer_
      x <- rbind(old, x)
    }
    was <- dec
    tfl_ai_decisions_write(study_dir, x)
    dec <- tfl_ai_decisions_read(study_dir)
    src <- .ai_api_sources(dec$source, names(ids))
    # (what each line answers, kept with it: 6-6-6-4-2)
    now <- if (l$kind == "default") k else setdiff(seq_len(nrow(dec)), seq_len(nrow(was)))
    for (n in seq_along(now)) {
      rec[[dec$id[now[n]]]] <- c(list(request = r, id = id, question = q$text[at[i]]),
                                 if (length(kept) >= n && length(kept[[n]])) list(default = kept[[n]]))
    }
  }
  .ai_api_answers_write(study_dir, rec)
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
  src <- .ai_api_sources(dec$source)
  at <- which(src$kind %in% c("answer", "answered before"))
  request <- src$request[at]
  scope <- lapply(strsplit(dec$scope[at], ",", fixed = TRUE), trimws)
  bad <- vapply(seq_along(at), function(i) {
    own <- ids[[request[i]]]
    length(own) > 0L && length(scope[[i]]) > 0L && !any(scope[[i]] %in% own) && all(scope[[i]] %in% unlist(ids, use.names = FALSE))
  }, NA)
  at <- at[bad]
  id <- src$id[at]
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
# names: one each, else a stop.  With the question's words in it (`question`:
# the screen's), by those: its number may be another by now
.ai_api_question_at <- function(q, a, study_dir) {
  vapply(seq_len(nrow(a)), function(i) {
    of <- is.na(a$request[i]) | q$request == a$request[i]
    if (!is.na(a$question[i])) {
      hit <- which(of & !is.na(q$id) & .ai_api_question_key(q$text) == .ai_api_question_key(a$question[i]))
      if (length(hit) == 1L) return(hit)
      .ai_api_stop("The question ", a$id[i], " of ", a$request[i], " is not asked any more as it stood there (a reply came in): nothing was saved.")
    }
    hit <- which(!is.na(q$id) & q$id == a$id[i] & of)
    if (!length(hit)) {
      old <- .ai_api_questions_read(study_dir)
      old <- setdiff(old$request[old$id %in% a$id[i] & (is.na(a$request[i]) | old$request == a$request[i])], q$request)
      if (length(old)) {
        .ai_api_stop("The study has no request ", paste(old, collapse = ", "), " any more (it was prepared again): ", a$id[i],
                     " is not asked now, nothing was written.")
      }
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
  dec <- tfl_ai_decisions_read(study_dir)
  ids <- .ai_api_request_ids(study_dir)
  rec <- .ai_api_answers_read(study_dir)
  src <- .ai_api_sources(dec$source, names(ids))
  # (one given before, by its line's id)
  by_line <- grepl("^D[0-9]+$", a$id)
  before <- which(dec$id %in% a$id[by_line] & src$kind %in% "answered before")
  if (!all(a$id[by_line] %in% dec$id[before])) {
    .ai_api_stop("No answer given before in the line ", paste(setdiff(a$id[by_line], dec$id[before]), collapse = ", "), " of ai/decisions.md: nothing was written.")
  }
  at <- unique(.ai_api_question_at(q, a[!by_line, , drop = FALSE], study_dir))
  at <- at[q$answered[at]]
  lines <- c(lapply(at, function(i) .ai_api_lines_of(dec, q, i, ids, rec)$at), as.list(before))
  out <- data.frame(request = c(q$request[at], src$request[before]), id = c(q$id[at], src$id[before]),
                    default = c(q$default_taken[at], rep(NA_character_, length(before))), stringsAsFactors = FALSE)
  gone <- integer()
  for (i in seq_along(lines)) {
    kind <- if (i > length(at)) "default before" else "default"
    for (k in lines[[i]]) {
      was <- .ai_api_line_rec(rec, dec, src, k)
      default <- as.character(was$default$decision %||% out$default[i])[1L]
      rec[[dec$id[k]]] <- NULL
      out$default[i] <- if (nzchar(default)) default else NA_character_
      if (is.na(out$default[i])) {
        gone <- c(gone, k)
        next
      }
      dec$decision[k] <- default
      dec$topic[k] <- was$default$topic %||% sub(" -- .*$", "", dec$topic[k])
      # (its source as it was, unless the question has another number by now)
      of <- .ai_api_sources(as.character(was$default$source %||% NA)[1L], names(ids))
      dec$source[k] <- if (kind == "default" && of$id %in% out$id[i]) was$default$source else .ai_api_line_source(kind, out$id[i], out$request[i])
      text <- if (i > length(at)) was$question else q$text[at[i]]
      rec[[dec$id[k]]] <- c(list(request = out$request[i], id = out$id[i]), if (length(text)) list(question = text))
    }
  }
  # (the default's line again, where it was; a question with none: no line)
  back <- setdiff(unlist(lines), gone)
  if (length(back)) tfl_ai_decisions_write(study_dir, dec[back, , drop = FALSE])
  if (length(gone)) .ai_api_lines_drop(study_dir, dec$line[gone])
  if (nrow(out)) .ai_api_answers_write(study_dir, rec)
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
