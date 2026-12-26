# ============================================================================
#  Nothing about single subjects goes to the AI (06-ai.md 6-6-4-3-2)
# ----------------------------------------------------------------------------
#  "The AI" is what tfl_ai_api_run() sends and what an agent reads under
#  ai/.  The gate is here and is used where those files are written
#  (tfl_ai_run(), tfl_ai_collect_answers(), the SPEC checks, the facts),
#  so the API route has it too.  It takes out of a text the values that
#  name a subject (and, as .ai_identifies() counts them, a site, an
#  investigator, a date), and any quoted value the AI does not have already.
# ============================================================================

# one read of a dataset's values a file version (path, time, size)
.ai_ids_memo <- new.env(parent = emptyenv())

# A number as a count or a level is written ("12", "0.5"): alone in a text
# it names no one and stays ("0001" is not one)
.ai_plain_number <- function(x) grepl("^-?(0|[1-9][0-9]*)([.][0-9]+)?$", x)

# No ids: none read, or none given
.ai_no_ids <- list(subject = character(), all = character(), unread = character(), n = 0L)

# Does a column's name (or label) say it identifies a subject?  Not a
# site's, an investigator's, a date's or a time's, though .ai_identifies()
# counts them
.ai_names_subject <- function(nm, label = NA) {
  nm <- toupper(as.character(nm))
  if (nm %in% c("SUBJID", toupper(tflspec::.subject_key()))) return(TRUE)
  if (grepl("^SITE|^INV|(DTC|DT|DTM|TM)$", nm) ||
      grepl("\\bsite\\b|investigator|\\bdate\\b|\\btime\\b", as.character(label), ignore.case = TRUE)) {
    return(FALSE)
  }
  grepl("SUBJ|ID[0-9]*N?$|INIT(S|IALS)?$|^(PAT|PT|SUB|RAND|SCR|SCRN|SCREEN)(NO|NUM|NAM)", nm) ||
    grepl("initials|(subject|patient|participant|screening|randomi[sz]ation).*\\b(id|identifier|no|num|number|name|code)\\b",
          as.character(label), ignore.case = TRUE)
}

# One value a subject, and no two subjects the same (`id`: each record's
# subject)
.ai_one_a_subject <- function(v, id) {
  if (is.null(id) || length(id) != length(v)) return(FALSE)
  ok <- !is.na(v) & !is.na(id)
  if (length(unique(v[ok])) != length(unique(id[ok]))) return(FALSE)
  m <- unique(data.frame(v = as.character(v[ok]), id = as.character(id[ok]), stringsAsFactors = FALSE))
  nrow(m) > 0L && !anyDuplicated(m$v) && !anyDuplicated(m$id)
}

# The identifying values of one dataset: `subject`, what names a subject
# (the key, SUBJID, and an identifier with one value a subject) -- only
# these hide a table or a figure --; `all`, every identifying value, taken
# out of a running text
.ai_ids_of <- function(d) {
  keyname <- tflspec::.subject_key()
  key <- d[[keyname]]
  several <- length(unique(key)) > 1L
  subject <- all <- vector("list", length(d))
  for (i in seq_along(d)) {
    nm <- names(d)[i]
    v <- d[[i]]
    label <- attr(v, "label", exact = TRUE)
    label <- if (is.character(label)) label[1L] else NA
    if (!isTRUE(.ai_identifies(nm, label)) && !.ai_identifies_values(v, key)) next
    u <- unique(trimws(as.character(unique(v))))
    u <- u[!is.na(u) & nzchar(u)]
    # (one value for every record -- the study's id, the data cutoff --
    # names no one)
    if (length(u) == 1L && several) next
    all[[i]] <- u
    if (toupper(nm) %in% c("SUBJID", toupper(keyname)) ||
        (.ai_names_subject(nm, label) && .ai_one_a_subject(v, key))) subject[[i]] <- u
  }
  list(subject = unique(as.character(unlist(subject))), all = unique(as.character(unlist(all))))
}

# The values that identify, in the study's datasets (spec/data.yml); none
# when none can be read.  `unread`: the datasets that could not be read now
# (their ids are not known), of `n`
.ai_subject_ids <- function(study_dir) {
  st <- tryCatch(suppressMessages(suppressWarnings(tflspec::tfl_read_study_spec(study_dir))),
                 error = function(e) NULL)
  sets <- st$data$datasets %||% list()
  got <- lapply(sets, function(z) {
    p <- z$path
    if (!is.character(p) || length(p) != 1L || is.na(p)) return(NULL)
    if (!grepl("^(/|~|[A-Za-z]:|\\\\\\\\)", p)) p <- file.path(study_dir, p)
    if (!file.exists(p)) return(NULL)
    fi <- file.info(p)
    k <- paste(normalizePath(p, winslash = "/"), fi$size, as.numeric(fi$mtime))
    if (is.null(.ai_ids_memo[[k]])) {
      ids <- tryCatch(suppressMessages(suppressWarnings(
        .ai_ids_of(tflspec::.ai_read_adam(p, z$dataset, st)))), error = function(e) NULL)
      if (is.null(ids)) return(NULL)
      .ai_ids_memo[[k]] <- ids
    }
    .ai_ids_memo[[k]]
  })
  one <- function(k) unique(as.character(unlist(lapply(got, `[[`, k), use.names = FALSE)))
  not <- vapply(got, is.null, NA)
  name <- vapply(seq_along(sets), function(i) as.character(sets[[i]]$dataset %||% names(sets)[i] %||% i)[1L], "")
  list(subject = one("subject"), all = one("all"), unread = unique(name[not]), n = length(sets))
}

# Which of a column's or a scale's labels are subjects' ids (`ids`).  A
# plain number counts only when most of the labels are ids: a row "1" or a
# tick "24" is not a subject
.ai_ids_among <- function(labels, ids) {
  v <- trimws(as.character(labels))
  if (!length(v) || !length(ids)) return(rep(FALSE, length(v)))
  full <- !is.na(v) & nzchar(v)
  exact <- full & v %in% ids
  plain <- .ai_plain_number(v)
  u <- unique(v[full])
  if (!length(u) || mean(u %in% ids) <= 0.5) exact <- exact & !plain
  text <- paste(v[full], collapse = "\n")
  inside <- .ai_text_ids(ids)
  inside <- inside[vapply(inside, grepl, NA, x = text, fixed = TRUE)]
  if (length(inside)) {
    exact <- exact | (full & vapply(v, function(x) any(vapply(inside, .ai_has_word, NA, text = x)), NA,
                                    USE.NAMES = FALSE))
  }
  exact
}

# What the AI has already, as one text: the files of ai/ it is given (the
# instructions, the ADaM summary, the requests), the drafts, the study's
# specs and the programs made from the drafts
.ai_known_words <- function(study_dir) {
  ai <- file.path(study_dir, "ai")
  ls <- function(d, pattern, recursive = FALSE) {
    list.files(d, pattern, full.names = TRUE, recursive = recursive)
  }
  own <- setdiff(ls(ai, "[.]md$"), file.path(ai, "status.md"))
  f <- c(own, ls(file.path(ai, "requests"), "[.]md$"), ls(file.path(ai, "knowledge"), "[.]md$"),
         ls(file.path(ai, "spec"), "[.]ya?ml$", TRUE), ls(file.path(study_dir, "spec"), "[.]ya?ml$", TRUE),
         ls(file.path(ai, "output"), "[.]R$"), file.path(study_dir, "study.yml"))
  f <- f[file.exists(f)]
  paste(unlist(lapply(f, function(x) {
    tryCatch(readLines(x, warn = FALSE, encoding = "UTF-8"), error = function(e) character())
  }), use.names = FALSE), collapse = "\n")
}

# `x` as a regular expression's literal, and whether `text` holds it as a
# whole word (the decimals of a number below 1 are none: the 0001 of a
# p-value <0.0001 is no subject 0001)
.ai_literal <- function(x) gsub("([][{}()+*^$|\\\\?.-])", "\\\\\\1", x)
.ai_word <- function(x) paste0("(?<![A-Za-z0-9_])(?<!(?<![0-9])0[.])", .ai_literal(x), "(?![A-Za-z0-9_])")
.ai_has_word <- function(text, word) grepl(.ai_word(word), text, perl = TRUE)

# The ids that may be taken out of a running text
.ai_text_ids <- function(ids) {
  ids <- ids[!is.na(ids) & nchar(ids) >= 3L & !.ai_plain_number(ids)]
  # (the longest first: a USUBJID before the SUBJID inside it)
  ids[order(-nchar(ids))]
}

# Is any of `x` (one text each) holding a subject's id?
.ai_holds_id <- function(x, ids) {
  x <- enc2utf8(as.character(x))
  x <- x[!is.na(x) & nzchar(x)]
  if (!length(x)) return(FALSE)
  all <- paste(x, collapse = "\n")
  for (id in .ai_text_ids(ids[vapply(ids, grepl, NA, x = all, fixed = TRUE, USE.NAMES = FALSE)])) {
    if (.ai_has_word(all, id)) return(TRUE)
  }
  FALSE
}

# Where a text (one string) names a subject of `ids` (.ai_subject_ids()'s
# `subject`): a data frame of `start` and `len`, in the text's order, none
# inside another.  The one rule of what is taken out of a message
# (.ai_no_subjects()) and of what stops a send (.ai_send_gate()).  An id is
# seen in any case and with any or no sign between its parts ("zz 77 1003" of
# ZZ-77-1003); without its first parts too ("77-1003"); its last part
# alone, when that is letters and digits.  An id, or a last part, of digits
# only ("1003") may be any number, or a part of another name (the 001 of the
# study DMY-001): a plain one is seen after the word subject or patient, or
# "the first:" alone.
.ai_id_places <- function(text, ids) {
  none <- data.frame(start = integer(), len = integer())
  ids <- unique(ids[!is.na(ids) & nchar(ids) >= 3L])
  if (is.na(text) || !nzchar(text) || !length(ids)) return(none)
  got <- none
  take <- function(rx, keep = function(x) rep(TRUE, length(x))) {
    m <- gregexpr(rx, text, perl = TRUE)[[1L]]
    if (m[1L] < 0L) return(invisible())
    len <- attr(m, "match.length")
    k <- keep(substring(text, m, m + len - 1L))
    got <<- rbind(got, data.frame(start = as.integer(m)[k], len = len[k]))
  }
  sep <- "[ \t_./-]"
  squash <- function(x) gsub(paste0(sep, "+"), "", tolower(x))
  digits <- grepl("^[0-9]+$", ids)
  parts <- lapply(strsplit(tolower(ids), paste0(sep, "+")), function(x) x[nzchar(x)])
  # the ids written out (only those in the text are looked for)
  flat <- squash(text)
  here <- vapply(squash(ids), grepl, NA, x = flat, fixed = TRUE, USE.NAMES = FALSE)
  for (k in which(here & !(digits & .ai_plain_number(ids)))) {
    if (digits[k]) {
      take(paste0("(?<![A-Za-z0-9_./:-])", ids[k], "(?![A-Za-z0-9_/:-]|[.][0-9])"))
    } else if (nchar(squash(ids[k])) >= 6L && grepl("[0-9]", ids[k])) {
      take(paste0("(?i)(?<![A-Za-z0-9_])(?<!(?<![0-9])0[.])",
                  paste(vapply(parts[[k]], .ai_literal, ""), collapse = paste0(sep, "*")), "(?![A-Za-z0-9_])"))
    } else {
      take(paste0(if (grepl("[0-9]", ids[k])) "(?i)", .ai_word(ids[k])))
    }
  }
  # without the first parts
  tails <- unique(unlist(lapply(parts[lengths(parts) > 2L], function(x) {
    vapply(2:(length(x) - 1L), function(a) paste(x[a:length(x)], collapse = "-"), "")
  })))
  tails <- tails[nchar(gsub("-", "", tails, fixed = TRUE)) >= 6L & grepl("[0-9]", tails)]
  if (length(tails)) {
    take("(?<![A-Za-z0-9_./:-])[A-Za-z0-9]+(?:[_/-][A-Za-z0-9]+)+(?![A-Za-z0-9_/:-])",
         function(x) gsub("[_/]", "-", tolower(x)) %in% tails)
  }
  last <- unique(vapply(parts[lengths(parts) > 1L], function(x) x[length(x)], ""))
  # (one last part for all: no subject's)
  if (length(last) < 2L) last <- character()
  word <- last[nchar(last) >= 4L & grepl("[0-9]", last) & grepl("[a-z]", last)]
  if (length(word)) {
    take("(?<![A-Za-z0-9_])[A-Za-z0-9]{4,}(?![A-Za-z0-9_])", function(x) tolower(x) %in% word)
  }
  number <- c(ids[digits], last[nchar(last) >= 3L & grepl("^[0-9]+$", last)])
  if (length(number)) {
    take(paste0("(?i)(?:(?:subject|patient|participant|u?subjid|\u88ab\u9a13\u8005|\u60a3\u8005)",
                "[^A-Za-z0-9\n]{0,6}(?:(?:id|no|number)[^A-Za-z0-9\n]{1,4})?",
                "|the first(?: is|:)[^A-Za-z0-9\n]{1,3})",
                "\\K[0-9]++(?![A-Za-z0-9_%]| ?[\u540d\u4eba\u4f8b]|[.][0-9])"),
         function(x) x %in% number)
  }
  if (!nrow(got)) return(none)
  got <- got[order(got$start, -got$len), , drop = FALSE]
  end <- got$start + got$len
  got <- got[c(TRUE, got$start[-1L] >= cummax(end)[-nrow(got)]), , drop = FALSE]
  rownames(got) <- NULL
  got
}

# The numbers of a text's lines that name a subject
.ai_id_lines <- function(text, ids) {
  text <- enc2utf8(paste(text, collapse = "\n"))
  at <- .ai_id_places(text, ids)$start
  if (!length(at)) return(integer())
  ends <- gregexpr("\n", text, fixed = TRUE)[[1L]]
  unique(findInterval(at, if (ends[1L] > 0L) ends else integer()) + 1L)
}

# A text with <subject> for each of them
.ai_ids_out <- function(text, ids) {
  p <- .ai_id_places(text, ids)
  for (k in rev(seq_len(nrow(p)))) {
    text <- paste0(substr(text, 1L, p$start[k] - 1L), "<subject>",
                   substr(text, p$start[k] + p$len[k], nchar(text)))
  }
  text
}

# 6-6-4-3-2, at the send itself: every text of the body (a Messages API
# body: its system blocks, every turn, whatever part of the app put it
# there) is looked at for the subjects' ids of the study's data; with one in
# it nothing is sent, and the error says which file and line hold it (the id
# itself is not in the message, which is kept in ai/api/).  Nothing is taken
# out of the text without a word.  A dataset that cannot be read has ids that
# are not known: nothing is sent, unless the person said to send without it
# (`unread_ok` of the senders, .ai_unread_said())
.ai_send_gate <- function(study_dir, body) {
  data <- .ai_subject_ids(study_dir)
  ids <- data$subject
  if (data$n && length(data$unread) && !length(data$all)) {
    .ai_api_error("subject", "Nothing was sent: none of the study's datasets could be read, so it is not known whether a subject's ID is in what would go to the AI. Put the data files right and send again.")
  }
  # (not the pictures' bytes, not the signatures of the model's thinking)
  texts <- function(x, name = "") {
    if (is.list(x)) {
      nm <- names(x) %||% rep("", length(x))
      return(unlist(lapply(seq_along(x), function(i) texts(x[[i]], nm[i]))))
    }
    if (is.character(x) && !name %in% c("data", "signature", "type", "model", "media_type")) x
  }
  found <- if (length(ids)) unique(unlist(lapply(texts(body), .ai_send_found, ids = ids)))
  if (!length(found)) {
    left <- setdiff(data$unread, getOption("tflplanner.ai_unread_ok"))
    if (length(left)) {
      .ai_api_error("subject", sprintf(
        "Nothing was sent: these datasets could not be read, so the subjects' IDs in them were not looked for: %s. Put the data files right, or send again knowing this.",
        paste(left, collapse = ", ")))
    }
    return(invisible(TRUE))
  }
  .ai_api_error("subject", sprintf(
    "Nothing was sent: a subject's ID of the study's data is in what would go to the AI. Take it out and send again: %s.",
    paste(found, collapse = "; ")))
}

# What the person typed for the AI, as it is: with a subject's id in it
# nothing goes on (the words are the person's to change)
.ai_typed <- function(study_dir, text) {
  if (length(.ai_id_lines(text, .ai_subject_ids(study_dir)$subject))) {
    .ai_api_error("subject", "Nothing was sent: a subject's ID of the study's data is in the text you typed. Take it out and send again.")
  }
  text
}

# The senders' `unread_ok`, for this send and the processes it starts
# (.ai_api_spawn_options()): gives options() to put back
.ai_unread_agreed <- function(unread_ok) {
  options(tflplanner.ai_unread_ok = union(getOption("tflplanner.ai_unread_ok"), as.character(unread_ok)))
}

# Said in the dialogs before a send: the datasets (`unread`) whose ids were
# not looked for
.ai_unread_said <- function(unread, t) {
  if (!length(unread)) return(NULL)
  shiny::div(class = "alert alert-warning py-2", role = "alert",
             sprintf(t("These datasets could not be read: %s. The subjects' IDs in them were not looked for in what is sent."),
                     paste(unread, collapse = ", ")))
}

# Where one text of a body holds an id: "ai/decisions.md line 12", by the
# "=== FILE: ===" line above it; a part of no file by its first words (none
# of the id's line itself)
.ai_send_found <- function(text, ids) {
  at <- .ai_id_lines(text, ids)
  if (!length(at)) return(NULL)
  lines <- strsplit(enc2utf8(text), "\n", fixed = TRUE)[[1L]]
  heads <- grep("^=== .* ===$", lines)
  vapply(at, function(i) {
    h <- heads[heads < i]
    if (!length(h)) return("the text of this message")
    h <- max(h)
    f <- sub("^=== FILE: (.*) ===$", "\\1", lines[h])
    if (!identical(f, lines[h])) return(sprintf("%s%s line %d", if (grepl("^(/|[A-Za-z]:)", f)) "" else "ai/", f, i - h))
    if (any(at == h)) "the text of this message" else gsub("^=== | ===$", "", lines[h])
  }, "")
}

# Texts without the subjects: an id as a whole word is <subject>; a value
# in quotes that is not in `known` is "<value>".  Backticked and unquoted
# names stay (what the draft needs fixing), and a number alone.  `known`
# NULL: the ids only (titles, headers, labels).  `ids`: .ai_subject_ids()'s
# list: the subjects' ids as .ai_id_places() finds them -- what the send
# would be stopped for is out --, the other identifying values as they are.
.ai_no_subjects <- function(text, ids, known = NULL) {
  if (!length(text)) return(text)
  text <- enc2utf8(as.character(text))
  todo <- which(!is.na(text) & nzchar(text))
  if (!is.list(ids)) ids <- list(all = ids)
  text[todo] <- vapply(text[todo], .ai_ids_out, "", ids = ids$subject, USE.NAMES = FALSE)
  ids <- ids$all
  quoted <- "\"[^\"\n]*\"|\u201c[^\u201d\n]*\u201d|\u2018[^\u2019\n]*\u2019"
  # (the texts pasted once: most ids are in none of them -- and only those
  # in them are then sorted)
  pasted <- paste(text[todo], collapse = "\n")
  ids <- .ai_text_ids(ids[vapply(ids, grepl, NA, x = pasted, fixed = TRUE, USE.NAMES = FALSE)])
  for (i in todo) {
    s <- text[i]
    for (id in ids[vapply(ids, grepl, NA, x = s, fixed = TRUE)]) {
      s <- gsub(.ai_word(id), "<subject>", s, perl = TRUE)
    }
    if (!is.null(known)) {
      m <- gregexpr(quoted, s, perl = TRUE)[[1L]]
      if (m[1L] > 0L) {
        len <- attr(m, "match.length")
        # (from the last: the places before it stay where they are)
        for (k in rev(seq_along(m))) {
          before <- substr(s, 1L, m[k] - 1L)
          q <- substr(s, m[k], m[k] + len[k] - 1L)
          val <- substr(q, 2L, nchar(q) - 1L)
          # (the name of a package or a function is no value of the data:
          # .ai_missing_package() reads it)
          if (!nzchar(val) || val %in% c("<subject>", "<value>") ||
              grepl("(package( called)?|function) $", before) ||
              (nzchar(known) && .ai_has_word(known, val))) next
          s <- paste0(before, substr(q, 1L, 1L), "<value>", substr(q, nchar(q), nchar(q)),
                      substr(s, m[k] + len[k], nchar(s)))
        }
      }
    }
    text[i] <- s
  }
  text
}

# The gate for a study's messages: a function of texts.  The data and the
# files are read at the first text there is, once.  `quoted`: a message of
# running R on the data, whose quoted values go too; FALSE for a check of
# the SPEC, whose quoted text is the correction
.ai_gate <- function(study_dir) {
  ids <- NULL
  known <- NULL
  function(x, quoted = TRUE) {
    if (!length(x) || !any(!is.na(x) & nzchar(x))) return(x)
    if (is.null(ids)) ids <<- .ai_subject_ids(study_dir)
    if (quoted && is.null(known)) known <<- .ai_known_words(study_dir)
    .ai_no_subjects(x, ids, if (quoted) known)
  }
}

# The line of a figure's facts that says its picture is not sent, and of a
# table's or a listing's that says its rows are left out
.ai_no_picture <- "The picture is not sent: it is not known to show summary values only."
.ai_rows_hidden <- "The rows are not shown: they are single subjects'."

# Does a built report's file (`out`: its RTF or PNG, from the study folder)
# hold single subjects?  By the facts beside it; with none to say it does
# not, it does
.ai_single_subjects <- function(study_dir, out) {
  f <- file.path(study_dir, sub("[.](rtf|png)$", "-facts.txt", out))
  if (!file.exists(f)) return(TRUE)
  x <- readLines(f, warn = FALSE, encoding = "UTF-8")
  any(c(.ai_no_picture, .ai_rows_hidden) %in% x) || any(grepl("the facts could not be read", x, fixed = TRUE))
}

# What goes to the AI, said before the first send or hand-over
.ai_sends_api <- paste(
  "The API is sent: the prompt files, each report's program, the numbers in its tables, and the",
  "pictures of its figures (not of a figure that shows single subjects). The rows of the data are",
  "never sent. A subject's ID found in a text to be sent stops the send. An ID that is only a number",
  "cannot be told from other numbers: do not write one in an answer or a draft.")
