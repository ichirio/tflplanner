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
.ai_no_ids <- list(subject = character(), all = character())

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
# when none can be read
.ai_subject_ids <- function(study_dir) {
  st <- tryCatch(suppressMessages(suppressWarnings(tflspec::tfl_read_study_spec(study_dir))),
                 error = function(e) NULL)
  got <- lapply(st$data$datasets %||% list(), function(z) {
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
  list(subject = one("subject"), all = one("all"))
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

# Where a text names a subject of `ids`: the numbers of its lines.  As
# .ai_holds_id(), but for an id of digits only ("001", "1001"): part of
# another name (the 001 of the study DMY-001) it is none, and a plain number
# is one only after the word subject or patient
.ai_id_lines <- function(text, ids) {
  lines <- strsplit(enc2utf8(paste(text, collapse = "\n")), "\n", fixed = TRUE)[[1L]]
  if (!length(lines) || !length(ids)) return(integer())
  hit <- rep(FALSE, length(lines))
  all <- paste(lines, collapse = "\n")
  digits <- grepl("^[0-9]+$", ids)
  named <- .ai_text_ids(ids[vapply(ids, grepl, NA, x = all, fixed = TRUE, USE.NAMES = FALSE)])
  for (id in named) {
    rx <- if (grepl("^[0-9]+$", id)) paste0("(?<![A-Za-z0-9_./:-])", id, "(?![A-Za-z0-9_/:-]|[.][0-9])") else .ai_word(id)
    hit <- hit | grepl(rx, lines, perl = TRUE)
  }
  number <- ids[digits & nchar(ids) >= 3L]
  if (length(number)) {
    said <- "(?i)(?:subject|patient|participant|u?subjid|\u88ab\u9a13\u8005|\u60a3\u8005)[^A-Za-z0-9\n]{0,6}(?:(?:id|no|number)[^A-Za-z0-9\n]{1,4})?\\K[0-9]+(?![A-Za-z0-9_%]|[.][0-9])"
    for (i in grep(said, lines, perl = TRUE)) {
      hit[i] <- hit[i] || any(regmatches(lines[i], gregexpr(said, lines[i], perl = TRUE))[[1L]] %in% number)
    }
  }
  which(hit)
}

# 6-6-4-3-2, at the send itself: every text of the body (a Messages API
# body: its system blocks, every turn, whatever part of the app put it
# there) is looked at for the subjects' ids of the study's data; with one in
# it nothing is sent, and the error says which file and line hold it (the id
# itself is not in the message, which is kept in ai/api/).  Nothing is taken
# out of the text without a word
.ai_send_gate <- function(study_dir, body) {
  ids <- .ai_subject_ids(study_dir)$subject
  if (!length(ids)) return(invisible(TRUE))
  # (not the pictures' bytes, not the signatures of the model's thinking)
  texts <- function(x, name = "") {
    if (is.list(x)) {
      nm <- names(x) %||% rep("", length(x))
      return(unlist(lapply(seq_along(x), function(i) texts(x[[i]], nm[i]))))
    }
    if (is.character(x) && !name %in% c("data", "signature", "type", "model", "media_type")) x
  }
  found <- unique(unlist(lapply(texts(body), .ai_send_found, ids = ids)))
  if (!length(found)) return(invisible(TRUE))
  .ai_api_error("subject", sprintf(
    "Nothing was sent: a subject's ID of the study's data is in what would go to the AI. Take it out and send again: %s.",
    paste(found, collapse = "; ")))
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
# NULL: the ids only (titles, headers, labels).
.ai_no_subjects <- function(text, ids, known = NULL) {
  if (!length(text)) return(text)
  text <- enc2utf8(as.character(text))
  todo <- which(!is.na(text) & nzchar(text))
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
    .ai_no_subjects(x, ids$all, if (quoted) known)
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
  "pictures of its figures (not of a figure that shows single subjects). Never sent: rows of",
  "single subjects and their IDs.")
