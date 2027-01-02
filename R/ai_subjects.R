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
.ai_subject_ids_memo <- new.env(parent = emptyenv())

# A number as a count or a level is written ("12", "0.5"): alone in a text
# it names no one and stays ("0001" is not one)
.ai_plain_number <- function(x) grepl("^-?(0|[1-9][0-9]*)([.][0-9]+)?$", x)

# No ids: none read, or none given
.ai_no_ids <- list(subject = character(), all = character(), named = character(), other = character(), unread = character(), n = 0L)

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
# out of a running text; `named`, the variables that identify no one, and
# `other`, the numbers they have where they are few (a dose, a week)
.ai_ids_of <- function(d) {
  keyname <- tflspec::.subject_key()
  key <- d[[keyname]]
  several <- length(unique(key)) > 1L
  subject <- all <- other <- vector("list", length(d))
  named <- rep(FALSE, length(d))
  for (i in seq_along(d)) {
    nm <- names(d)[i]
    v <- d[[i]]
    label <- attr(v, "label", exact = TRUE)
    label <- if (is.character(label)) label[1L] else NA
    if (!isTRUE(.ai_identifies(nm, label)) && !.ai_identifies_values(v, key)) {
      named[i] <- TRUE
      u <- as.character(unique(v))
      if (length(u) <= 60L) other[[i]] <- u[grepl("^[0-9]+$", u)]
      next
    }
    u <- unique(trimws(as.character(unique(v))))
    u <- u[!is.na(u) & nzchar(u)]
    # (one value for every record -- the study's id, the data cutoff --
    # names no one)
    if (length(u) == 1L && several) next
    all[[i]] <- u
    if (toupper(nm) %in% c("SUBJID", toupper(keyname)) ||
        (.ai_names_subject(nm, label) && .ai_one_a_subject(v, key))) subject[[i]] <- u
  }
  one <- function(x) unique(as.character(unlist(x)))
  list(subject = one(subject), all = one(all), named = toupper(names(d)[named]), other = one(other))
}

# In `unread`, for a study whose data name no subject (none yet)
.ai_no_data <- "(no data)"

# The values that identify, in the study's datasets (spec/data.yml); none
# when none can be read.  `unread`: the datasets that could not be read now
# (their ids are not known), of `n` (NA: the list of them could not be read);
# .ai_no_data when no dataset is there, or none of them names a subject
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
    # (one put there with the size and the time of the last one is another:
    # a large file, slow to read whole, by its times)
    k <- paste(normalizePath(p, winslash = "/"), fi$size, as.numeric(fi$mtime), as.numeric(fi$ctime),
               if (fi$size <= 2e7) tools::md5sum(p))
    if (is.null(.ai_subject_ids_memo[[k]])) {
      ids <- tryCatch(suppressMessages(suppressWarnings(
        .ai_ids_of(tflspec::.ai_read_adam(p, z$dataset, st)))), error = function(e) NULL)
      if (is.null(ids)) return(NULL)
      .ai_subject_ids_memo[[k]] <- ids
    }
    .ai_subject_ids_memo[[k]]
  })
  one <- function(k) unique(as.character(unlist(lapply(got, `[[`, k), use.names = FALSE)))
  not <- vapply(got, is.null, NA)
  if (is.null(st)) return(utils::modifyList(.ai_no_ids, list(n = NA_integer_)))
  name <- vapply(seq_along(sets), function(i) as.character(sets[[i]]$dataset %||% names(sets)[i] %||% i)[1L], "")
  subject <- one("subject")
  list(subject = subject, all = one("all"), named = one("named"), other = one("other"), n = length(sets),
       unread = c(unique(name[not]), if (!length(subject) && !any(not)) .ai_no_data))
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

# How a text is compared: a letter or a digit of full width is the plain one,
# any dash is "-", any space is " ", an accented letter is the letter alone;
# accents written apart, soft hyphens, zero-width signs and \r are not there.
# list(text, at): the text so, and the place of each of its characters in `x`
# (base R has no Unicode normal forms; a study's IDs are Latin)
.ai_accented <- c(
  192L, 193L, 194L, 195L, 196L, 197L, 256L, 258L, 260L, 461L, 478L, 480L, 506L, 512L, 514L, 550L, 199L,
  262L, 264L, 266L, 268L, 270L, 200L, 201L, 202L, 203L, 274L, 276L, 278L, 280L, 282L, 516L, 518L, 552L,
  284L, 286L, 288L, 290L, 486L, 500L, 292L, 542L, 204L, 205L, 206L, 207L, 296L, 298L, 300L, 302L, 304L,
  463L, 520L, 522L, 308L, 310L, 488L, 313L, 315L, 317L, 209L, 323L, 325L, 327L, 504L, 210L, 211L, 212L,
  213L, 214L, 332L, 334L, 336L, 416L, 465L, 490L, 492L, 524L, 526L, 554L, 556L, 558L, 560L, 340L, 342L,
  344L, 528L, 530L, 346L, 348L, 350L, 352L, 536L, 354L, 356L, 538L, 217L, 218L, 219L, 220L, 360L, 362L,
  364L, 366L, 368L, 370L, 431L, 467L, 469L, 471L, 473L, 475L, 532L, 534L, 372L, 221L, 374L, 376L, 562L,
  377L, 379L, 381L, 224L, 225L, 226L, 227L, 228L, 229L, 257L, 259L, 261L, 462L, 479L, 481L, 507L, 513L,
  515L, 551L, 231L, 263L, 265L, 267L, 269L, 271L, 232L, 233L, 234L, 235L, 275L, 277L, 279L, 281L, 283L,
  517L, 519L, 553L, 285L, 287L, 289L, 291L, 487L, 501L, 293L, 543L, 236L, 237L, 238L, 239L, 297L, 299L,
  301L, 303L, 464L, 521L, 523L, 309L, 496L, 311L, 489L, 314L, 316L, 318L, 241L, 324L, 326L, 328L, 505L,
  242L, 243L, 244L, 245L, 246L, 333L, 335L, 337L, 417L, 466L, 491L, 493L, 525L, 527L, 555L, 557L, 559L,
  561L, 341L, 343L, 345L, 529L, 531L, 347L, 349L, 351L, 353L, 537L, 355L, 357L, 539L, 249L, 250L, 251L,
  252L, 361L, 363L, 365L, 367L, 369L, 371L, 432L, 468L, 470L, 472L, 474L, 476L, 533L, 535L, 373L, 253L,
  255L, 375L, 563L, 378L, 380L, 382L)
.ai_accented_base <- utf8ToInt(paste0(
  "AAAAAAAAAAAAAAAACCCCCDEEEEEEEEEEEEGGGGGGHHIIIIIIIIIIIIJKKLLLNNNNNOOOOOOOOOOOOOOOOOORRRRRSSSSSTTTUUUUUUUUUUUUUUUUUUWYYYYZZZ",
  "aaaaaaaaaaaaaaaacccccdeeeeeeeeeeeegggggghhiiiiiiiiiiijjkklllnnnnnoooooooooooooooooorrrrrssssstttuuuuuuuuuuuuuuuuuuwyyyyzzz"))
.ai_plain_text <- function(x) {
  x <- enc2utf8(x)
  if (!grepl("[^ -~\t\n]", x, perl = TRUE)) return(list(text = x, at = NULL))
  cp <- utf8ToInt(x)
  if (anyNA(cp)) return(list(text = x, at = NULL))
  wide <- cp >= 0xFF01L & cp <= 0xFF5EL
  cp[wide] <- cp[wide] - 0xFEE0L
  cp[(cp >= 0x2010L & cp <= 0x2015L) | cp %in% c(0x2043L, 0x2212L, 0x2E3AL, 0x2E3BL, 0x30FCL, 0xFE58L, 0xFE63L, 0xFF70L)] <- 45L
  cp[(cp >= 0x2000L & cp <= 0x200AL) | cp %in% c(0xA0L, 0x202FL, 0x205FL, 0x3000L)] <- 32L
  m <- match(cp, .ai_accented)
  cp[!is.na(m)] <- .ai_accented_base[m[!is.na(m)]]
  keep <- !((cp >= 0x300L & cp <= 0x36FL) | cp %in% c(0xADL, 0x200BL, 0x200CL, 0x200DL, 0x2060L, 0xFEFFL, 13L))
  list(text = intToUtf8(cp[keep]), at = which(keep))
}

# The same text with one plain sign for each character outside ASCII, the
# places as they were: a search in a long text of such characters counts
# from its start at each match (1 s for a kit's 190,000 characters, 0.03 s
# so).  Signs of their own: those of "subject" and "patient" (1 to 4) and the
# three that count people (5)
.ai_quick_text <- function(x) {
  cp <- utf8ToInt(x)
  if (anyNA(cp)) return(x)
  far <- which(cp > 126L)
  if (!length(far)) return(x)
  own <- match(cp[far], c(0x88abL, 0x9a13L, 0x8005L, 0x60a3L, 0x540dL, 0x4ebaL, 0x4f8bL))
  cp[far] <- c(1L, 2L, 3L, 4L, 5L, 5L, 5L)[own]
  cp[far][is.na(own)] <- 6L
  intToUtf8(cp)
}

# Where a text (one string) names a subject of `ids` (.ai_subject_ids()'s
# `subject`): a data frame of `start` and `len`, in the text's order, none
# inside another.  The one rule of what is taken out of a message
# (.ai_no_subjects()) and of what stops a send (.ai_send_gate()).  An id is
# seen in any case, however it is typed (.ai_plain_text()), with any or no
# sign between its parts ("zz 77 1003" of ZZ-77-1003), broken by a line's
# end after a sign, and inside a name ("plot_ZZ-77-1003.png"); without its
# first parts too ("77-1003"); its last part alone, when that is letters and
# digits.  An id, or a last part, of digits only ("1003") may be any number,
# or a part of another name (the 001 of the study DMY-001): a plain one is
# seen after the word subject or patient (or pt, id), or "the first:" alone.
.ai_id_places <- function(text, ids) {
  none <- data.frame(start = integer(), len = integer())
  if (is.na(text) || !nzchar(text) || !length(ids)) return(none)
  of <- .ai_ids_parts(ids)
  ids <- of$ids
  if (!length(ids) || (of$digit && !grepl("[0-9\uff10-\uff19]", text, perl = TRUE))) return(none)
  plain <- .ai_plain_text(text)
  text <- plain$text
  quick <- .ai_quick_text(text)
  got <- none
  take <- function(rx, keep = NULL, x = quick) {
    m <- gregexpr(rx, x, perl = TRUE)[[1L]]
    if (m[1L] < 0L) return(invisible())
    len <- attr(m, "match.length")
    k <- if (is.null(keep)) rep(TRUE, length(m)) else keep(substring(x, m, m + len - 1L))
    got <<- rbind(got, data.frame(start = as.integer(m)[k], len = len[k]))
  }
  of_text <- function(id) if (grepl("[^ -~]", id, perl = TRUE)) text else quick
  digits <- of$digits
  # the ids written out (only those in the text are looked for)
  here <- vapply(of$flat, grepl, NA, x = .ai_squash(text), fixed = TRUE, USE.NAMES = FALSE)
  for (k in which(here & !of$number)) {
    if (digits[k]) {
      long <- nchar(ids[k]) >= 6L
      take(paste0(if (long) "(?<![A-Za-z0-9./:-])" else "(?<![A-Za-z0-9_./:-])", ids[k],
                  if (long) "(?![A-Za-z0-9/:-]|[.][0-9])" else "(?![A-Za-z0-9_/:-]|[.][0-9])"))
    } else if (nchar(of$flat[k]) >= 6L && grepl("[0-9]", ids[k])) {
      take(paste0("(?i)", if (grepl("^[^A-Za-z]", ids[k])) "(?<![0-9])(?<!(?<![0-9])0[.])",
                  paste(vapply(of$parts[[k]], .ai_literal, ""), collapse = "[ \t_./-]*(?:[_./-][ \t]*\n[ \t]*)?"),
                  if (grepl("[0-9]$", ids[k])) "(?![0-9])" else "(?![A-Za-z0-9])"), x = of_text(ids[k]))
    } else {
      take(paste0(if (grepl("[0-9]", ids[k])) "(?i)", .ai_word(ids[k])), x = of_text(ids[k]))
    }
  }
  # without the first parts
  tails <- of$tails
  if (length(tails)) {
    take("(?<![A-Za-z0-9_./:-])[A-Za-z0-9]+(?:[_/-][A-Za-z0-9]+)+(?![A-Za-z0-9_/:-])",
         function(x) {
           x <- tolower(x)
           gsub("[_/]", "-", x) %in% tails |
             vapply(strsplit(x, "[_/]"), function(y) any(y %in% tails), NA)
         })
  }
  word <- of$word
  if (length(word)) {
    take("(?<![A-Za-z0-9])[A-Za-z0-9]{4,}(?![A-Za-z0-9])", function(x) tolower(x) %in% word)
  }
  if (length(of$numbers)) {
    # (not the id of something else: "site ID 101")
    take(paste0("(?i)(?:(?:subject|patient|participant|u?subjid|\001\002\003|\004\003",
                "|(?<![A-Za-z0-9_])pts?|(?<![A-Za-z0-9_])(?<![A-Za-z] )id",
                "|(?:randomi[sz]ation|screening) (?:id|no|number)(?![A-Za-z]))",
                "[^A-Za-z0-9\n]{0,6}(?:(?:id|no|number)[^A-Za-z0-9\n]{1,4})?",
                "|the first(?: is|:)[^A-Za-z0-9\n]{1,3})",
                "\\K[0-9]++(?![A-Za-z0-9_%]| ?\005|[.][0-9])"),
         function(x) x %in% of$numbers)
  }
  if (!nrow(got)) return(none)
  got <- got[order(got$start, -got$len), , drop = FALSE]
  end <- got$start + got$len
  got <- got[c(TRUE, got$start[-1L] >= cummax(end)[-nrow(got)]), , drop = FALSE]
  rownames(got) <- NULL
  # (the places in the text as it came)
  if (!is.null(plain$at)) {
    end <- plain$at[got$start + got$len - 1L]
    got$start <- plain$at[got$start]
    got$len <- end - got$start + 1L
  }
  got
}

# What .ai_id_places() looks for, worked out once for a study's ids: `ids`
# (as compared), `flat` (no signs), `parts`, `digits` (digits only), `number`
# (a plain number), `tails` (without the first parts), `word` and `numbers`
# (last parts), `digit` (no id without a digit)
.ai_squash <- function(x) gsub("[ \t\n_./-]+", "", tolower(x))
.ai_ids_parts_memo <- new.env(parent = emptyenv())
.ai_ids_parts <- function(ids) {
  if (identical(.ai_ids_parts_memo$of, ids)) return(.ai_ids_parts_memo$got)
  of <- ids
  ids <- unique(vapply(ids[!is.na(ids)], function(x) .ai_plain_text(x)$text, "", USE.NAMES = FALSE))
  ids <- ids[nchar(ids) >= 3L]
  digits <- grepl("^[0-9]+$", ids)
  parts <- lapply(strsplit(tolower(ids), "[ \t_./-]+"), function(x) x[nzchar(x)])
  tails <- unique(unlist(lapply(parts[lengths(parts) > 2L], function(x) {
    vapply(2:(length(x) - 1L), function(a) paste(x[a:length(x)], collapse = "-"), "")
  })))
  tails <- tails[nchar(gsub("-", "", tails, fixed = TRUE)) >= 6L & grepl("[0-9]", tails)]
  last <- unique(vapply(parts[lengths(parts) > 1L], function(x) x[length(x)], ""))
  # (one last part for all: no subject's)
  if (length(last) < 2L) last <- character()
  word <- last[nchar(last) >= 4L & grepl("[0-9]", last) & grepl("[a-z]", last)]
  got <- list(ids = ids, flat = .ai_squash(ids), parts = parts, digits = digits, number = digits & .ai_plain_number(ids),
              tails = tails, word = word, digit = all(grepl("[0-9]", ids)),
              numbers = c(ids[digits], last[nchar(last) >= 3L & grepl("^[0-9]+$", last)]))
  .ai_ids_parts_memo$of <- of
  .ai_ids_parts_memo$got <- got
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

.ai_send_clear <- new.env(parent = emptyenv())   # `ids` and the `texts` found clear of them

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
  if (is.na(data$n)) {
    .ai_api_error("subject", "Nothing was sent: the study's list of its datasets (spec/data.yml) could not be read, so it is not known whether a subject's ID is in what would go to the AI. Put it right and send again.")
  }
  if (data$n && length(data$unread) && !length(data$all)) {
    .ai_api_error("subject", "Nothing was sent: none of the study's datasets could be read, so it is not known whether a subject's ID is in what would go to the AI. Put the data files right and send again.")
  }
  # (everything but a picture's bytes and what the model signed of its own
  # thinking; a document's plain text under its title)
  texts <- function(x) {
    if (is.list(x)) {
      if (identical(x$type, "base64")) x$data <- NULL
      if (isTRUE(x$type %in% c("thinking", "redacted_thinking"))) x[c("signature", "data")] <- NULL
      if (identical(x$type, "document") && identical(x$source$type, "text") && is.character(x$source$data)) {
        return(paste0("=== ", x$title %||% "a document", " ===\n", paste(x$source$data, collapse = "\n")))
      }
      return(unlist(lapply(x, texts), use.names = FALSE))
    }
    if (is.character(x)) x
  }
  # (a text of the send before that named nobody is not looked through again
  # while the ids, read anew just now, are the same: a send repeated until the
  # network is back, the guide in each round of a talk)
  found <- NULL
  if (length(ids)) {
    all <- texts(body)
    seen <- if (identical(ids, .ai_send_clear$ids)) .ai_send_clear$texts
    found <- unique(unlist(lapply(setdiff(all, seen), .ai_send_found, ids = ids)))
    if (!length(found)) {
      .ai_send_clear$ids <- ids
      .ai_send_clear$texts <- all
    }
  }
  if (!length(found)) {
    left <- setdiff(data$unread, getOption("tflplanner.ai_unread_ok"))
    if (.ai_no_data %in% left) {
      .ai_api_error("subject", "Nothing was sent: the study's data give no subject's ID yet, so none could be looked for in what would go to the AI. Send again knowing this, or give the study its data first.")
    }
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
             if (.ai_no_data %in% unread) {
               t("The study's data give no subject's ID yet, so none was looked for in what is sent.")
             } else {
               sprintf(t("These datasets could not be read: %s. The subjects' IDs in them were not looked for in what is sent."),
                       paste(unread, collapse = ", "))
             })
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
  # (the others only: a subject's own were looked for by the one rule, which
  # leaves the 001 of the study DMY-001)
  ids <- setdiff(ids$all, ids$subject)
  quoted <- "\"[^\"\n]*\"|\u201c[^\u201d\n]*\u201d|\u2018[^\u2019\n]*\u2019"
  # (the texts pasted once: most ids are in none of them -- and only those
  # in them are then sorted)
  pasted <- paste(text[todo], collapse = "\n")
  ids <- .ai_text_ids(ids[vapply(ids, grepl, NA, x = pasted, fixed = TRUE, USE.NAMES = FALSE)])
  for (i in todo) {
    s <- text[i]
    for (id in ids[vapply(ids, grepl, NA, x = s, fixed = TRUE)]) {
      # (digits after a name and a hyphen are the name's)
      s <- gsub(paste0(if (grepl("^[0-9]+$", id)) "(?<![A-Za-z]-)", .ai_word(id)), "<subject>", s, perl = TRUE)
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
# the SPEC, whose quoted text is the correction.  The values of the data a
# message lists are said by the rule (.ai_values_said()); `values = FALSE`
# keeps them, for rows a person's own screen shows
.ai_gate <- function(study_dir) {
  ids <- NULL
  known <- NULL
  function(x, quoted = TRUE, values = TRUE) {
    if (!length(x) || !any(!is.na(x) & nzchar(x))) return(x)
    if (is.null(ids)) ids <<- .ai_subject_ids(study_dir)
    if (values) x <- .ai_values_said(x, study_dir, ids)
    if (quoted && is.null(known)) known <<- .ai_known_words(study_dir)
    .ai_ids_counted(.ai_no_subjects(.ai_ids_numbers(x, ids), ids, if (quoted) known))
  }
}

# Ids that are only numbers, where a message says what they are and
# .ai_id_places() does not look (it reads every text of a send, where
# "subjects 200" is a count): several of them after the word ("subjects 1001,
# 1002 and 1003"), and a key of the cell rtfreporter names, whatever its name
# ("cell : rowlabel = '1001', column 'A'").  A number whose name is another
# variable of the data (DOSE = '205'), one before a unit or a noun ("subjects:
# 205 records") and a bare one are not taken for an id.  `ids`: .ai_subject_ids()'s
.ai_ids_numbers <- function(x, ids) {
  numbers <- .ai_ids_parts(ids$subject)$numbers
  if (!length(numbers)) return(x)
  q <- "[\"'\u2018\u2019\u201c\u201d]"
  n <- paste0(q, "?[0-9]++(?![A-Za-z0-9_%]|[.][0-9]| ?(?:%|records?|rows?|subjects?|patients?|values?|of|days?|weeks?|months?|years?|mg)(?![A-Za-z]))", q, "?")
  several <- paste0(
    "(?i)(?:(?<!number of )(?:subjects?|patients?|participants?)|u?subjids?|(?<![A-Za-z0-9_])pts?|(?<![A-Za-z0-9_])(?<![A-Za-z] )ids?|the first(?: is|:))",
    "(?: (?:ids?|nos?|numbers?))?[^A-Za-z0-9\n]{1,6}\\K", n, "(?:(?: ?[,;/] ?(?:and |or )?| (?:and|or|&) )", n, ")*")
  # (in a text put on one line the cell's part ends at the values)
  cell <- "(?i)(?<![A-Za-z])cell {1,10}: .*?(?= +(?:first value|values) {0,10}:|\n|$)"
  key <- paste0("(?:([A-Za-z.][A-Za-z0-9._]*) = |(?<=column ))", q, "[0-9]+", q)
  out <- function(s, rx, f) {
    m <- gregexpr(rx, s, perl = TRUE)
    if (m[[1L]][1L] > 0L) regmatches(s, m) <- list(vapply(regmatches(s, m)[[1L]], f, "", USE.NAMES = FALSE))
    s
  }
  # (as far as they are ids, from the first)
  list_of <- function(l) {
    at <- gregexpr("[0-9]+", l)
    v <- regmatches(l, at)[[1L]]
    k <- cumprod(v %in% numbers) == 1
    if (!any(k)) return(l)
    v[k] <- "<subject>"
    regmatches(l, at) <- list(v)
    l
  }
  key_of <- function(z) {
    name <- if (grepl(" = ", z, fixed = TRUE)) sub(" = .*$", "", z)
    v <- sub("^.*[^0-9]([0-9]+).$", "\\1", z)
    if (!v %in% numbers || (if (is.null(name)) v %in% ids$other else toupper(name) %in% ids$named)) return(z)
    sub("[0-9]+(.)$", "<subject>\\1", z)
  }
  for (i in which(!is.na(x) & grepl("[0-9]{3}", x))) {
    x[i] <- out(out(enc2utf8(x[i]), several, list_of), cell, function(z) out(z, key, key_of))
  }
  x
}

# Several subjects in a row as their number: "<3 subjects>"
.ai_ids_counted <- function(x) {
  one <- "[\"'\u2018\u2019\u201c\u201d]?<subject>[\"'\u2018\u2019\u201c\u201d]?"
  rx <- paste0(one, "(?:(?: ?[,;/] ?(?:and |or )?| (?:and|or|&) )", one, ")+")
  at <- which(!is.na(x) & grepl(rx, x, perl = TRUE))
  for (i in at) {
    m <- gregexpr(rx, x[i], perl = TRUE)
    regmatches(x[i], m) <- list(vapply(regmatches(x[i], m)[[1L]], function(z) {
      sprintf("<%d subjects>", lengths(gregexpr("<subject>", z, fixed = TRUE)))
    }, "", USE.NAMES = FALSE))
  }
  x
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
  "pictures of its figures (not of a figure that shows single subjects; the words in a picture are not",
  "looked at). The rows of the data are never sent. A subject's ID in a text you wrote stops the send.",
  "An ID that is only a number may not be found: do not write one in an answer or a draft.")
