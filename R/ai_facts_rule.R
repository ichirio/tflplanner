# ============================================================================
#  What of the data's own values may go to the AI: one rule (6-6-4-3-2)
# ----------------------------------------------------------------------------
#  A value of the data is a subject's own when one subject has it.  The AI
#  learns the codes, the categories, the visits and the parameters of a
#  study -- values that several subjects share, or that a code list names --
#  and never a single subject's words or result.  The rule is used by
#  everything that puts values of the data into a text for the AI:
#
#    - the ADaM summary (tfl_ai_adam_summary(): the values a variable has,
#      the codes a pair of variables gives);
#    - the check's "The values there are ..." (.ai_values_said());
#    - the words of a figure held back (.ai_fig_facts());
#    - the figure or table of an ARD by subject (.ai_by_subject()).
#
#  A value is listed when the variable has a code list (value labels, a
#  define's list) or when at least two subjects have it; the others are
#  said as a number ("and 3 values, each of one subject").  A factor is
#  held to the same limits as text.  A variable whose label says it is free
#  text (specify, verbatim, reported term, comment) lists none.
# ============================================================================

.ai_free_label_rx <- paste0("\\b(specify|specified|verbatim|reported terms?|comments?|remarks?|",
                            "free[- ]?text)\\b")

# Does a label say the variable is free text?  (vectorised; NA is no)
.ai_free_label <- function(label) {
  label <- as.character(label)
  !is.na(label) & grepl(.ai_free_label_rx, label, ignore.case = TRUE, perl = TRUE)
}

# How many subjects have each value of `v` (the variable's values as text;
# blanks and NA are no value), the factor's levels in their order, else in
# alphabetical order.  `key`: the subject of each record (no key: a record
# is a subject, the most careful count)
.ai_value_subjects <- function(v, key = NULL) {
  x <- as.character(v)
  ok <- !is.na(x) & nzchar(trimws(x))
  if (is.null(key) || length(key) != length(v)) key <- seq_along(v)
  key <- as.character(key)
  # (a record with no subject is its own: never a reason to list)
  none <- is.na(key) | !nzchar(key)
  key[none] <- paste0("\u0001", seq_along(key)[none])
  u <- unique(data.frame(x = x[ok], key = key[ok], stringsAsFactors = FALSE))
  n <- table(u$x)
  out <- stats::setNames(as.integer(n), names(n))
  if (is.factor(v)) {
    out <- out[intersect(levels(v), names(out))]
  } else if (length(out)) out <- out[order(names(out))]
  out
}

# The values of `v` the AI may be told: list(shown, alone, text).
#   `coded`: the variable has a code list: every value of it is shown;
#   `max`, `width`: at most this many values shown, none longer than this
#   (else none: the variable is not a short list of words).
# `text`: the values with " | " between them, and the number of those of one
# subject at the end ("and 3 values, each of one subject"); NA when none is
# shown.
.ai_values_shown <- function(v, key = NULL, coded = FALSE, max = 15L, width = 40L) {
  n <- .ai_value_subjects(v, key)
  none <- list(shown = character(), alone = 0L, text = NA_character_)
  if (!length(n)) return(none)
  show <- if (isTRUE(coded)) rep(TRUE, length(n)) else n >= 2L
  shown <- names(n)[show]
  alone <- sum(!show)
  if (!length(shown) || length(shown) > max || any(nchar(shown) > width)) return(none)
  text <- paste(shown, collapse = " | ")
  if (alone > 0L) {
    text <- paste0(text, " | ", .ai_values_alone(alone))
  }
  list(shown = shown, alone = alone, text = text)
}

.ai_values_alone <- function(n) {
  if (n == 1L) "and 1 value, of one subject" else sprintf("and %d values, each of one subject", n)
}

# Does a variable have a twin that is its code (AVISIT and AVISITN, PARAM and
# PARAMCD, ARM and ARMCD)?  The pair is the data's own code list: the values
# are the study's categories, not a subject's words.  A twin is the name with
# N or CD at its end (in either direction), one code for one value and one
# value for one code in the data, and not a code a subject (most codes of one
# subject each: a free text with a running number beside it).  AVALC with
# AVAL, a term with its coded term (AETERM, AEDECOD) are no twins.  The
# limits of number and length still hold (.ai_values_shown()).
.ai_has_twin <- function(d, name) {
  nm <- names(d)
  up <- toupper(nm)
  name <- toupper(name)
  base <- sub("(N|CD)$", "", name)
  twin <- c(if (base == name) paste0(name, c("N", "CD")) else base)
  twin <- nm[match(twin, up, nomatch = 0L)]
  if (!length(twin)) return(FALSE)
  v <- d[[match(name, up)]]
  key <- d[[tflspec::.subject_key()]]
  for (t in twin) {
    w <- d[[t]]
    ok <- !is.na(v) & !is.na(w) & nzchar(trimws(as.character(v))) & nzchar(trimws(as.character(w)))
    if (!any(ok)) next
    m <- unique(data.frame(a = as.character(v[ok]), b = as.character(w[ok]), stringsAsFactors = FALSE))
    if (anyDuplicated(m$a) || anyDuplicated(m$b)) next
    # (a code a subject: no list)
    if (!is.null(key) && length(key) == length(v)) {
      per <- tapply(as.character(key[ok]), as.character(w[ok]), function(z) length(unique(z)))
      if (length(per) > 1L && mean(per == 1L) > 0.5) next
    }
    return(TRUE)
  }
  FALSE
}

# ---- an analysis by subject is no summary --------------------------------------

# Does a column's name say it is the subject (the key, SUBJID, an identifier
# of one)?  The study, the parameter, the arm and the site are not
.ai_subject_var <- function(nm) {
  nm <- toupper(as.character(nm))
  nm %in% c(toupper(tflspec::.subject_key()), "SUBJID") ||
    (!grepl("^(STUDY|PARAM|TRT|ARM|SITE)", nm) && .ai_names_subject(nm))
}

# Does a report's ARD hold an analysis by subject -- the subject key (or a
# column that names a subject) in `by`, `strata` or `variables`, in an `ards`
# row under them -- or one of `method: custom` (not known what it holds)?
# Such an ARD is a row a subject: not a summary, so no picture, no axis
# values, no rows of its report go (6-6-4-3-2).
.ai_by_subject <- function(o) {
  keys <- c("by", "variables", "strata", "group", "groups", "across", "analysis_per", "var", "vars", "ards")
  strs <- function(x, key = "") {
    if (is.list(x)) {
      nm <- names(x) %||% rep("", length(x))
      unlist(lapply(seq_along(x), function(i) strs(x[[i]], if (nzchar(nm[i])) nm[i] else key)))
    } else if (is.character(x) && key %in% keys) as.character(x)
  }
  one <- function(a) {
    if (!is.list(a)) return(FALSE)
    if (identical(as.character(a$method %||% "")[1L], "custom")) return(TRUE)
    v <- unlist(strsplit(as.character(unlist(strs(a))), "[ ,+*:]+"))
    any(vapply(v[nzchar(v)], .ai_subject_var, NA))
  }
  any(vapply(c(o$ard$analyses, o$ard$ards), one, NA))
}

# ---- the check's "The values there are ..." ----------------------------------------

# The study's datasets as data frames (spec/data.yml's list), the ones that
# can be read
.ai_study_frames <- function(study_dir) {
  st <- tryCatch(suppressMessages(suppressWarnings(tflspec::tfl_read_study_spec(study_dir))),
                 error = function(e) NULL)
  out <- lapply(st$data$datasets %||% list(), function(z) {
    p <- z$path
    if (!is.character(p) || length(p) != 1L || is.na(p)) return(NULL)
    if (!grepl("^(/|~|[A-Za-z]:|\\\\\\\\)", p)) p <- file.path(study_dir, p)
    if (!file.exists(p)) return(NULL)
    tryCatch(suppressMessages(suppressWarnings(tflspec::.ai_read_adam(p, z$dataset, st))),
             error = function(e) NULL)
  })
  Filter(is.data.frame, out)
}

# What of a variable's values the AI may be told, over the study's datasets
# that have it: list(shown, alone, total)
.ai_values_of <- function(var, frames) {
  shown <- character()
  alone <- 0L
  total <- 0L
  for (d in frames) {
    k <- match(toupper(var), toupper(names(d)))
    if (is.na(k)) next
    v <- d[[k]]
    if (!is.factor(v) && !is.character(v)) next
    n <- .ai_value_subjects(v, d[[tflspec::.subject_key()]])
    total <- total + length(n)
    coded <- length(attr(v, "labels", exact = TRUE)) > 0L || .ai_has_twin(d, names(d)[k])
    ok <- if (coded) rep(TRUE, length(n)) else n >= 2L
    # (the limits of the ADaM summary: not a short list of words, none)
    if (any(nchar(names(n)[ok]) > 40L) || sum(ok) > 60L) next
    shown <- union(shown, names(n)[ok])
    alone <- alone + sum(!ok)
  }
  if (.ai_free_label(vapply(frames, function(d) {
    k <- match(toupper(var), toupper(names(d)))
    if (is.na(k)) NA_character_ else as.character(attr(d[[k]], "label", exact = TRUE) %||% NA)[1L]
  }, ""))[1L] %in% TRUE) shown <- character()
  list(shown = shown, alone = alone, total = total)
}

# A check's message "... have no X. The values there are A, B and 212 more.
# Change it with `where` ..." as the AI may have it: the values the ADaM
# summary lists for the variable, the others said as a number.  What the
# person reads on the screen is the check's own text; this is for what is
# sent and what is written to ai/status.md.
.ai_values_said <- function(msg, study_dir) {
  msg <- as.character(msg)
  rx <- "code list of (\\S+) have no (.*?)\\. The values there are (.*)\\. Change it with"
  hit <- which(!is.na(msg) & grepl("The values there are", msg, fixed = TRUE))
  if (!length(hit)) return(msg)
  frames <- NULL
  for (i in hit) {
    m <- regmatches(msg[i], regexec(rx, msg[i], perl = TRUE))[[1L]]
    if (length(m) < 4L) next
    if (is.null(frames)) frames <- if (is.null(study_dir)) list() else .ai_study_frames(study_dir)
    x <- .ai_values_of(m[2L], frames)
    said <- c(if (length(x$shown)) {
      paste0(paste0("\"", utils::head(x$shown, 8L), "\"", collapse = ", "),
             if (length(x$shown) > 8L) sprintf(" and %d more", length(x$shown) - 8L))
    }, if (x$alone > 0L) .ai_values_alone(x$alone))
    if (!length(said)) said <- "not listed: they are single subjects' (or free text)"
    said <- if (length(x$shown) && x$alone > 0L) paste(said, collapse = " ") else said
    start <- regexpr("The values there are ", msg[i], fixed = TRUE)
    tail <- sub("^.*?\\. Change it with", ". Change it with", substring(msg[i], start + nchar("The values there are ")), perl = TRUE)
    msg[i] <- paste0(substr(msg[i], 1L, start - 1L), "The values there are ", said, tail)
  }
  msg
}
