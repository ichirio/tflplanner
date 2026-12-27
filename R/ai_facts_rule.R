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
  } else out <- out[order(names(out))]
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
