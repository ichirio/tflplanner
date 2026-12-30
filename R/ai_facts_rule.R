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
#    - the messages of the check and of a build (.ai_values_said(), in
#      .ai_gate()): the forms it knows, then every other sentence;
#    - the words of a figure held back (.ai_fig_facts());
#    - the figure or table of an ARD by subject (.ai_by_subject());
#    - the rows of a table and the labels of a figure of groups: a category
#      one subject has is not named (.ai_alone_words()).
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
  if (is.null(key) || length(key) != length(v)) key <- seq_along(v)
  key <- as.character(key)
  # (a record with no subject is its own: never a reason to list)
  none <- is.na(key) | !nzchar(key)
  key[none] <- paste0("\u0001", seq_along(key)[none])
  values <- unique(x)
  values <- values[!is.na(values) & nzchar(trimws(values))]
  at <- match(x, values)
  ok <- !is.na(at)
  subjects <- unique(key)
  # (a value and a subject as one number: a laboratory's records are many)
  pair <- unique((at[ok] - 1) * length(subjects) + match(key[ok], subjects))
  out <- stats::setNames(tabulate((pair - 1) %/% length(subjects) + 1, length(values)), values)
  if (is.factor(v)) out[intersect(levels(v), names(out))] else out[order(names(out))]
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
    # (a code a subject, a single word with the number 1 among them: no list)
    if (is.null(key) || length(key) != length(v)) key <- seq_along(v)
    if (mean(.ai_value_subjects(ifelse(ok, as.character(w), NA), key) == 1L) > 0.5) next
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

# Where an analysis names what its rows are of
.ai_group_keys <- c("by", "variables", "variable", "strata", "group", "groups", "across", "analysis_per", "per", "var", "vars")

# The calls of a code: each of its arguments with a name, list(name, value).
# NULL when it does not parse
.ai_named_args <- function(code) {
  e <- tryCatch(str2expression(as.character(unclass(code))), error = function(err) NULL)
  if (is.null(e)) return(NULL)
  out <- list()
  walk <- function(x) {
    if (is.expression(x) || is.call(x)) {
      nm <- names(x) %||% rep("", length(x))
      for (i in seq_along(x)) {
        v <- x[[i]]
        if (missing(v)) next
        if (nzchar(nm[i])) out[[length(out) + 1L]] <<- list(name = nm[i], value = v)
        walk(v)
      }
    }
  }
  walk(e)
  out
}

# Does a report's ARD hold an analysis by subject -- the subject key (or a
# column that names a subject, or one made from it: LINE = USUBJID) in `by`,
# `strata` or `variables`, in an `ards` row under them, in the same arguments
# of its R (`args: !r by = USUBJID`)?  Such an ARD is a row a subject: not a
# summary, so no picture, no axis values, no rows of its report go
# (6-6-4-3-2).  Of an analysis of one's own code (`method: custom`) the SPEC
# does not say what it holds: its ARD does (.ai_ard_by_subject())
.ai_by_subject <- function(o) {
  # (the texts of a list by the key they stand under)
  texts <- function(x, keys, key = "") {
    if (is.list(x)) {
      nm <- names(x) %||% rep("", length(x))
      return(unlist(lapply(seq_along(x), function(i) texts(x[[i]], keys, if (nzchar(nm[i])) nm[i] else key))))
    }
    if (is.character(x) && key %in% keys) as.character(unclass(x))
  }
  rows <- c(o$ard$analyses, o$ard$ards, o$ard$analysis_data, Filter(is.list, o$data %||% list()))
  rows <- Filter(is.list, rows)
  # (the columns made from the subject's: by their names in a derive or a
  # step's R; again, as one may be made from another)
  code <- unlist(lapply(rows, function(r) c(
    if (is.list(r$derive) && length(names(r$derive))) paste(names(r$derive), "=", vapply(r$derive, function(x) as.character(x)[1L], "")),
    unlist(strsplit(as.character(texts(r, "derive")), " | ", fixed = TRUE)), texts(r, c("then", "code", "post", "join")))))
  args <- lapply(code, .ai_named_args)
  # (a derive `X = expr` on its own is no call: read as one)
  args <- c(args, lapply(code, function(x) .ai_named_args(paste0("list(", x, ")"))))
  args <- unlist(args, recursive = FALSE)
  made <- character()
  is_subject <- function(v) any(vapply(v, .ai_subject_var, NA)) || any(v %in% made)
  repeat {
    new <- unlist(lapply(args, function(a) if (!a$name %in% made && is_subject(all.vars(a$value))) a$name))
    # (what counts the subjects is no subject)
    new <- setdiff(new, c(made, .ai_group_keys, "id", "data"))
    if (!length(new)) break
    made <- c(made, new)
  }
  one <- function(a) {
    v <- unlist(strsplit(as.character(texts(a, .ai_group_keys)), "[ ,+*:()\"|]+"))
    r <- c(.ai_named_args(paste0("list(", paste(texts(a, "args"), collapse = ", "), ")")),
           if (.ai_is_custom(a)) .ai_named_args(paste(texts(a, "code"), collapse = "\n")))
    if (length(texts(a, "args")) && is.null(r)) return(TRUE)
    r <- Filter(function(x) x$name %in% .ai_group_keys, r)
    v <- c(v, unlist(lapply(r, function(x) c(all.vars(x$value), Filter(is.character, as.list(x$value))))))
    v <- as.character(v)
    is_subject(v[nzchar(v)])
  }
  any(vapply(Filter(is.list, c(o$ard$analyses, o$ard$ards)), one, NA))
}

.ai_is_custom <- function(a) is.list(a) && identical(as.character(a$method %||% "")[1L], "custom")

# Has a report an analysis of its own code?
.ai_has_custom <- function(o) any(vapply(c(o$ard$analyses, o$ard$ards), .ai_is_custom, NA))

# Is an ARD, as built, a row a subject?  A subject's id among its groups' or
# variables' levels (or in any other text of it); ten combinations of them
# and more, each of one record (N is 1); as many levels of one group as a
# dataset has subjects (`n`); or the same row again and again, which only
# records are.  `NULL`, or what is no ARD: not known, so yes
.ai_ard_by_subject <- function(ard, ids = .ai_no_ids, n = integer()) {
  if (!is.data.frame(ard) || !all(c("variable", "stat_name", "stat") %in% names(ard))) return(TRUE)
  chr <- function(v) {
    if (!is.list(v)) return(as.character(v))
    vapply(v, function(x) if (length(x) && !is.function(x[[1L]])) as.character(x[[1L]])[1L] else NA_character_, "")
  }
  keep <- setdiff(names(ard), c("stat", "stat_fmt", "stat_label", "fmt_fun", "fmt_fn", "warning", "error", "stat_name",
                                "output_id", "analysis_id", "population_id", "context"))
  d <- as.data.frame(lapply(as.data.frame(ard)[keep], chr), stringsAsFactors = FALSE)
  for (v in d) {
    u <- unique(v[!is.na(v)])
    if (length(u) && (.ai_holds_id(u, ids$subject) || any(.ai_ids_among(u, ids$subject)))) return(TRUE)
  }
  a <- if (is.null(ard$analysis_id)) rep("", nrow(ard)) else as.character(ard$analysis_id)
  key <- do.call(paste, c(d, list(sep = "\r")))
  if (any(tapply(key, paste(a, key, ard$stat_name, sep = "\r"), length) > 9L)) return(TRUE)
  levels <- d[grepl("^group[0-9]+_level$", names(d))]
  if (any(vapply(levels, function(v) length(unique(v[!is.na(v)])) %in% n[n >= 10L], NA))) return(TRUE)
  one <- ard$stat_name %in% "N"
  count <- suppressWarnings(as.numeric(chr(ard$stat)))
  any(vapply(split(which(one), a[one]), function(i) length(unique(key[i])) >= 10L && all(count[i] %in% 1), NA))
}

# ---- what the study's data have, by the rule ----------------------------------------

# one read of a dataset's values a file version
.ai_facts_memo <- new.env(parent = emptyenv())

# The text variables of one dataset, a list by name: `n` the subjects of each
# value, `coded` whether it has a code list, `never` whether no value of it is
# told (free text by its label), `ids` whether it identifies
.ai_facts_of <- function(d) {
  key <- d[[tflspec::.subject_key()]]
  out <- lapply(names(d), function(nm) {
    v <- d[[nm]]
    if (!is.factor(v) && !is.character(v)) return(NULL)
    label <- as.character(attr(v, "label", exact = TRUE) %||% NA)[1L]
    ids <- isTRUE(.ai_identifies(nm, label)) || .ai_identifies_values(v, key)
    list(n = if (ids) stats::setNames(integer(), character()) else .ai_value_subjects(v, key), ids = ids,
         never = .ai_free_label(label),
         coded = !ids && (length(attr(v, "labels", exact = TRUE)) > 0L || .ai_has_twin(d, nm)))
  })
  names(out) <- toupper(names(d))
  structure(Filter(Negate(is.null), out), subjects = length(unique(key[!is.na(key)])), told = .ai_told_of(d))
}

# Every value of one dataset, numbers and dates too, for a sentence of no
# known form (.ai_rest_said()): `shared` (two subjects have it, or a code list
# names it), `alone` (the others: of one subject, or of a free text), `names`
# (the variables, and the parameters' codes).  A subject's id is left to the
# ids' own rule (.ai_no_subjects())
.ai_told_of <- function(d) {
  key <- d[[tflspec::.subject_key()]]
  shared <- alone <- character()
  for (nm in names(d)) {
    v <- d[[nm]]
    if (is.list(v) || .ai_subject_var(nm)) next
    n <- .ai_value_subjects(v, key)
    two <- if (.ai_free_label(as.character(attr(v, "label", exact = TRUE) %||% NA)[1L])) {
      logical(length(n))
    } else if (length(attr(v, "labels", exact = TRUE)) || .ai_has_twin(d, nm)) {
      !logical(length(n))
    } else {
      n >= 2L
    }
    shared <- c(shared, names(n)[two])
    alone <- c(alone, names(n)[!two])
  }
  codes <- unlist(lapply(d[toupper(names(d)) == "PARAMCD"], function(v) unique(as.character(v))), use.names = FALSE)
  list(shared = unique(trimws(shared)), alone = unique(trimws(alone)), names = c(names(d), codes))
}

# Those of the study's datasets (spec/data.yml's list) that can be read: list(sets,
# codelists -- the SPEC's --, subjects -- how many each has)
.ai_study_facts_of <- function(study_dir) {
  st <- tryCatch(suppressMessages(suppressWarnings(tflspec::tfl_read_study_spec(study_dir))),
                 error = function(e) NULL)
  sets <- st$data$datasets %||% list()
  out <- lapply(sets, function(z) {
    p <- z$path
    if (!is.character(p) || length(p) != 1L || is.na(p)) return(NULL)
    if (!grepl("^(/|~|[A-Za-z]:|\\\\\\\\)", p)) p <- file.path(study_dir, p)
    if (!file.exists(p)) return(NULL)
    fi <- file.info(p)
    k <- paste(normalizePath(p, winslash = "/"), fi$size, as.numeric(fi$mtime), as.numeric(fi$ctime))
    if (is.null(.ai_facts_memo[[k]])) {
      .ai_facts_memo[[k]] <- tryCatch(suppressMessages(suppressWarnings(
        .ai_facts_of(tflspec::.ai_read_adam(p, z$dataset, st)))), error = function(e) NULL)
    }
    .ai_facts_memo[[k]]
  })
  # (not all read: what a value of the data is, cannot be told)
  unread <- is.null(st) || any(vapply(out, is.null, NA))
  named <- vapply(seq_along(sets), function(i) as.character(sets[[i]]$dataset %||% names(sets)[i] %||% i)[1L], "")
  out <- Filter(Negate(is.null), out)
  list(sets = out, unread = unread, names = named, codelists = st$codelists, subjects = vapply(out, function(d) as.integer(attr(d, "subjects") %||% 0L), 1L))
}

# The words of the data one subject alone has (or of a free text), which the
# AI does not have from the study's own files: what a table's rows and a
# figure's labels do not show it.  Words: a letter in them, three characters or more
.ai_alone_words <- function(study_dir) {
  sets <- .ai_study_facts_of(study_dir)$sets
  one <- function(f) if (f$ids) NULL else if (f$never) names(f$n) else if (!f$coded) names(f$n)[f$n == 1L]
  told <- function(f) if (!f$ids && !f$never) names(f$n)[f$coded | f$n > 1L]
  words <- unique(trimws(unlist(lapply(sets, function(d) lapply(d, one)), use.names = FALSE)))
  # (a term one subject has as it was written, "ALOPECIA", and many have as it is
  # coded, "Alopecia", is not one subject's)
  shared <- unlist(lapply(sets, function(d) lapply(d, told)), use.names = FALSE)
  words <- words[!tolower(words) %in% tolower(trimws(shared)) & nchar(words) >= 3L & grepl("[[:alpha:]]", words)]
  if (!length(words)) return(character())
  known <- .ai_known_words(study_dir)
  words[!(vapply(words, grepl, NA, x = known, fixed = TRUE) & .ai_known_label(words, known))]
}

.ai_alone_said <- "(one subject's value)"

# Labels and cells without those words (`alone`): each a whole text, or
# (`within`: a title) a word of it
.ai_alone_out <- function(x, alone, within = FALSE) {
  if (!length(alone) || !length(x)) return(x)
  if (!within) {
    # (its indent stays: the row's place in the table)
    hit <- which(tolower(.ai_label(x)) %in% tolower(alone))
    x[hit] <- paste0(sub("^([\\h\\v]*).*$", "\\1", x[hit], perl = TRUE), .ai_alone_said)
    return(x)
  }
  text <- paste(x, collapse = "\n")
  for (w in alone[vapply(alone, grepl, NA, x = text, fixed = TRUE)]) {
    x <- gsub(.ai_word(w), .ai_alone_said, x, perl = TRUE)
  }
  x
}

# ---- the check's "The values there are ..." ----------------------------------------

# What of a variable's values the AI may be told, over the study's datasets
# (`facts`: .ai_study_facts_of()'s): list(shown, alone, other -- how many more
# there are that are not listed).  The limits are the ADaM summary's
.ai_values_of <- function(var, facts) {
  var <- toupper(var)
  max <- if (grepl(.ai_adam_key_vars, var)) 60L else 15L
  shown <- character()
  alone <- other <- 0L
  for (d in facts$sets) {
    f <- d[[var]]
    if (is.null(f)) next
    ok <- if (f$ids || f$never) rep(FALSE, length(f$n)) else f$coded | f$n > 1L
    if (sum(ok) > max || any(nchar(names(f$n)[ok]) > 40L)) ok[] <- FALSE
    shown <- union(shown, names(f$n)[ok])
    one <- !ok & f$n == 1L
    alone <- alone + sum(one)
    other <- other + sum(!ok & !one)
  }
  # (the study's own code list is in its SPEC, which the AI has)
  k <- match(var, toupper(names(facts$codelists)))
  cl <- if (!is.na(k)) facts$codelists[[k]]
  list(shown = shown, alone = alone, other = other, codes = .ai_list_codes(cl))
}

# A code list's codes as spec/ writes them: rows with `value`, or a vector
.ai_list_codes <- function(cl) {
  if (is.null(cl)) return(character())
  if (is.list(cl)) {
    return(as.character(unlist(lapply(cl, function(x) if (is.list(x)) x$value else x), use.names = FALSE)))
  }
  as.character(names(cl) %||% cl)
}

# Those values as the text of a sentence
.ai_values_text <- function(x, quote = TRUE) {
  v <- union(x$shown, x$codes)
  q <- if (quote) function(z) paste0("\"", z, "\"") else identity
  said <- c(if (length(v)) paste0(paste(q(utils::head(v, 8L)), collapse = ", "),
                                  if (length(v) > 8L) sprintf(" and %d more", length(v) - 8L)),
            if (x$alone > 0L) .ai_values_alone(x$alone),
            if (x$other > 0L) sprintf("%s%d %s, not listed", if (length(v) || x$alone > 0L) "and " else "", x$other,
                                      if (x$other == 1L) "value" else "values"))
  if (!length(said)) return("not listed")
  if (!length(v)) said[1L] <- sub("^and ", "", said[1L])
  paste(said, collapse = " ")
}

# A message of the check or of a build as the AI may have it: the sentences
# of a known form first (.ai_values_listed()), then whatever value of the
# data is still in it (.ai_rest_said()).  A subject's id goes first, by the
# ids' own rule (.ai_ids_numbers(), .ai_no_subjects()), in every sentence.
# `ids`: .ai_subject_ids()'s list, from a caller that has read it
.ai_values_said <- function(msg, study_dir, ids = NULL) {
  msg <- as.character(msg)
  if (all(is.na(msg) | !nzchar(msg))) return(msg)
  if (is.null(ids) && !is.null(study_dir)) ids <- .ai_subject_ids(study_dir)
  if (!is.null(ids)) msg <- .ai_no_subjects(.ai_ids_numbers(msg, ids), ids["subject"])
  # (the data are read once a call)
  got <- NULL
  facts <- function() {
    if (is.null(got)) {
      # (no study folder: no data whose values a sentence could hold)
      got <<- if (is.null(study_dir)) list(sets = list(), codelists = NULL) else .ai_study_facts_of(study_dir)
    }
    got
  }
  .ai_rest_said(.ai_flag_said(.ai_values_listed(msg, facts), facts), study_dir, facts())
}

# The sentences of a known form: the values they list of the data by the rule,
# the others said as a number; what it says of one subject alone left out.
# What the person reads on the screen is the message's own text; this is for
# what is sent and what is written for the agent (ai/status.md, the repairs):
# .ai_gate().  Each line by itself: a text may hold several.
.ai_values_listed <- function(msg, data) {
  msg <- as.character(msg)
  rx <- paste0("The values there are |its values are |^.*worst_var \\S+: |of the data \\(|; the missing row of ",
               "|that the study's code list |has none of the data's values \\(",
               "|: PARAM has \\d+ texts in |: one and the same PARAM \\(")
  hit <- which(!is.na(msg) & grepl(rx, msg, perl = TRUE))
  if (!length(hit)) return(msg)
  facts <- NULL
  values <- function(var) {
    if (is.null(facts)) facts <<- data()
    .ai_values_of(var, facts)
  }
  # (a sentence begun on a line and not ended there -- a value with a line
  # break, or a form not known here: what follows is values, on this line and
  # on the next ones, so nothing more of the message goes)
  open <- FALSE
  # (a sentence that lists values: its variable, and where the list stands)
  list_in <- function(s, rx_var, from, to, quote) {
    at <- regexpr(from, s, fixed = TRUE)
    if (at < 0L) return(s)
    head <- substr(s, 1L, at + nchar(from) - 1L)
    rest <- substring(s, at + nchar(from))
    end <- max(gregexpr(to, rest, fixed = TRUE)[[1L]])
    var <- regmatches(head, regexec(rx_var, head, perl = TRUE))[[1L]]
    # (a sentence not of this form: nothing of what follows)
    said <- if (length(var) == 2L) .ai_values_text(values(var[2L]), quote) else "not listed"
    if (end < 1L) open <<- TRUE
    paste0(head, said, if (end > 0L) substring(rest, end) else ".")
  }
  # (a sentence that names values of the data and not all of the variable's,
  # tflspec's of a study's code list taken by a variable's name: those the AI
  # may have are named, the others only counted.  Groups of `rx`: the text
  # before the values, the variable, the values, the text after.  `begin`:
  # the text such a sentence's values follow)
  named_in <- function(s, rx, begin) {
    whole <- gregexpr(rx, s, perl = TRUE)[[1L]]
    ends <- whole + attr(whole, "match.length")
    at <- gregexpr(begin, s, fixed = TRUE)[[1L]]
    loose <- at[at > 0L & !vapply(at, function(a) any(whole > 0L & a >= whole & a < ends), NA)]
    cut <- ""
    if (length(loose)) {
      open <<- TRUE
      # (the beginning ends with the first value's quote)
      cut <- paste0(substr(s, loose[1L], loose[1L] + nchar(begin) - 2L), "not listed.")
      s <- substr(s, 1L, loose[1L] - 1L)
    }
    for (a in regmatches(s, gregexpr(rx, s, perl = TRUE))[[1L]]) {
      p <- regmatches(a, regexec(rx, a, perl = TRUE))[[1L]]
      more <- grepl(" and others$", p[4L])
      v <- strsplit(gsub('^"|"$', "", sub(" and others$", "", p[4L])), '", "', fixed = TRUE)[[1L]]
      x <- values(p[3L])
      told <- v[v %in% c(x$shown, x$codes)]
      rest <- length(v) - length(told)
      said <- c(if (length(told)) paste0('"', told, '"', collapse = ", "),
                if (rest) sprintf("%s%d %s, not listed", if (length(told)) "and " else "", rest,
                                  if (rest == 1L) "value" else "values"),
                if (more) "and others")
      s <- sub(a, paste0(p[2L], paste(said, collapse = " "), p[5L]), s, fixed = TRUE)
    }
    paste0(s, cut)
  }
  # (the check's two notes on PARAM's texts say them for the person: the codes
  # and the datasets are enough for the AI.  From the text on to the sentence's
  # last end on the line; none there: nothing more of the message)
  no_text <- function(s, begin, end) {
    at <- regexpr(begin, s, perl = TRUE)
    if (at < 0L) return(s)
    from <- at + attr(at, "match.length")
    rest <- substring(s, from)
    to <- max(gregexpr(end, rest, fixed = TRUE)[[1L]])
    if (to < 1L) open <<- TRUE
    paste0(substr(s, 1L, from - 1L), "not listed", if (to > 0L) substring(rest, to) else ".")
  }
  one <- function(s) {
    s <- no_text(s, ": PARAM has \\d+ texts in [^(]*\\(", "), so the code is shown.")
    s <- no_text(s, ": one and the same PARAM \\(", ") in ")
    s <- named_in(s, "((\\S+): the data have )(.*?)( that the study's code list )", ": the data have \"")
    s <- named_in(s, paste0("((\\S+): the study's code list \\S+ \\(spec/defaults\\.yml\\) has none of the data's values \\()",
                            "(.*?)(\\); it is not applied)"), "has none of the data's values (\"")
    s <- list_in(s, "code list of (\\S+) have no ", "The values there are ", ". Change it with", TRUE)
    s <- list_in(s, "is not a value of (\\S+); its values are $", "its values are ", ". A value no subject has", FALSE)
    # (the two values of the first subject of the header N's difference; the
    # value of the first one outside a parent's level)
    s <- sub(" of the data \\(.*\\), counted under", " of the data, counted under", s, perl = TRUE)
    s <- sub(" \\([^()]*(\\([^()]*\\)[^()]*)*\\); the missing row of ", "; the missing row of ", s, perl = TRUE)
    .ai_worst_said(s, values)
  }
  msg[hit] <- vapply(msg[hit], function(m) {
    open <<- FALSE
    out <- character()
    for (line in strsplit(m, "\n", fixed = TRUE)[[1L]]) {
      out <- c(out, one(line))
      if (open) break
    }
    paste(out, collapse = "\n")
  }, "", USE.NAMES = FALSE)
  msg
}

# "worst_var AESEV: 1 record has the level X, which is not in ...", and "...
# levels that are not in ... (...): X (1 record), Y (2 records); add ...": the
# levels the AI may not be told, as "one subject's value"
.ai_worst_said <- function(s, values) {
  m <- regmatches(s, regexec("worst_var (\\S+): ", s, perl = TRUE))[[1L]]
  if (length(m) != 2L) return(s)
  x <- values(m[2L])
  told <- function(v) if (v %in% c(x$shown, x$codes)) v else .ai_alone_said
  a <- regmatches(s, regexec(" the level (.*), which is not in ", s, perl = TRUE))[[1L]]
  if (length(a) == 2L) {
    return(sub(a[1L], paste0(" the level ", told(a[2L]), ", which is not in "), s, fixed = TRUE))
  }
  b <- regmatches(s, regexec("\\): (.* \\([0-9]+ records?\\)); ", s, perl = TRUE))[[1L]]
  if (length(b) != 2L) return(s)
  v <- strsplit(b[2L], "(?<=record\\)|records\\)), ", perl = TRUE)[[1L]]
  n <- sub("^.* (\\([0-9]+ records?\\))$", "\\1", v)
  lv <- vapply(sub(" \\([0-9]+ records?\\)$", "", v), told, "")
  sub(b[1L], paste0("): ", paste(lv, n, collapse = ", "), "; "), s, fixed = TRUE)
}

# The review's "The population flag SAFFL of ADSL has the values ..., not Y /
# N.": each value named when it may be, Y and N always (no subject's words)
.ai_flag_said <- function(msg, data) {
  rx <- "The population flag (\\S+) of \\S+ has the values (.*), not Y / N"
  for (i in grep(rx, msg, perl = TRUE)) {
    m <- regmatches(msg[i], regexec(rx, msg[i], perl = TRUE))[[1L]]
    x <- .ai_values_of(m[2L], data())
    v <- strsplit(m[3L], ", ", fixed = TRUE)[[1L]]
    v[!v %in% c("Y", "N", x$shown, x$codes)] <- .ai_a_value
    msg[i] <- sub(paste0(" has the values ", m[3L], ", not Y / N"),
                  paste0(" has the values ", paste(v, collapse = ", "), ", not Y / N"), msg[i], fixed = TRUE)
  }
  msg
}

# ---- every other sentence ------------------------------------------------------

.ai_a_value <- "(a value)"

# The names of tflspec's exported functions and of their arguments
.ai_function_names <- function() {
  if (is.null(.ai_facts_memo$functions)) {
    fns <- mget(getNamespaceExports("tflspec"), envir = asNamespace("tflspec"), inherits = TRUE,
                ifnotfound = list(NULL))
    fns <- fns[vapply(fns, is.function, NA)]
    args <- unlist(lapply(fns, function(f) names(formals(f))), use.names = FALSE)
    .ai_facts_memo$functions <- unique(c(names(fns), args))
  }
  .ai_facts_memo$functions
}

# A sentence of no known form: only what is proven shared stays.  A value is
# proven when two subjects share it in some variable or a code list names it,
# as it is written.  Names always stay: variables, datasets, parameter codes,
# functions, arguments, and any word of the study's own files or of the draft
# (.ai_known_words()).  What is looked at:
#   - a text in quotes: "(a value)" unless proven or a name; a list in it
#     ("A, B and C") piece by piece;
#   - a word of one subject's value (a letter in it, three characters or
#     more), wherever it stands;
#   - after "value", "level", "group", "at", "=" or "of", a list piece by
#     piece: a piece with a digit in it is "(a value)" unless proven, a name or
#     a count ("3 records", "2 of 5", "N = 9"); a shorter word of one
#     subject's value too (not after "of").  A count is a whole number only
.ai_rest_said <- function(msg, study_dir, data) {
  # (no study folder: no data whose values a sentence could hold)
  todo <- which(!is.na(msg) & nzchar(msg))
  if (!length(todo) || is.null(study_dir)) return(msg)
  told <- lapply(data$sets, attr, "told")
  one <- function(k) unique(unlist(lapply(told, `[[`, k), use.names = FALSE))
  # (a code list names its codes and their labels)
  codes <- unlist(lapply(data$codelists, function(cl) {
    c(names(cl), if (is.list(cl)) lapply(cl, function(x) if (is.list(x)) c(x$value, x$label) else x) else unname(cl))
  }), use.names = FALSE)
  # (a flag's Y and N are no subject's words)
  shared <- tolower(c(one("shared"), codes, "y", "n"))
  alone <- one("alone")
  alone <- alone[!tolower(alone) %in% shared]
  names <- tolower(c(one("names"), data$names, .ai_function_names()))
  known <- NULL
  # (which of `v` are names, or words of the study's own files)
  is_name <- function(v) {
    if (is.null(known)) known <<- .ai_known_words(study_dir)
    tolower(v) %in% names | .ai_known_label(v, known)
  }
  of_one <- tolower(alone)
  proven <- function(v) {
    v <- trimws(v)
    !nzchar(v) || tolower(v) %in% shared || v %in% c("<subject>", "<value>", .ai_a_value) || is_name(v)
  }
  joins <- ",? and |,? or |, "
  quoted_said <- function(q) {
    v <- substr(q, 2L, nchar(q) - 1L)
    if (proven(v)) return(q)
    at <- gregexpr(joins, v)
    piece <- regmatches(v, at, invert = TRUE)[[1L]]
    ok <- vapply(piece, proven, NA)
    if (tolower(trimws(v)) %in% of_one || length(piece) < 2L || !any(ok)) return(.ai_a_value)
    piece[!ok] <- .ai_a_value
    paste0(substr(q, 1L, 1L), paste0(piece, c(regmatches(v, at)[[1L]], ""), collapse = ""), substring(q, nchar(q)))
  }
  # (R's quotes and its backticks: a backticked text is a name unless it is
  # one subject's value.  A single quote opens one only after a space or a
  # sign that may stand before it: not the apostrophe of "`source`'s")
  quoted <- paste0("\"([^\"\n]*)\"|\u201c([^\u201d\n]*)\u201d|\u2018([^\u2019\n]*)\u2019|",
                   "(?<![^ \n(=:,/])'([^'\n]+)'(?![A-Za-z0-9])")
  words <- alone[nchar(alone) >= 3L & grepl("[[:alpha:]]", alone)]
  # (the longest first: a text before a word of it)
  words <- words[order(-nchar(words))]
  # (a date written with its month's name is one piece; so are a time's and a
  # thousand's signs)
  piece <- paste0("(?!(?:values?|levels?|groups?|at|of|is|are)(?![A-Za-z0-9_]))",
                  "(?:[0-9]{1,2}[ -](?:Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec)[a-z]*[ -][0-9]{4}|",
                  "[^ \n,;:()\"'`]", "(?:[^ \n,;:()\"'`]|:(?=[0-9])|,(?=[0-9]{3}(?![0-9])))*?",
                  "(?=$|[ \n;()\"`\u201d\u2019]|'s?(?![A-Za-z])|,(?![0-9]{3}(?![0-9]))|:(?![0-9])|[.](?:$|[ \n])))")
  after <- paste0("(?i)(?:(?<![A-Za-z0-9_])(?:(?:values?|levels?|groups?|at)(?: is| are|:| ==?)?|of)|",
                  " ==?) \\K", piece, "(?:(?:", joins, ")", piece, ")*")
  # (what a number counts)
  counted <- paste0("(?i)^ (?:records?|rows?|subjects?|patients?|participants?|values?|levels?|groups?|columns?|",
                    "lines?|pages?|reports?|datasets?|variables?|files?|times?|characters?|decimals?|digits?)(?![A-Za-z])")
  piece_said <- function(v, of) {
    if (proven(v)) return(v)
    if (grepl("[0-9]", v) || (!of && tolower(v) %in% of_one)) .ai_a_value else v
  }
  replace <- function(s, rx, said) {
    m <- gregexpr(rx, s, perl = TRUE)
    if (m[[1L]][1L] < 0L) return(s)
    regmatches(s, m) <- list(vapply(regmatches(s, m)[[1L]], said, "", USE.NAMES = FALSE))
    s
  }
  # (the pieces after such a word; the last one may be a count)
  after_said <- function(s) {
    m <- gregexpr(after, s, perl = TRUE)[[1L]]
    if (m[1L] < 0L) return(s)
    len <- attr(m, "match.length")
    # (from the last: the places before it stay where they are)
    for (k in rev(seq_along(m))) {
      found <- substr(s, m[k], m[k] + len[k] - 1L)
      rest <- substring(s, m[k] + len[k])
      # (after "of" alone, not "value of": a short word is the sentence's own)
      before <- substr(s, 1L, m[k] - 1L)
      of <- grepl("(?i)(?<![A-Za-z0-9_])of $", before, perl = TRUE) &&
        !grepl("(?i)(?:values?|levels?|groups?|at) of $", before, perl = TRUE)
      at <- gregexpr(joins, found)
      v <- regmatches(found, at, invert = TRUE)[[1L]]
      # ("3 records", "2 of 5", "N = 9"; a number with a point is never a count)
      count <- logical(length(v))
      count[length(v)] <- grepl(counted, rest, perl = TRUE)
      count[1L] <- count[1L] || grepl("(?i)(?:[0-9] of|(?<![A-Za-z0-9_])n ==?) $", before, perl = TRUE)
      count <- count & grepl("^[0-9]+(?:,[0-9]{3})*$", v)
      v[!count] <- vapply(v[!count], piece_said, "", of = of)
      s <- paste0(substr(s, 1L, m[k] - 1L), paste0(v, c(regmatches(found, at)[[1L]], ""), collapse = ""), rest)
    }
    s
  }
  msg[todo] <- vapply(msg[todo], function(s) {
    s <- replace(s, quoted, quoted_said)
    s <- replace(s, "`[^`\n]+`", function(q) {
      v <- substr(q, 2L, nchar(q) - 1L)
      if (tolower(v) %in% of_one && !is_name(v)) .ai_a_value else q
    })
    here <- words[vapply(words, grepl, NA, x = s, fixed = TRUE)]
    for (w in here[!is_name(here)]) s <- gsub(.ai_word(w), .ai_a_value, s, perl = TRUE)
    after_said(s)
  }, "", USE.NAMES = FALSE)
  msg
}
