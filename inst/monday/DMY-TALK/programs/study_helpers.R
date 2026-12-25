# ============================================================================
#  Program    : programs/study_helpers.R
#  The functions the study's programs call: the code lists on a data,
#  the ARD's ids and formats, the study ARD.  The study's setup sources it.
#  Generated  : tflplanner 0.0.2.9286.4 (tflspec 0.0.24.9239), 2026-12-25
#  Checksum   : d976fd8d0a284d3e0be61ec6efcd9478
# ============================================================================

# The functions a study's generated programs call: the code lists on a
# data, a time to event in one unit, the ids in front of an analysis's
# ARD, the formats after a call, the statistics asked for, one report's
# ARD into its own file and back out of it, the study ARD collected from
# those files, a table's BIGN (the headings' N) apart from its rows, and a
# figure's reading of an ARD (one statistic,
# statistics as a data frame, the fingerprint of what was built).
# Base R, cards, dplyr and rtfreporter's round_num(): the programs run
# without tflspec.

# A code list's codes, in its order: its names when it has names (code ->
# label), else its values (a list of the values themselves).  What the data
# and the ARD hold; the labels reach a table only through plan_labels().
# (No helper is named cl_*: that is the code lists' own names, cl_<var>.)
#   codelist_codes(c(F = "Female", M = "Male"))  # c("F", "M")
codelist_codes <- function(cl) if (is.null(names(cl))) unname(cl) else names(cl)

# The code lists on a data: each listed column a factor whose levels are
# the CODES, in its list's order (a list with names: the names, the codes
# the data holds; a list without: the values themselves).  No labels are
# applied: the ARD holds what the ADaM data holds, and a code list's text
# reaches a table through the table plan (plan_labels()).  A level with no
# record stays, counted 0.  A list may be narrowed to the levels the data's
# filter leaves (cl_paramcd[c("ALT", "AST")]): set_levels() is the step
# after that filter.  A value its list does not have stops the program and
# says which (a missing value does not: it stays missing).  A blank text
# value (an XPT holds a missing text as a blank, whitespace only too) is a
# missing value: it becomes NA, is not reported, and is not a level, as in
# order_levels().
#   set_levels(adsl, SEX = c(F = "Female", M = "Male"), TRT01A = cl_trt01a)
set_levels <- function(data, ...) {
  lists <- list(...)
  for (v in intersect(names(lists), names(data))) {
    values <- codelist_codes(lists[[v]])
    x <- as.character(data[[v]])
    x[!is.na(x) & !nzchar(trimws(x))] <- NA
    unknown <- setdiff(unique(x[!is.na(x)]), values)
    if (length(unknown)) {
      stop(sprintf("%s has values its code list does not: %s.  Add them to the list.",
                   v, paste0("\"", unknown, "\"", collapse = ", ")), call. = FALSE)
    }
    data[[v]] <- structure(factor(x, levels = values), codelist = TRUE)
  }
  data
}

# The levels of a column that set_levels() put a code list on: all of the
# list's codes (the list narrowed to what the data's filter leaves, as
# set_levels() was given it), those no record has too, in the list's order.
# NULL for a column with no code list, so a plan says nothing about it and
# keeps the values the data has.  What a records table's columns read
# (plan_levels()): a column of a code list's value no record has is there
# all the same, empty.
#   plan_levels(PARAMCD = listed_levels(data$PARAMCD))
listed_levels <- function(x) if (isTRUE(attr(x, "codelist"))) levels(x)

# The codes of one code list of the study's ADaM metadata (study$adam_meta,
# the define's shape: its `codelists` table, a value a row, `codelist` the
# list's OID), in the list's order -- by `order`, then `rank`, then as the
# table has them -- for set_levels().  A list the metadata does not have
# stops the program.
#   set_levels(adsl, SEX = adam_codes("CL.SEX"))
adam_codes <- function(codelist, meta = study$adam_meta) {
  cl <- meta$codelists
  rows <- cl[!is.na(cl$codelist) & cl$codelist == codelist, , drop = FALSE]
  n <- nrow(rows)
  if (!n) stop(sprintf("The ADaM metadata has no code list %s.", codelist), call. = FALSE)
  col <- function(cn) if (cn %in% names(rows)) rows[[cn]] else rep(NA, n)
  as.character(rows$value[order(col("order"), col("rank"), seq_len(n))])
}

# A blank is missing: every character column's "" becomes NA, and so does a
# factor's (the "" level is dropped, the other levels and their order kept).
# Other types stay.  study$adam is the ADaM as read with this done, so a
# program tests a blank with is.na(), not == "" or nzchar().
#   blank_as_na(adsl)
# A missing value as a level of its own (a categorical variable's missing
# row): NA becomes `label`, the last level; the other levels and their
# order kept.  cards counts no NA, so the row needs a level.
#   missing_level(SEX, "Missing")
missing_level <- function(x, label = "Missing") {
  lv <- if (is.factor(x)) levels(x) else sort(unique(as.character(x[!is.na(x)])))
  x <- as.character(x)
  x[is.na(x)] <- label
  factor(x, levels = unique(c(lv, label)))
}

# A CSV file as a data frame that keeps the codes it holds (SR1371, SR1372).
# Every cell is read as text (UTF-8, a byte-order mark dropped; an empty cell
# and NA are missing).  A column is a number when all its cells are plain
# numbers (12.0, -3, 1e-05) and none looks like a code: a leading zero before
# a digit (001) or a whole number of more than 15 digits.  One code keeps the
# column text.  T / F / TRUE / FALSE stay text.  Whole numbers that fit are
# integer, as read.csv() has them; a column with nothing in it is logical NA.
#   adsl <- read_csv_data("data/adam/adsl.csv")
read_csv_data <- function(file) {
  x <- utils::read.csv(file, colClasses = "character", na.strings = c("", "NA"),
                       fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
  plain <- "^[+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)([eE][+-]?[0-9]+)?$"
  code <- "^[+-]?0[0-9]|^[+-]?[0-9]{16,}$"
  for (v in names(x)) {
    s <- x[[v]]
    full <- trimws(s[!is.na(s)])
    if (!length(full)) {
      x[[v]] <- rep(NA, length(s))
    } else if (all(grepl(plain, full)) && !any(grepl(code, full))) {
      n <- as.numeric(trimws(s))
      x[[v]] <- if (all(grepl("^[+-]?[0-9]+$", full)) && all(abs(n[!is.na(n)]) < 2^31)) as.integer(n) else n
    }
  }
  x
}

blank_as_na <- function(data) {
  for (v in names(data)) {
    x <- data[[v]]
    if (is.character(x)) {
      x[!is.na(x) & x == ""] <- NA
    } else if (is.factor(x) && any(levels(x) == "")) {
      x <- factor(as.character(x), levels = setdiff(levels(x), ""), ordered = is.ordered(x))
    } else {
      next
    }
    data[[v]] <- x
  }
  data
}

# A column in another's order, when the data has it: reorder(factor(x), by)
# for a program's data step (PARAM by PARAMN, AVISIT by AVISITN).  An order
# is not a condition that defines the report, so a data without the order
# variable does not stop the program: the values stay in their own order
# (factor(x)), and a message says so.
#   mutate(adlb, PARAM = reorder_by(PARAM, PARAMN))
reorder_by <- function(x, by) {
  what <- deparse(substitute(by))
  by <- tryCatch(by, error = function(e) NULL)
  if (is.null(by)) {
    message(sprintf("reorder_by(): the data has no %s: the values in their own order.", what))
    return(factor(x))
  }
  stats::reorder(factor(x), by)
}

# The column that holds the numeric order of a variable: its name and N
# (AVISIT by AVISITN, TRT01A by TRT01AN), PARAMCD by PARAMN (ADaM's partner
# of the parameter code).  The one place that says it: order_levels(), the
# program's order step and the data check use it.
.partner_name <- function(v) ifelse(v == "PARAMCD", "PARAMN", paste0(v, "N"))

# The order of the arms and of the categories, as factor levels set in the
# data step, before the ARD: the display order, and a comparison's
# reference, come from them.  The variables are the arm variables (TRT...,
# ARM..., ACTARM...) and those `vars` names (the categories: "SEX",
# "RACE"); each is made a factor, its levels in the order of
#   1. its code list, given as `VAR = list` in `...` (set_levels() does it,
#      with its stop on a value the list does not have);
#   2. else its numeric pair, the name and N (TRT01A by TRT01AN, SEX by
#      SEXN, RACE by RACEN, AGEGR1 by AGEGR1N): the value of the pair's
#      lowest number first, equal numbers in the order the values come;
#   3. else the fallback, which is what the ARD does without this step: the
#      column is left as it is, and cards orders a text column's values by
#      order(x, method = "radix") -- the C locale (byte order: digits, <, >,
#      upper case, _, lower case), whatever the session's locale is.
# (A factor made of a column with no pair would count a level the analysis
# set has no record of, as 0: the fallback makes none.)
# A factor already in the data keeps its levels; a column that is not text
# (a number, a date) is left as it is; a variable the data does not have is
# skipped.  A blank (a subject of no arm, a category with no value, as an
# XPT holds a missing text) is missing, not a level.  A code list given later (set_levels())
# wins.
#   adsl |> order_levels()
#   adsl |> order_levels(c("AGEGR1", "SEX", "RACE"))
#   adsl |> order_levels(c("SEX", "RACE"), TRT01A = cl_trt01a)
# `from` (a data frame, ADSL): the arm of a data with no pair of its own (a
# records data without TRT01AN) is ordered by the matching arm of `from`,
# its values kept; a value `from` does not have goes last.
#   adae |> order_levels(from = adsl)
# `one_to_one = TRUE` (a report's own step, after its derive): a category is
# put in its partner's order only when the partner is one to one with it.
#   adlb |> order_levels(c("AVISIT", "PARAM"), one_to_one = TRUE)
# `back_to_text = TRUE`: the variables `one_to_one` made factors are text again
# (the row's own R, `then:`, is written after it and sees text).
order_levels <- function(data, vars = NULL, from = NULL, ..., one_to_one = FALSE,
                         back_to_text = FALSE) {
  if (isTRUE(back_to_text)) {
    for (v in intersect(vars, names(data))) {
      if (isTRUE(attr(data[[v]], "by_partner"))) data[[v]] <- as.character(data[[v]])
    }
    return(data)
  }
  lists <- list(...)
  if (length(lists)) data <- set_levels(data, ...)
  arms <- grep("^(TRT|ARM|ACTARM)", names(data), value = TRUE)
  arms <- arms[!grepl("N$", arms)]
  for (v in unique(c(arms, vars))) {
    if (!v %in% names(data) || v %in% names(lists) || is.factor(data[[v]])) next
    n <- .partner_name(v)
    src <- data
    pair <- n
    if (!n %in% names(data) || !is.numeric(data[[n]])) {
      # the records' arm with no pair of its own: the order of the matching
      # arm of `from` (ADSL), by the values both have (TRTA by TRT01AN
      # through ADSL's TRT01A and TRT01AN); the records' values are kept
      if (!v %in% arms || !is.data.frame(from)) next
      x0 <- unique(as.character(data[[v]]))
      cand <- c(v, grep("^(TRT|ARM|ACTARM)", names(from), value = TRUE))
      cand <- cand[cand %in% names(from) & !grepl("N$", cand) &
                     paste0(cand, "N") %in% names(from)]
      cand <- Filter(function(cn) any(x0 %in% as.character(from[[cn]])), unique(cand))
      if (!length(cand)) next
      src <- from
      pair <- paste0(cand[1L], "N")
      key <- as.character(from[[cand[1L]]])
      # the map of the value to its number is one to one: a value with two
      # numbers has no order
      nn <- tapply(src[[pair]], key, function(z) length(unique(z[!is.na(z)])))
      if (any(nn[intersect(names(nn), x0)] > 1L, na.rm = TRUE)) {
        stop(sprintf("order_levels(): %s has values with more than one %s in `from`: their order is not defined.",
                     v, pair), call. = FALSE)
      }
    }
    if (!v %in% arms && !is.character(data[[v]])) next
    x <- as.character(data[[v]])
    x[!is.na(x) & !nzchar(trimws(x))] <- NA
    lv <- unique(x[!is.na(x)])
    # `one_to_one`: a category is put in its partner's order only when the
    # partner has one number for each value (the step after a report's
    # derive, which may have changed the text); a missing number, a text
    # with two numbers or a number with two texts leaves the order as it
    # is, and says so
    if (isTRUE(one_to_one) && !v %in% arms) {
      pr <- unique(data.frame(x = x[!is.na(x)], n = data[[pair]][!is.na(x)]))
      if (anyNA(pr$n) || anyDuplicated(pr$x) || anyDuplicated(pr$n)) {
        message(sprintf("order_levels(): %s is not put in the order of %s: not one number for each value.", v, pair))
        next
      }
    }
    if (identical(src, data)) key <- x
    first <- vapply(lv, function(l) suppressWarnings(min(src[[pair]][key %in% l], na.rm = TRUE)), 0)
    data[[v]] <- factor(x, levels = lv[order(first, match(lv, lv))])
    if (isTRUE(one_to_one) && !v %in% arms) attr(data[[v]], "by_partner") <- TRUE
  }
  data
}

# The arms in their numeric order when the data has it: each arm variable
# (TRT..., ARM..., ACTARM...) with the numeric pair of its name and N
# (TRT01A by TRT01AN, ARM by ARMN) is made a factor in that order, as a
# program's data step; one without its pair is left as it is.  A blank
# (a subject of no arm, as an XPT holds a missing text) is missing, not a
# level.  A code list set after wins.  order_levels() without categories.
#   adsl |> order_arms()
order_arms <- function(data) order_levels(data)

# A time to event in `unit` (days, weeks, months, years): AVAL from its
# unit, AVALU (any case; DAYS when the data has no AVALU).  One unit in the
# data: a unit not DAYS, WEEKS, MONTHS or YEARS, a missing one, or two
# units stop the program.  AVALU says the new unit after it.  The days in a
# week, month, year: the study's days_per_week / days_per_month /
# days_per_year when its setup sets them, else 7, 30.4375, 365.25.  The
# step after the parameter filter; the event is Surv(AVAL, CNSR == 0).
#   adtte |> filter(PARAMCD == "OS") |> tte_time("months")
tte_time <- function(data, unit = "days") {
  days <- c(DAYS = 1,
            WEEKS = get0("days_per_week", mode = "numeric", ifnotfound = 7),
            MONTHS = get0("days_per_month", mode = "numeric", ifnotfound = 30.4375),
            YEARS = get0("days_per_year", mode = "numeric", ifnotfound = 365.25))
  to <- toupper(as.character(unit))
  if (length(to) != 1L || is.na(to) || !to %in% names(days)) {
    stop("tte_time(): the unit must be one of days, weeks, months, years, not ",
         paste(unit, collapse = " "), call. = FALSE)
  }
  if (!nrow(data)) return(data)
  if (!"AVAL" %in% names(data)) stop("tte_time(): the data has no AVAL", call. = FALSE)
  from <- "DAYS"
  if ("AVALU" %in% names(data)) {
    u <- toupper(trimws(as.character(data$AVALU)))
    if (anyNA(u) || any(u == "")) {
      stop("tte_time(): AVALU is missing on ", sum(is.na(u) | u == ""),
           " record(s); the time's unit must be given", call. = FALSE)
    }
    from <- unique(u)
    bad <- setdiff(from, names(days))
    if (length(bad)) {
      stop("tte_time(): AVALU ", paste(bad, collapse = ", "),
           " is not DAYS, WEEKS, MONTHS or YEARS", call. = FALSE)
    }
    if (length(from) > 1L) {
      stop("tte_time(): the data has two or more units (AVALU ",
           paste(sort(from), collapse = ", "),
           "); filter it to one parameter first", call. = FALSE)
    }
  }
  if (from != to) data$AVAL <- data$AVAL * days[[from]] / days[[to]]
  data$AVALU <- to
  data
}

# The data as they are when the column `by` has `min` groups or more (its
# values in the data, the missing ones aside), else a stop that says why the
# groups are needed.  A step of a data row's pipe before the analyses that
# compare groups (f_km's hazard ratio, log-rank test).
#   adtte |> tfl_check_groups("TRT01A", why = "Take hr out of summary_stats.")
tfl_check_groups <- function(data, by, min = 2, why = NULL) {
  if (!is.data.frame(data)) stop("tfl_check_groups(): `data` is a data frame.", call. = FALSE)
  if (!is.character(by) || length(by) != 1L || !by %in% names(data)) {
    stop("tfl_check_groups(): `by` is the name of a column of `data`.", call. = FALSE)
  }
  g <- unique(as.character(data[[by]]))
  g <- g[!is.na(g)]
  if (length(g) < min) {
    stop(sprintf("tfl_check_groups(): the data have %d group%s of %s (%s); %d or more are needed.%s",
                 length(g), if (length(g) == 1L) "" else "s", by, paste(g, collapse = ", "), min,
                 if (length(why)) paste0(" ", why) else ""), call. = FALSE)
  }
  data
}

# The data without the rows that have no group: a missing value in any of the
# columns `by`, as the tables count none of them in a group.  One message
# says how many subjects (USUBJID, else records) are left out.  A step of a
# data row's pipe, before a listing that makes a page of each group.
#   adpc |> drop_no_group(c("TRT01A"))
drop_no_group <- function(data, by) {
  gone <- Reduce(`|`, lapply(by, function(v) is.na(data[[v]]) | as.character(data[[v]]) %in% ""))
  if (!any(gone)) return(data)
  n <- if ("USUBJID" %in% names(data)) length(unique(data$USUBJID[gone])) else sum(gone)
  message(sprintf("%d %s with no %s left out.", n,
                  if ("USUBJID" %in% names(data)) "subject(s)" else "record(s)", paste(by, collapse = "/")))
  data[!gone, , drop = FALSE]
}

# The missing value of a category as a level of its own, but only where there
# is a missing value: a column of a table that counts the records with no
# category (a shift table's category after baseline); `x` as it is when none
# lacks it.
#   post_missing_level(ANRIND, "Missing")
post_missing_level <- function(x, label = "Missing") {
  if (anyNA(x)) missing_level(x, label) else x
}

# The ids in front: the report, the analysis and its analysis set.  A cards
# ARD stays one (class card), so the study ARD is one too and cards' own
# tools (as_nested_list(), compare_ard()) take it.  Analyses run together
# (cards::ard_stack()): the rows of each one's variables (`analyses`) are
# its own, the rest (the by counts, the total N) `analysis_id`'s.
tag_ard <- function(ard, report_id, analysis_id, population = NA_character_,
                    analyses = NULL) {
  need <- c("variable", "stat_name", "stat")
  if (!is.data.frame(ard) || !all(need %in% names(ard))) {
    stop(sprintf(paste0("analysis %s: its code must return a cards ARD (columns variable, ",
                        "stat_name, stat ..., as ard_summary() or ard_tabulate() make); it returned %s."),
                 analysis_id, if (is.data.frame(ard)) {
                   sprintf("a data frame with columns %s", paste(names(ard), collapse = ", "))
                 } else paste("an object of class", class(ard)[1L])), call. = FALSE)
  }
  if (length(analyses)) {
    own <- rep(names(analyses), lengths(analyses))
    id <- own[match(as.character(ard$variable), unlist(analyses))]
    analysis_id <- ifelse(is.na(id), analysis_id, id)
  }
  # (the ids a method gave its own rows -- one that runs several analyses
  # from a definition table, tflspec_v1's sample_dm_ard_rows(): kept, the
  # rest this one's)
  if ("analysis_id" %in% names(ard)) {
    given <- as.character(ard$analysis_id)
    analysis_id <- ifelse(is.na(given) | !nzchar(given), analysis_id, given)
    ard$analysis_id <- NULL
  }
  if (inherits(ard, "card")) {
    return(dplyr::mutate(ard, output_id = report_id, analysis_id = analysis_id,
                         population_id = population, .before = 1L))
  }
  ard <- as.data.frame(ard)
  cbind(output_id = report_id, analysis_id = analysis_id,
        population_id = population, ard, stringsAsFactors = FALSE)
}

# One report's items into one ARD: the tagged ARDs of its items (tag_ard()),
# bound as they are, never a row lost (dplyr::bind_rows(); cards::bind_ard()
# does not count output_id / analysis_id in a row's key, and drops the later
# item's rows).  The columns in the order the ARD is read in: the ids
# (output_id, analysis_id, population_id), the groups in number order
# (group1, group1_level, group2, ... -- items with different numbers of
# groups get the one order), variable, variable_level, context, stat_name,
# stat_label, stat, fmt_fun, warning, error, then any other.  The class
# card stays.  A row's key is every column but analysis_id and the
# statistic's value columns (stat, stat_label, stat_fmt, fmt_fun, fmt_fn,
# warning, error): the ids, every group and its level, variable,
# variable_level, context, stat_name, and any other column a wrapper adds
# (`pairwise`); a *_level is compared as text, NULL as missing.  Two rows
# of one item with the same key stop the program (the same ard_tabulate()
# written twice, two conditions that are the same); rows of different items with the same key, analysis_id left
# out, give a warning and are all kept.
#   ard <- bind_items(ard_dm, ard_lab)
bind_items <- function(...) {
  items <- list(...)
  if (length(items) == 1L && is.list(items[[1L]]) && !is.data.frame(items[[1L]])) {
    items <- items[[1L]]
  }
  items <- Filter(Negate(is.null), items)
  ard <- dplyr::bind_rows(items)
  if (!"analysis_id" %in% names(ard)) {
    stop("bind_items(): the ARDs have no analysis_id: tag each one with tag_ard().", call. = FALSE)
  }
  if (all(vapply(items, inherits, NA, what = "card")) && !inherits(ard, "card")) {
    class(ard) <- c("card", class(ard))
  }
  # the columns in order
  nm <- names(ard)
  ids <- intersect(c("output_id", "analysis_id", "population_id"), nm)
  gn <- sort(unique(as.integer(gsub("[^0-9]", "",
                                   grep("^group[0-9]+(_level)?$", nm, value = TRUE)))))
  groups <- intersect(as.vector(rbind(paste0("group", gn), paste0("group", gn, "_level"))), nm)
  stats <- intersect(c("variable", "variable_level", "context", "stat_name", "stat_label",
                       "stat", "fmt_fun", "warning", "error"), nm)
  ard <- ard[, c(ids, groups, stats, setdiff(nm, c(ids, groups, stats))), drop = FALSE]
  # the key of a row: values as text, a missing one (or a NULL) apart
  as_key <- function(x) {
    z <- if (is.list(x)) {
      vapply(x, function(e) if (is.null(e) || !length(e)) NA_character_ else
        paste(as.character(e), collapse = ","), "")
    } else as.character(x)
    z[is.na(z)] <- "\001NA"
    z
  }
  kc <- setdiff(names(ard), c("analysis_id", "stat", "stat_label", "stat_fmt", "fmt_fun",
                              "fmt_fn", "warning", "error"))
  key <- do.call(paste, c(lapply(ard[kc], as_key), sep = "\002"))
  aid <- as.character(ard$analysis_id)
  # what a row is called in a message: its variable and statistic
  what <- paste0(as_key(ard$variable), " ", as_key(ard$stat_name))
  what <- gsub("\001NA", "NA", what, fixed = TRUE)
  more <- function(x, n = 3L) {
    x <- unique(x)
    paste0(paste(utils::head(x, n), collapse = ", "),
           if (length(x) > n) sprintf(" and %d more", length(x) - n))
  }
  # one item: the same key twice is an error
  dup <- duplicated(paste(aid, key, sep = "\003")) | duplicated(paste(aid, key, sep = "\003"), fromLast = TRUE)
  if (any(dup)) {
    msgs <- vapply(unique(aid[dup]), function(a) {
      i <- which(dup & aid == a)
      sprintf("item %s: %d rows with the same key (%s)", a, length(i), more(what[i]))
    }, "")
    stop(sprintf(paste0("bind_items(): a statistic twice in one item -- %s.  Each statistic of an ",
                        "item is one row: remove the repeated analysis or condition."),
                 paste(msgs, collapse = "; ")), call. = FALSE)
  }
  # two items: the same key is a warning, the rows stay
  multi <- tapply(aid, key, function(a) length(unique(a)) > 1L)
  rows <- which(key %in% names(multi)[multi])
  if (length(rows)) {
    pairs <- list()
    for (k in unique(key[rows])) {
      i <- which(key == k)
      ids_k <- unique(aid[i])
      same <- length(unique(as_key(ard$stat[i]))) == 1L
      for (p in utils::combn(ids_k, 2L, simplify = FALSE)) {
        pk <- paste(p, collapse = "\003")
        pairs[[pk]] <- rbind(pairs[[pk]], data.frame(
          what = what[i[1L]], same = same, stringsAsFactors = FALSE))
      }
    }
    for (pk in names(pairs)) {
      p <- strsplit(pk, "\003", fixed = TRUE)[[1L]]
      d <- pairs[[pk]]
      warning(sprintf(
        "bind_items(): items %s and %s both have %d statistic(s) with the same key: %s (%s); all rows kept.",
        p[1L], p[2L], nrow(d), more(d$what),
        if (all(d$same)) "the same values" else "values differ in some"), call. = FALSE)
    }
  }
  ard
}

# A number as text with `digits` decimals, rounded by the study's rule
# (options(rtfreporter.rounding), set once in study_setup.R): the rule a
# table's "{x:.2f}" rounds by, so a figure prints what the table prints.
# A missing value is `na`.
#   fmt_num(0.125, 2)  # "0.13" with rounding: sas; "0.12" with r
fmt_num <- function(x, digits, na = "NE") {
  x <- as.numeric(x)
  out <- sprintf(paste0("%.", digits, "f"), rtfreporter::round_num(x, digits))
  out[is.na(x)] <- na
  out
}

# A p-value as text: <0.001, else 3 decimals by the study's rounding
fmt_pvalue <- function(x, na = NA_character_) {
  x <- as.numeric(x)
  ifelse(!is.na(x) & x < 0.001, "<0.001", fmt_num(x, 3L, na = na))
}

# A statistic that needs `n` values: missing (NA) for fewer non-missing
# values, never an error or a NaN (the statistics catalog's `min_n`,
# SR1167).  What the study's tfl_stats lists it for.  `...`: the
# statistic's own arguments (a limit's conf.level).
#   se = tfl_min_n(function(x) stats::sd(x) / sqrt(length(x)), 2L)
tfl_min_n <- function(f, n) {
  force(f)
  force(n)
  function(x, ...) if (sum(!is.na(x)) < n) NA_real_ else f(x, ...)
}

# An ARD method that needs `min_n` values in a group (the methods catalog's
# `min_n`, SR1167: a mean's CI, a one-sample test).  A group (a level of
# `by`, or of the levels together) with fewer non-missing values of a
# variable than that is not sent to `fn`, which would stop on it: its rows
# are the ones `fn` gives any group (the same statistics), all missing, with
# no error.  The groups with enough values are `fn`'s as they are.  `by` and
# `variables` are selected as cards selects them; the rest is `fn`'s.
#   data |> tfl_ard_min_n(cardx::ard_continuous_ci, min_n = 2L, by = TRT01A, variables = CHG)
tfl_ard_min_n <- function(data, fn, min_n, by = NULL, variables = NULL, ...) {
  pick <- function(q) names(tidyselect::eval_select(q, data))
  by <- pick(rlang::enquo(by))
  vars <- pick(rlang::enquo(variables))
  run <- function(d, v) {
    if (length(by)) rlang::inject(fn(d, by = !!by, variables = !!v, ...)) else
      rlang::inject(fn(d, variables = !!v, ...))
  }
  key <- function(d, cols) {
    if (!length(cols)) return(rep("", nrow(d)))
    do.call(paste, c(lapply(cols, function(b) as.character(d[[b]])), sep = "\r"))
  }
  # every group: the levels of `by` together, the first the outermost
  levs <- lapply(by, function(b) {
    x <- data[[b]]
    if (is.factor(x)) levels(x) else sort(unique(x[!is.na(x)]))
  })
  groups <- if (length(by)) {
    g <- do.call(expand.grid, c(rev(stats::setNames(levs, by)), list(stringsAsFactors = FALSE)))
    g[by]
  } else structure(list(), row.names = 1L, class = "data.frame")
  gkey <- key(groups, by)
  rkey <- key(data, by)
  one <- function(v) {
    # no group at all (no records, `by` not a factor): an ARD with no rows
    # (the method itself stops on a data of no rows)
    if (!length(gkey)) {
      e <- data.frame(variable = character(), stat_name = character())
      e$stat <- list()
      e <- dplyr::as_tibble(e)
      class(e) <- c("card", class(e))
      return(e)
    }
    n <- vapply(gkey, function(k) sum(rkey == k & !is.na(data[[v]])), 1L)
    ok <- n >= min_n
    real <- if (any(ok)) {
      d <- data[rkey %in% gkey[ok], , drop = FALSE]
      for (b in by) if (is.factor(d[[b]])) d[[b]] <- droplevels(d[[b]])
      run(d, v)
    }
    if (all(ok)) return(real)
    # the rows `fn` gives a group, from made-up values of one group, twice
    # (min_n values, then one more of another size): a statistic that is the
    # same both times (method, alternative, conf.level, mu: the call's own,
    # not the data's) stays; the data's (estimate, p.value, parameter ...)
    # are missing
    made <- function(k, scale) {
      d0 <- data[rep(if (nrow(data)) 1L else NA_integer_, k), , drop = FALSE]
      for (b in by) {
        x <- rep(groups[[b]][1L], k)
        d0[[b]] <- if (is.factor(data[[b]])) factor(x) else x
      }
      d0[[v]] <- scale * as.numeric(seq_len(k))
      run(d0, v)
    }
    tmpl <- made(min_n, 1)
    again <- made(min_n + 1L, 3)
    na_of <- function(x) if (is.character(x)) NA_character_ else if (is.logical(x)) NA else NA_real_
    own <- vapply(seq_len(nrow(tmpl)), function(i) {
      j <- match(tmpl$stat_name[i], again$stat_name)
      !is.na(j) && identical(tmpl$stat[[i]], again$stat[[j]])
    }, NA)
    tmpl$stat[!own] <- lapply(tmpl$stat[!own], na_of)
    for (col in intersect(c("error", "warning"), names(tmpl))) tmpl[[col]] <- rep(list(NULL), nrow(tmpl))
    small <- lapply(which(!ok), function(i) {
      t <- tmpl
      for (j in seq_along(by)) {
        col <- paste0("group", j, "_level")
        if (col %in% names(t)) t[[col]] <- rep(list(groups[[by[j]]][i]), nrow(t))
      }
      t
    })
    out <- dplyr::bind_rows(c(list(real), small))
    if (length(by)) {
      k <- key(stats::setNames(lapply(seq_along(by), function(j) {
        vapply(out[[paste0("group", j, "_level")]], function(x) as.character(x[[1L]]), "")
      }), by), by)
      out <- out[order(match(k, gkey), seq_len(nrow(out)), na.last = FALSE), ]
    }
    class(out) <- class(tmpl)
    out
  }
  if (!length(vars)) return(run(data, NULL))
  parts <- lapply(vars, one)
  out <- dplyr::bind_rows(parts)
  class(out) <- class(parts[[1L]])
  out
}

# The formats after the call, for what takes no fmt_fun (cardx's tests and
# models, a study's own functions, code, ard_stack()'s own rows): by
# statistic (mean) or variable and statistic ("AGE:sd"); the rows of the
# variables `skip` have theirs already.  A list of ARDs
# (cards::ard_pairwise(), one per pair of groups) becomes one, each row
# keeping its ARD's name as `pairwise`.
fmt_ard <- function(ard, formats = list(), skip = character()) {
  if (is.list(ard) && !is.data.frame(ard)) {
    ard <- dplyr::bind_rows(ard, .id = "pairwise")
  }
  if (!inherits(ard, "card")) return(ard)
  f <- formats[order(grepl(":", names(formats), fixed = TRUE))]
  for (k in names(f)) {
    s <- sub("^.*:", "", k)
    v <- if (grepl(":", k, fixed = TRUE)) sub(":.*$", "", k)
    rows <- ard$stat_name == s & (is.null(v) | ard$variable %in% v) &
      !ard$variable %in% skip
    if (!any(rows)) next
    ard <- cards::update_ard_fmt_fun(
      ard, variables = dplyr::all_of(unique(ard$variable[rows])),
      stat_names = s, fmt_fun = f[[k]])
  }
  # a statistic that is text (a test's method, a reference level) stays
  # text: cardx gives some of them a number of decimals
  # (ard_survival_survfit_diff()'s method and its factor reference_level)
  txt <- vapply(ard$stat, function(x) is.character(x) || is.factor(x), NA)
  if (any(txt)) ard$fmt_fun[txt] <- list(as.character)
  cards::apply_fmt_fun(ard)
}

# Only the statistics asked for, of a method that gives more (a list of
# ARDs: each of them)
keep_stats <- function(ard, stats) {
  if (is.list(ard) && !is.data.frame(ard)) return(lapply(ard, keep_stats, stats))
  ard[ard$stat_name %in% stats, , drop = FALSE]
}

# cardx::ard_regression() for a model fitted to a part of the data (a
# subgroup): a factor term (or a text one, which R makes a factor of the
# values it finds) takes its first level as the reference.  If the part has no
# usable record of that reference (the rows with no missing value in the
# formula), R would take the next level, and its ratios would read as ratios
# against the reference.  So the row is the ARD of a model with no estimate: the
# n_obs of each level (and n_event for a Surv()), and a message naming the part
# `.row`.  The reference is the first level of the term in `.all`, the data
# before the part was cut (else in `data`); a text term's is its first value
# in sorted order.  Each plain factor or text term (not one in strata() or
# cluster()) is checked on its own: a term whose reference has no usable record
# (or no event) has no estimate in its rows, a message names it, the other terms
# keep theirs; a numeric term has no reference.  An arm with no event has no
# estimate either (a ratio of 0 or infinity).  A model of no usable record
# stops in coxph(): its answer is n = 0.  Any other model is cardx's as it is.
#   data |> ard_regression_checked(.row = c(subgroup = "SEX"), .all = adtte, formula = ..., ...)
ard_regression_checked <- function(data, formula, ..., .row = NULL, .all = data) {
  fit <- function() cardx::ard_regression(data, formula = formula, ...)
  # (the plain terms only: strata(X), cluster(X), I(..) and the like are no arm)
  cand <- attr(stats::terms(formula), "term.labels")
  cand <- cand[cand %in% names(data) & vapply(cand, function(v) is.factor(data[[v]]) || is.character(data[[v]]), NA)]
  mf <- tryCatch(stats::model.frame(formula, data = data), error = function(e) NULL)
  if (is.null(mf)) return(fit())
  where <- if (length(.row)) paste0(" (", paste(names(.row), .row, sep = " = ", collapse = ", "), ")") else ""
  resp <- mf[[1L]]
  surv <- inherits(resp, "Surv")
  ev <- if (surv) as.integer(resp[, ncol(resp)])
  empty <- function(arm, lv, used, why) {
    message("A condition", where, ": ", why, "; no estimate (the n of each level only).")
    n <- if (length(lv)) vapply(lv, function(l) sum(used == l), 0L) else 0L
    ard <- dplyr::tibble(variable = arm, variable_level = as.list(if (length(lv)) lv else NA_character_),
                         context = "regression", stat_name = "n_obs", stat_label = "n_obs", stat = as.list(n))
    if (surv && length(lv)) {
      ard <- dplyr::bind_rows(ard, dplyr::mutate(ard, stat_name = "n_event", stat_label = "n_event",
        stat = as.list(vapply(lv, function(l) sum(ev[used == l] == 1L), 0L))))
    }
    ard$fmt_fun <- list(NULL); ard$warning <- list(NULL); ard$error <- list(NULL)
    class(ard) <- c("card", class(ard))
    ard
  }
  if (!length(cand)) {
    if (nrow(mf) > 0L) return(fit())
    return(empty(all.vars(formula[[3L]])[1L], character(), character(), "no usable record"))
  }
  # each factor or text term: its levels (the data before the part's), the
  # levels the model's rows have, and those with no event (a Surv())
  info <- lapply(stats::setNames(cand, cand), function(t) {
    all_t <- if (t %in% names(.all)) .all[[t]] else data[[t]]
    lv <- if (is.factor(all_t)) levels(all_t) else sort(unique(as.character(all_t[!is.na(all_t)])))
    used <- if (t %in% names(mf)) as.character(mf[[t]]) else character()
    list(lv = lv, used = used,
         none = if (surv) lv[vapply(lv, function(l) !any(ev[used == l] == 1L), NA) & lv %in% used] else character())
  })
  info <- info[vapply(info, function(i) length(i$lv) > 0L, NA)]
  if (!length(info)) return(fit())
  few <- vapply(info, function(i) length(unique(i$used)) < 2L, NA)
  # (a term with a reference that has no usable record: its ratios are against
  # another level; one with a single level in the rows has no ratio at all, as
  # SEX in the subgroup SEX = M: cardx's NA, nothing to say)
  bad0 <- names(info)[vapply(info, function(i) !i$lv[1L] %in% i$used || i$lv[1L] %in% i$none, NA)]
  bad <- setdiff(bad0, names(info)[few])
  why <- function(t) {
    i <- info[[t]]
    paste("the reference", i$lv[1L], "of", t,
          if (i$lv[1L] %in% i$none && i$lv[1L] %in% i$used) "has no event" else "has no usable record")
  }
  # (no term left that has ratios, and a reference missing: the n only)
  if (all(few) && length(bad0)) return(empty(bad0[[1L]], info[[bad0[[1L]]]]$lv, info[[bad0[[1L]]]]$used, why(bad0[[1L]])))
  # (a fit that stops for a term of one level, as glm() does: the model
  # without that term, said)
  out <- tryCatch(fit(), error = function(e) {
    if (!any(few)) stop(e)
    message("A condition", where, ": the model stops with ", paste(names(info)[few], collapse = ", "),
            " (fewer than 2 levels in its rows); fitted without it.")
    formula <<- stats::update(formula, stats::as.formula(paste(". ~ . -", paste(names(info)[few], collapse = " - "))))
    fit()
  })
  est <- c("estimate", "std.error", "statistic", "p.value", "conf.low", "conf.high")
  lev <- vapply(out$variable_level, function(x) if (length(x)) as.character(x[[1L]]) else NA_character_, "")
  for (t in setdiff(names(info), names(info)[few])) {
    i <- info[[t]]
    blank <- if (t %in% bad) rep(TRUE, length(lev)) else lev %in% i$none
    if (!any(blank & out$variable %in% t)) next
    message("A condition", where, ": ", if (t %in% bad) why(t) else
            paste("no event in", t, paste(i$none, collapse = ", ")), "; no estimate for ",
            if (t %in% bad) t else "that level", ".")
    out$stat[out$variable %in% t & out$stat_name %in% est & blank] <- list(NA_real_)
  }
  out
}

# The rows of a group no record fell in dropped: a group a code list
# names that the data does not have (the baseline visit in the change's
# records, whose level the code list put back) has N = 0 and nothing else;
# its cells stay empty instead of printing 0.  The groups are the ARD's
# group columns together.
#   ard_summary(...) |> drop_empty_groups()
drop_empty_groups <- function(ard) {
  if (is.list(ard) && !is.data.frame(ard)) return(lapply(ard, drop_empty_groups))
  gl <- grep("^group[0-9]+_level$", names(ard), value = TRUE)
  if (!length(gl) || !"stat_name" %in% names(ard)) return(ard)
  key <- do.call(paste, c(lapply(ard[gl], function(v) vapply(v, function(x)
    if (is.null(x) || length(x) == 0L) "" else as.character(x)[1L], "")), sep = "\r"))
  n0 <- ard$stat_name == "N" & vapply(ard$stat, function(x) {
    if (!length(x)) return(FALSE)
    v <- suppressWarnings(as.numeric(x[[1L]]))
    length(v) == 1L && !is.na(v) && v == 0
  }, NA)
  empty <- unique(key[n0])
  ard[!key %in% empty, , drop = FALSE]
}

# The terms of a nested count (cards::ard_stack_hierarchical()) that `pct`
# % of subjects or more have, the other terms' rows dropped: in `met_in`
# "any" column (each arm, and the Total column when the ARD has one),
# "all" of them, or the "total" column alone (an ARD with no Total column
# stops).  The last level's rows (the PT) stand on their own percentage;
# a level above it (the SOC) stays when a term below it does.  The overall
# row and the by variable's counts stay.  (cards::filter_ard_hierarchical()
# drops the Total column's rows.)  A count split by the worst level
# (ard_hierarchical_worst()): a term's percentage in a column is the sum of
# its levels'.
#   ard |> keep_min_pct(5)
#   ard |> keep_min_pct(10, "all")
keep_min_pct <- function(ard, pct, met_in = c("any", "all", "total")) {
  met_in <- match.arg(met_in)
  one <- function(x) vapply(x, function(v)
    if (length(v) && !is.na(v[[1L]])) as.character(v[[1L]]) else NA_character_, "")
  split_by <- ard$context %in% "hierarchical_worst"
  term <- (ard$context %in% "hierarchical" | split_by) &
    !startsWith(as.character(ard$variable), "..")
  vars <- unique(as.character(ard$variable[term]))
  if (!any(term)) return(ard)
  gk <- grep("^group[0-9]+$", names(ard), value = TRUE)
  g <- lapply(gk, function(k) as.character(ard[[k]]))
  gl <- lapply(gk, function(k) one(ard[[paste0(k, "_level")]]))
  # a row's path (the levels it sits under, then its own) and its column (the
  # levels of all its by groups; none: the Total column)
  path <- rep("", nrow(ard))
  depth <- integer(nrow(ard))
  # (a split row's column: the by groups' levels but the last group's, which
  # is the worst level)
  outside <- rep("", nrow(ard))
  for (k in seq_along(gk)) {
    above <- g[[k]] %in% vars
    path[above] <- paste0(path[above], gl[[k]][above], "\r")
    depth <- depth + above
    by <- !is.na(g[[k]]) & !above
    outside[by] <- paste0(outside[by], gl[[k]][by], "\r")
  }
  column <- outside
  column[split_by] <- sub("[^\r]*\r$", "", outside[split_by])
  path <- paste0(path, one(ard$variable_level))
  depth <- depth + 1L
  n <- length(vars)
  p <- vapply(ard$stat, function(s) if (length(s)) suppressWarnings(as.numeric(s[[1L]])) else NA_real_, 0)
  at <- term & ard$stat_name %in% "p" & !is.na(p)
  if (met_in == "total" && any(at) && !any(at & column == "")) {
    stop("keep_min_pct(): met_in = \"total\" needs the Total column, and the ARD has none: ",
         "add the Total column (ard_stack_hierarchical(overall = TRUE)), or use met_in = \"any\".",
         call. = FALSE)
  }
  # (the last level: its own percentage in each column, a split row's levels
  # summed)
  own <- at & depth == n
  cell <- paste0(path, "\n", column)
  pc <- vapply(split(p[own], cell[own]), function(x) if (length(x) > 1L) round(sum(x), 12L) else x, 0)
  pc_path <- sub("\n[^\n]*$", "", names(pc))
  pc_col <- sub("^[^\n]*\n", "", names(pc))
  pass <- vapply(split(seq_along(pc), pc_path), function(i) {
    v <- if (met_in == "total") pc[i][pc_col[i] == ""] else pc[i]
    if (!length(v)) return(FALSE)
    if (met_in == "all") all(v >= pct / 100) else any(v >= pct / 100)
  }, NA)
  kept <- names(pass)[pass]
  # (a level above: when a term below it stays)
  up <- unique(path[term & depth < n])
  kept <- c(kept, up[vapply(up, function(u) any(startsWith(kept, paste0(u, "\r"))), NA)])
  ard[!term | path %in% kept, , drop = FALSE]
}

# An ARD's columns in their code lists' order: the rows of a listed
# variable (as `variable` or a group) get its list's levels (as the ARD has
# them, the codes: codelist_codes(), what set_levels() gives the data).  For
# what does not keep its data's factor order -- cardx's survfit makes the
# arms' factor again, in alphabetical order.
# Values and rows are as they were; a value the list does not have stays.
#   relevel_ard(ard, TRT01A = cl_trt01a)
relevel_ard <- function(ard, ...) {
  if (is.list(ard) && !is.data.frame(ard)) return(lapply(ard, relevel_ard, ...))
  lists <- list(...)
  cols <- c("variable", grep("^group[0-9]+$", names(ard), value = TRUE))
  for (k in cols) {
    kl <- if (k == "variable") "variable_level" else paste0(k, "_level")
    if (!kl %in% names(ard)) next
    for (v in intersect(names(lists), unique(ard[[k]]))) {
      levs <- codelist_codes(lists[[v]])
      on <- which(ard[[k]] %in% v)
      ard[[kl]][on] <- lapply(ard[[kl]][on], function(x) {
        if (length(x) != 1L || is.na(x) || !as.character(x) %in% levs) return(x)
        factor(as.character(x), levels = levs)
      })
    }
  }
  ard
}

# A summary or a count (`fn`: cards::ard_summary, ard_tabulate,
# ard_tabulate_value, ard_missing), and the ARD of no records: cards stops
# on some data with none (a factor with no level, a column all missing).
# With records, `fn` as it is.  With none: the rows known before the
# records -- a `by` and a variable with levels (a code list's factor, a
# subject flag), a numeric variable (its summary) -- as `fn` gives them, so a
# count is 0 with its N and a summary's N 0, its other statistics missing
# (NA, not NaN); a variable whose values only the records give (text, a
# factor with no level) has no row; a `by` like that, no row at all.
#   adlb_sub |> ard_or_none(cards::ard_tabulate, by = TRT01A, variables = BNRIND)
ard_or_none <- function(data, fn, by = NULL, variables = NULL, ...) {
  if (nrow(data)) {
    return(rlang::inject(fn(data, by = {{ by }}, variables = {{ variables }}, ...)))
  }
  pick <- function(q) names(tidyselect::eval_select(q, data))
  by <- pick(rlang::enquo(by))
  vars <- pick(rlang::enquo(variables))
  known <- function(v) {
    x <- data[[v]]
    (is.factor(x) && length(levels(x))) || is.logical(x)
  }
  vars <- vars[vapply(vars, function(v) known(v) || (is.numeric(data[[v]]) &&
                                                      !is.factor(data[[v]])), NA)]
  if (!all(vapply(by, known, NA)) || !length(vars)) {
    # (an ARD of no row with a card's columns and its groups', which the
    # steps after it read)
    e <- cards::ard_tabulate(data.frame(.x = factor("a")), variables = ".x")[0L, ]
    g <- list()
    for (i in seq_along(by)) {
      g[[paste0("group", i)]] <- character()
      g[[paste0("group", i, "_level")]] <- list()
    }
    if (length(g)) {
      e <- dplyr::bind_cols(dplyr::as_tibble(g), e)
      class(e) <- c("card", setdiff(class(e), "card"))
    }
    return(e)
  }
  ard <- if (length(by)) fn(data, by = dplyr::all_of(by), variables = dplyr::all_of(vars), ...) else
    fn(data, variables = dplyr::all_of(vars), ...)
  # (cards' NaN of a mean of nothing: missing)
  nan <- vapply(ard$stat, function(s) length(s) == 1L && is.double(s) && is.nan(s), NA)
  ard$stat[nan] <- list(NA_real_)
  ard
}

# cards::ard_stack_hierarchical(), and the ARD of no records: cards stops
# on data with none ("all missing"), and a table of zero events is common.
# With none: the overall row (when over_variables = TRUE) n = 0 and p = 0
# with each group's N, and the by variable's counts (a header's N) -- no
# SOC / PT rows.  The same arguments as cards::ard_stack_hierarchical().
# (A nested count split by a graded column's worst level is the program's
# own call of ard_hierarchical_worst(), below.)
# The any row (over_variables = TRUE) counts a subject whose record has no
# term (a missing SOC or PT): cards leaves such a record out of the whole
# stack, so the any row is made again from the data with "(no term)" for a
# missing term, and replaces the first's.  The SOC and PT rows stay as cards
# gave them.
.any_row_with_no_term <- function(ard, data, cl, env, ...) {
  if (!isTRUE(tryCatch(eval(cl$over_variables, env), error = function(e) FALSE))) return(ard)
  vars <- tryCatch(names(tidyselect::eval_select(cl$variables, data, env = env)),
                   error = function(e) character())
  if (!length(vars) || !any(Reduce(`|`, lapply(vars, function(v) is.na(data[[v]]))))) return(ard)
  for (v in vars) {
    x <- data[[v]]
    if (is.factor(x)) x <- factor(x, levels = c(levels(x), "(no term)"))
    x[is.na(x)] <- "(no term)"
    data[[v]] <- x
  }
  all <- cards::ard_stack_hierarchical(data, ...)
  ov <- ard$variable %in% "..ard_hierarchical_overall.."
  ov2 <- all$variable %in% "..ard_hierarchical_overall.."
  same <- function(col) is.null(ard[[col]]) || identical(as.character(unlist(ard[[col]][ov])),
                                                          as.character(unlist(all[[col]][ov2])))
  if (sum(ov) != sum(ov2) || !identical(ard$stat_name[ov], all$stat_name[ov2]) ||
      !all(vapply(c("group1_level", "group2_level"), same, NA))) return(ard)
  ard$stat[ov] <- all$stat[ov2]
  ard
}

ard_hierarchical_or_none <- function(data, ...) {
  if (nrow(data)) {
    # a group (an arm) the records have none of: cards counts the groups of
    # the data, so the arm would have no column.  The denominator's groups
    # are added to the data's as levels no record has: the group's N, and
    # 0 events.
    cl <- match.call()
    den <- tryCatch(eval(cl$denominator, parent.frame()), error = function(e) NULL)
    if (is.data.frame(den)) {
      for (v in intersect(all.vars(cl$by), intersect(names(data), names(den)))) {
        lack <- setdiff(as.character(unique(den[[v]][!is.na(den[[v]])])),
                        c(as.character(data[[v]]), if (is.factor(data[[v]])) levels(data[[v]])))
        if (length(lack)) {
          lv <- if (is.factor(data[[v]])) levels(data[[v]]) else sort(unique(data[[v]]))
          # (in the denominator's order: the groups' order)
          all <- if (is.factor(den[[v]])) levels(den[[v]]) else sort(unique(den[[v]]))
          data[[v]] <- factor(data[[v]], levels = c(all[all %in% c(lv, lack)], setdiff(lv, all)))
        }
      }
    }
    ard <- cards::ard_stack_hierarchical(data, ...)
    cl0 <- match.call()
    env0 <- parent.frame()
    return(.any_row_with_no_term(ard, data, cl0, env0, ...))
  }
  cl <- match.call()
  env <- parent.frame()
  den <- eval(cl$denominator, env)
  if (!is.data.frame(den) || !nrow(den)) {
    stop("ard_hierarchical_or_none(): no records, and no `denominator` data to count ",
         "the groups' N from.", call. = FALSE)
  }
  over <- isTRUE(eval(cl$over_variables, env))
  by <- all.vars(cl$by)
  # a stand-in record of the denominator for each group gives the ARD its
  # shape (every group's N)
  stand_in <- .stand_in_subjects(den, by)
  for (v in all.vars(cl$variables)) stand_in[[v]] <- "(none)"
  e <- new.env(parent = env)
  e$.stand_in <- stand_in
  cl[[1L]] <- quote(cards::ard_stack_hierarchical)
  cl$data <- quote(.stand_in)
  cl$over_variables <- TRUE
  ard <- eval(cl, e)
  keep <- (over & ard$variable %in% "..ard_hierarchical_overall..") | ard$variable %in% by
  ard <- ard[keep, , drop = FALSE]
  ov <- ard$variable %in% "..ard_hierarchical_overall.."
  ard$stat[ov & ard$stat_name == "n"] <- list(0L)
  ard$stat[ov & ard$stat_name == "p"] <- list(0)
  ard
}

# A nested count (SOC / PT, and the any row with over_variables = TRUE)
# split by the subject's worst level of a graded column (AESEV, AETOXGR):
# in each row a subject is counted once, under the worst level of its
# records there.  The levels lowest first: `worst_levels`, else the
# column's factor levels (its code list); neither (a plain column) stops,
# as does a value not among them.  A record with no level counts below every level,
# as `missing_label`, a level of its own (last) only when the data have
# such a record.  The worst column is a group beside `by` (group2 with one
# by column), so a table spreads each arm by the levels; the rows' context
# is "hierarchical_worst" (keep_min_pct() reads a term's percentage as the
# sum of its levels').  The other arguments are
# ard_hierarchical_or_none()'s, which a program calls in its place when it gives `worst`.
#   ard_hierarchical_worst(adae_sub, by = TRT01A, variables = c(AEBODSYS, AEDECOD),
#                          worst = AESEV, denominator = adsl_sub, id = USUBJID)
ard_hierarchical_worst <- function(data, variables, worst, denominator, id, by = NULL,
                                   over_variables = FALSE, worst_levels = NULL,
                                   missing_label = "Missing", ...) {
  cl <- match.call()
  by <- all.vars(cl$by)
  vars <- all.vars(cl$variables)
  w <- all.vars(cl$worst)
  idv <- all.vars(cl$id)
  if (length(w) != 1L || !w %in% names(data)) {
    stop("ard_hierarchical_worst(): `worst` is one column of the data (AESEV); got ",
         paste(deparse(cl$worst), collapse = " "), ".", call. = FALSE)
  }
  x <- data[[w]]
  val <- as.character(x)
  val[!is.na(val) & !nzchar(trimws(val))] <- NA
  if (!length(worst_levels) && !is.factor(x)) {
    stop("ard_hierarchical_worst(): the order of ", w, "'s levels is unknown: it is not a ",
         "factor (a code list's levels), and worst_levels is not given.  Give ",
         "worst_levels (the mildest first), or a code list for ", w, ".", call. = FALSE)
  }
  levs <- if (length(worst_levels)) as.character(worst_levels) else
    if (is.factor(x)) levels(x) else character()
  odd <- setdiff(unique(val[!is.na(val)]), levs)
  if (length(odd)) {
    stop("ard_hierarchical_worst(): ", w, " has values that are not its levels (",
         paste(levs, collapse = ", "), "): ", paste(odd, collapse = ", "),
         "; give every level in worst_levels.", call. = FALSE)
  }
  all_levs <- unique(c(levs, if (anyNA(val)) missing_label))
  # (each by group of the denominator a level, as ard_hierarchical_or_none():
  # an arm with no record still has its columns)
  for (v in intersect(by, intersect(names(data), names(denominator)))) {
    lv <- if (is.factor(denominator[[v]])) levels(denominator[[v]]) else
      sort(unique(as.character(denominator[[v]][!is.na(denominator[[v]])])))
    data[[v]] <- factor(as.character(data[[v]]), levels = union(lv, unique(as.character(data[[v]]))))
  }
  none <- !nrow(data)
  if (none) {
    # (no record: a stand-in subject of each group, counted 0 below)
    data <- .stand_in_subjects(denominator, by)
    for (v in vars) data[[v]] <- "(none)"
    val <- rep(levs[1L], nrow(data))
    if (!isTRUE(over_variables)) {
      # (no any row either: the by variable's counts alone, as
      # ard_hierarchical_or_none() gives)
      ard <- cards::ard_stack_hierarchical(data, variables = dplyr::all_of(vars),
                                           by = dplyr::all_of(by), denominator = denominator,
                                           id = dplyr::all_of(idv), over_variables = TRUE)
      return(ard[ard$variable %in% by, , drop = FALSE])
    }
  }
  # (the rank: a level above a missing one, the last level the worst)
  data$.worst_rank <- ifelse(is.na(val), 0L, match(val, levs))
  depths <- if (none) 0L else c(if (isTRUE(over_variables)) 0L, seq_along(vars))
  one <- function(k) {
    keys <- c(idv, by, vars[seq_len(k)])
    red <- dplyr::slice_max(dplyr::group_by(data, dplyr::across(dplyr::all_of(keys))),
                            .worst_rank, n = 1L, with_ties = FALSE)
    red <- dplyr::ungroup(red)
    red[[w]] <- factor(ifelse(red$.worst_rank == 0L, missing_label,
                              levs[pmax(red$.worst_rank, 1L)]), levels = all_levs)
    a <- cards::ard_hierarchical(red, variables = dplyr::all_of(c(vars[seq_len(k)], w)),
                                 by = dplyr::all_of(by), denominator = denominator,
                                 id = dplyr::all_of(idv))
    .worst_reshape(a, by, vars[seq_len(k)], w)
  }
  out <- .worst_complete(dplyr::bind_rows(lapply(depths, one)), length(by) + 1L, all_levs)
  out$context <- "hierarchical_worst"
  if (none) {
    out$stat[out$stat_name == "n"] <- list(0L)
    out$stat[out$stat_name == "p"] <- list(0)
  }
  structure(out, class = c("card", "tbl_df", "tbl", "data.frame"))
}

# A subject of the denominator for each group of `by` (the first subject
# when there is no by: the Total column)
.stand_in_subjects <- function(den, by) {
  by <- intersect(by, names(den))
  if (!length(by)) return(den[1L, , drop = FALSE])
  den[!duplicated(den[by]), , drop = FALSE]
}

# Each row of a split count in every level (group `j`): a level no subject
# of the row has, n = 0 and p = 0 with the row's N (cards counts the
# levels some subject has)
.worst_complete <- function(out, j, levels) {
  one <- function(x) vapply(x, function(v)
    if (length(v) && !is.na(v[[1L]])) as.character(v[[1L]]) else NA_character_, "")
  wk <- paste0("group", j, "_level")
  lvl <- one(out[[wk]])
  keyed <- setdiff(grep("^(group[0-9]+(_level)?|variable(_level)?)$", names(out), value = TRUE), wk)
  key <- do.call(paste, c(lapply(keyed, function(k) {
    v <- out[[k]]
    if (is.list(v)) one(v) else as.character(v)
  }), sep = "\r"))
  add <- list()
  for (k in unique(key)) {
    have <- unique(lvl[key == k])
    for (l in setdiff(levels, have)) {
      r <- out[key == k & lvl == have[1L], , drop = FALSE]
      r[[wk]] <- rep(list(factor(l, levels = levels)), nrow(r))
      r$stat[r$stat_name == "n"] <- list(0L)
      r$stat[r$stat_name == "p"] <- list(0)
      add[[length(add) + 1L]] <- r
    }
  }
  dplyr::bind_rows(c(list(out), add))
}

# cards::ard_hierarchical(variables = c(<levels above>, <worst>)) with the
# worst column made a group after `by`, and the innermost level of the
# hierarchy the row's variable (none: the any row, cards'
# "..ard_hierarchical_overall..") -- the shape of ard_stack_hierarchical()
.worst_reshape <- function(a, by, above, w) {
  a <- as.data.frame(a, stringsAsFactors = FALSE)
  g <- grep("^group[0-9]+$", names(a), value = TRUE)
  level_of <- function(v) {
    k <- g[vapply(g, function(gg) identical(unique(stats::na.omit(a[[gg]])), v), NA)]
    a[[paste0(k[1L], "_level")]]
  }
  outer <- if (length(above) > 1L) above[-length(above)] else character()
  groups <- c(by, w, outer)
  lvls <- c(lapply(by, level_of), list(a$variable_level), lapply(outer, level_of))
  out <- data.frame(row.names = seq_len(nrow(a)))
  for (j in seq_along(groups)) {
    out[[paste0("group", j)]] <- groups[[j]]
    out[[paste0("group", j, "_level")]] <- lvls[[j]]
  }
  if (length(above)) {
    out$variable <- above[length(above)]
    out$variable_level <- level_of(above[length(above)])
  } else {
    out$variable <- "..ard_hierarchical_overall.."
    out$variable_level <- rep(list(TRUE), nrow(a))
  }
  for (k in setdiff(names(a), c(g, paste0(g, "_level"), "variable", "variable_level"))) {
    out[[k]] <- a[[k]]
  }
  out
}

# The difference in the proportion of subjects between two arms, with its
# confidence interval, in each row of a nested count (SOC / PT, the any
# row): the difference's rows, the counts' rows dropped.  `arms`: two
# levels of the by column, the first minus the second.  method "newcombe":
# Newcombe's hybrid score interval (ratesci::moverci(type = "wilson"), the
# MOVER-Wilson interval).  The rows are cards::diff_ard_hierarchical()'s
# (the by column taken off, the groups after it one number down; context
# "diff_hierarchical", stat_name estimate) and its interval, conf.low and
# conf.high -- proportions, as p is.  A table reads them as a comparison
# column (rtfreporter's plan_compare()).
#   ard |> ard_risk_diff(c("Drug X", "Placebo"))
ard_risk_diff <- function(ard, arms, method = "newcombe", conf_level = 0.95) {
  method <- match.arg(method, "newcombe")
  arms <- as.character(arms)
  if (length(arms) != 2L) {
    stop("ard_risk_diff(): `arms` is two levels of the by column, the first minus the second.",
         call. = FALSE)
  }
  if (!requireNamespace("ratesci", quietly = TRUE)) {
    stop("ard_risk_diff(): the risk difference's interval needs the package ratesci; ",
         "install.packages(\"ratesci\").", call. = FALSE)
  }
  one <- function(x) vapply(x, function(v)
    if (length(v) && !is.na(v[[1L]])) as.character(v[[1L]]) else NA_character_, "")
  gk <- grep("^group[0-9]+$", names(ard), value = TRUE)
  on <- ard$context %in% "hierarchical" & ard$stat_name %in% c("n", "N", "p")
  has <- vapply(gk, function(k) all(arms %in% one(ard[[paste0(k, "_level")]][on])), NA)
  if (!any(on)) {
    # (no hierarchical row left -- no record, or min_pct dropped all: no
    # difference's row; the table shows its empty_text)
    return(structure(ard[0L, , drop = FALSE], class = c("card", "tbl_df", "tbl", "data.frame")))
  }
  if (!any(has)) {
    lv <- unique(stats::na.omit(one(ard[[paste0(gk[1L], "_level")]][on])))
    stop("ard_risk_diff(): ", paste(arms, collapse = " and "), " are not both levels of the ",
         "by column (", paste(lv, collapse = ", "), ").", call. = FALSE)
  }
  byk <- gk[has][1L]
  byl <- paste0(byk, "_level")
  d <- ard[on & !is.na(ard[[byk]]), , drop = FALSE]
  arm <- one(d[[byl]])
  d <- d[arm %in% arms, , drop = FALSE]
  arm <- arm[arm %in% arms]
  # (a row of the table: every group but the by column, and its variable)
  others <- setdiff(gk, byk)
  part <- function(ks) do.call(paste, c(lapply(ks, function(k) {
    v <- d[[if (k %in% gk) paste0(k, "_level") else k]]
    paste(if (k %in% gk) d[[k]] else "", if (is.list(v)) one(v) else as.character(v))
  }), sep = "\r"))
  key <- part(c(others, "variable", "variable_level"))
  # (the groups beside the by column: with two by variables an arm's N is
  # one per value of the other)
  gkey <- if (length(others)) part(others) else rep("", nrow(d))
  num <- function(i) if (length(i)) suppressWarnings(as.numeric(d$stat[[i[1L]]])) else NA_real_
  stat_of <- function(k, a, s) num(which(key == k & arm == a & d$stat_name == s))
  keys <- unique(key[d$stat_name == "n"])
  # (an arm's N in the row's own key, else in the same groups' other rows)
  n_of <- function(k, a) {
    v <- stat_of(k, a, "N")
    if (!is.na(v)) return(v)
    i <- which(key == k)[1L]
    num(which(gkey == gkey[i] & arm == a & d$stat_name == "N"))
  }
  x1 <- vapply(keys, stat_of, 0, a = arms[1L], s = "n")
  x2 <- vapply(keys, stat_of, 0, a = arms[2L], s = "n")
  x1[is.na(x1)] <- 0
  x2[is.na(x2)] <- 0
  big1 <- vapply(keys, n_of, 0, a = arms[1L])
  big2 <- vapply(keys, n_of, 0, a = arms[2L])
  e <- ratesci::moverci(x1, big1, x2, big2,
                        contrast = "RD", type = "wilson", level = conf_level)$estimates
  e <- matrix(e, ncol = ncol(e), dimnames = dimnames(e))
  # (a group with no subject in the row's stratum: no difference, NA)
  e[!(big1 > 0 & big2 > 0) | is.na(big1) | is.na(big2), ] <- NA_real_
  rows <- lapply(seq_along(keys), function(j) {
    i <- which(key == keys[j] & d$stat_name == "n")[1L]
    r <- d[rep(i, 3L), , drop = FALSE]
    r$stat_name <- c("estimate", "conf.low", "conf.high")
    r$stat_label <- c("Risk difference", "CI lower limit", "CI upper limit")
    r$stat <- list(e[j, "est"], e[j, "lower"], e[j, "upper"])
    p <- which(key == keys[j] & d$stat_name == "p")
    if ("fmt_fun" %in% names(r) && length(p)) r$fmt_fun <- rep(d$fmt_fun[p[1L]], 3L)
    r$context <- "diff_hierarchical"
    r
  })
  out <- as.data.frame(dplyr::bind_rows(rows))
  # (the by column off: the groups after it one number down)
  out[c(byk, byl)] <- NULL
  after <- gk[as.integer(sub("^group", "", gk)) > as.integer(sub("^group", "", byk))]
  for (k in after) {
    to <- paste0("group", as.integer(sub("^group", "", k)) - 1L)
    names(out)[names(out) == k] <- to
    names(out)[names(out) == paste0(k, "_level")] <- paste0(to, "_level")
  }
  structure(out, class = c("card", "tbl_df", "tbl", "data.frame"))
}

# A hierarchical ARD (cards::ard_stack_hierarchical(), SOC / PT) with its
# code lists' values no subject has, counted 0 -- cards counts only the
# values some group has.  The outermost variable: each level of its factor
# (its code list) without a row gets one in every group, n = 0 and p = 0,
# N the group's.  An inner variable's value: only where `under` names the
# value one level out it sits under (as they are in the ARD); one without
# is not added, and a message says which.  The rows keep the factors'
# levels: the table's order is the code lists'.
# Under an overall row of 0 (no subject has any event) nothing is added:
# such a table shows its overall row alone; `when_none = TRUE` adds the
# code lists' values all the same.
#   complete_hierarchy(ard, c("AEBODSYS", "AEDECOD"),
#                      under = list(AEDECOD = c("Blurred vision" = "EYE DISORDERS")))
complete_hierarchy <- function(ard, variables, under = list(), when_none = FALSE) {
  ov <- ard$variable %in% "..ard_hierarchical_overall.." & ard$stat_name %in% "n"
  none <- !any(ard$variable %in% variables & ard$context %in% "hierarchical") ||
    (any(ov) && all(suppressWarnings(as.numeric(unlist(ard$stat[ov]))) %in% 0))
  if (none && !isTRUE(when_none)) return(ard)
  hier <- ard[ard$variable %in% variables & ard$context %in% "hierarchical", , drop = FALSE]
  if (!nrow(hier)) return(ard)
  gcols <- grep("^group[0-9]+$", names(ard), value = TRUE)
  one <- function(x) if (is.null(x) || !length(x) || is.na(x[[1L]])) NA_character_ else as.character(x[[1L]])
  # a row's groups that are not the hierarchy's (the by columns), and its statistic
  key_of <- function(d) vapply(seq_len(nrow(d)), function(i) {
    g <- vapply(gcols, function(k) one(d[[k]][i]), "")
    gl <- vapply(gcols, function(k) one(d[[paste0(k, "_level")]][[i]]), "")
    on <- !is.na(g) & !g %in% variables
    paste(c(g[on], gl[on], d$stat_name[i]), collapse = "\r")
  }, "")
  as_level <- function(v, levels) if (is.null(levels)) v else factor(v, levels = levels)
  added <- list()
  for (d in seq_along(variables)) {
    v <- variables[d]
    rows <- hier[hier$variable == v, , drop = FALSE]
    if (!nrow(rows)) next
    lv <- levels(rows$variable_level[[1L]])
    seen <- unique(vapply(rows$variable_level, one, ""))
    parent <- if (d > 1L) under[[v]]
    if (d == 1L) {
      miss <- setdiff(lv, seen)
    } else {
      cand <- if (is.null(lv)) names(parent) else lv
      miss <- setdiff(cand, seen)
      lost <- setdiff(miss, names(parent))
      if (length(lost)) {
        message(sprintf("complete_hierarchy(): %s: %s not added (`under` does not say its %s).",
                        v, paste0("\"", lost, "\"", collapse = ", "), variables[d - 1L]))
      }
      miss <- intersect(miss, names(parent))
    }
    if (!length(miss)) next
    # a row of each group and statistic, as the rows of the new values
    tmpl <- rows[!duplicated(key_of(rows)), , drop = FALSE]
    for (m in miss) {
      r <- tmpl
      r$variable_level <- rep(list(as_level(m, lv)), nrow(r))
      if (d > 1L) {
        # its parent's row: the parent, and the parent's own levels out
        p <- unname(parent[[m]])
        prow <- hier[hier$variable == variables[d - 1L] &
                       vapply(hier$variable_level, one, "") %in% p, , drop = FALSE]
        if (!nrow(prow)) {
          message(sprintf("complete_hierarchy(): %s: \"%s\" not added (no %s \"%s\").",
                          v, m, variables[d - 1L], p))
          next
        }
        up <- list()
        for (k in gcols) {
          g <- one(prow[[k]][1L])
          if (!is.na(g) && g %in% variables) up[[g]] <- prow[[paste0(k, "_level")]][[1L]]
        }
        up[[variables[d - 1L]]] <- prow$variable_level[[1L]]
        for (k in gcols) {
          g <- vapply(r[[k]], one, "")
          on <- !is.na(g) & g %in% names(up)
          if (any(on)) r[[paste0(k, "_level")]][on] <- up[g[on]]
        }
      }
      r$stat[r$stat_name == "n"] <- list(0L)
      r$stat[r$stat_name == "p"] <- list(0)
      if ("stat_fmt" %in% names(r)) r$stat_fmt <- rep(list(NULL), nrow(r))
      added[[length(added) + 1L]] <- r
      hier <- dplyr::bind_rows(hier, r)
    }
  }
  if (!length(added)) return(ard)
  out <- dplyr::bind_rows(ard, added)
  class(out) <- class(ard)
  out
}

# BIGN: the column headings' N, apart from the table's rows.  The ARD
# program tags them with analysis_id "BIGN" (tag_ard()).  bign_values()
# gives their n for plan_col_header(values = ): each group's, named by its
# value -- or by its label, `labels` being code = label as the table's
# plan_labels() entry -- with `total` (a Total column's heading) as their
# sum; one unnamed number when BIGN has no group; NULL when the ARD has no
# BIGN row (or no analysis_id).  bign_drop() leaves the table's rows and
# keeps BIGN's aside (attribute tfl_bign), where bign_values() reads them
# when the ARD has none: a report of several tables from one ARD, its
# program dropping them once, has the headings' N for each.  The rows of
# the subjects with a record (analysis_id "ANY_RECORD") go too, kept aside
# as attribute tfl_any_record: no table prints them.  So a report
# program runs without tflspec (tflspec's tfl_bign_values() and
# tfl_bign_drop() are these two).
#   bign <- bign_values(ard, labels = c(A = "Drug A"), total = "Total")
#   ard <- bign_drop(ard)
bign_values <- function(ard, labels = NULL, total = NULL) {
  kept <- attr(ard, "tfl_bign", exact = TRUE)
  has <- "analysis_id" %in% names(ard) && any(as.character(ard[["analysis_id"]]) %in% "BIGN")
  if (!has && is.data.frame(kept)) ard <- kept
  if (!all(c("analysis_id", "stat_name", "stat") %in% names(ard))) return(NULL)
  b <- ard[as.character(ard$analysis_id) %in% "BIGN" &
             as.character(ard$stat_name) %in% "n", , drop = FALSE]
  if (!nrow(b)) return(NULL)
  # (several column variables, by: [TRT01A, SEX]: BIGN tabulates each; the
  # headings' N are the first one's groups -- the others' rows would add
  # the same subjects again, in the Total's sum)
  k <- 1L
  if ("variable" %in% names(b)) {
    vr <- as.character(b$variable)
    k <- length(unique(vr))
    if (k > 1L) b <- b[vr %in% vr[[1L]], , drop = FALSE]
  }
  lv <- if ("variable_level" %in% names(b)) b$variable_level else rep(list(NULL), nrow(b))
  nm <- vapply(lv, function(x) if (length(x) && !is.na(x[[1L]])) as.character(x[[1L]]) else "", "")
  n <- stats::setNames(as.numeric(unlist(b$stat)), nm)
  # one group with two different N: an error (the header would take the first).
  # The same N twice is fine.  Other rows are other groups: another report's or analysis,
  # another variable's (TRT01A "Y" and SAFFL "Y"), a page, a parameter, a
  # stratum (the group columns)
  gc <- intersect(c("output_id", "analysis_id", "variable", grep("^group[0-9]+(_level)?$", names(b), value = TRUE)), names(b))
  part <- if (length(gc)) do.call(paste, c(lapply(gc, function(col) vapply(
    b[[col]], function(x) paste(as.character(x), collapse = ","), "")), sep = "|")) else rep("", nrow(b))
  id <- paste(nm, part, sep = "|")
  for (one in unique(id[nzchar(nm)])) {
    v <- unique(n[id == one])
    if (length(v) > 1L) {
      who <- if ("output_id" %in% names(b)) unique(as.character(b$output_id[id == one])) else character()
      stop(sprintf("the header N disagrees%s: group %s has the N %s (BIGN counts each group once)",
                   if (length(who)) paste0(" in report ", paste(who, collapse = ", ")) else "",
                   nm[id == one][1L], paste(v, collapse = " and ")), call. = FALSE)
    }
  }
  if (all(!nzchar(nm))) return(list(n = unname(n[1L])))
  n <- n[nzchar(nm)]
  labels <- unlist(labels)
  if (is.character(labels) && !is.null(names(labels))) {
    hit <- names(n) %in% names(labels)
    names(n)[hit] <- unname(labels[names(n)[hit]])
  }
  if (is.character(total) && length(total) == 1L && !is.na(total) && nzchar(total) &&
        !total %in% names(n)) {
    n <- c(n, stats::setNames(sum(n), total))
    # (the Total of several column variables sits under Total____Total)
    if (k > 1L) n <- c(n, stats::setNames(n[[total]], paste(rep(total, k), collapse = "____")))
  }
  list(n = n)
}
bign_drop <- function(ard) {
  if (!"analysis_id" %in% names(ard)) return(ard)
  id <- as.character(ard$analysis_id)
  is_b <- id %in% "BIGN"
  # (the subjects with a record, ANY_RECORD: never a row of the table either;
  # kept aside, attribute tfl_any_record, for the test of a table of no
  # record)
  is_r <- id %in% "ANY_RECORD"
  if (!any(is_b | is_r)) return(ard)
  out <- ard[!(is_b | is_r), , drop = FALSE]
  if (any(is_b)) attr(out, "tfl_bign") <- ard[is_b, , drop = FALSE]
  if (any(is_r)) attr(out, "tfl_any_record") <- ard[is_r, , drop = FALSE]
  out
}

# Whether a table's ARD has no record (SR1278): the subjects with a record
# are 0 in every group.  The one place that knows where that number is:
# the ANY_RECORD rows tflspec adds (SR1275); else a nested count's first
# row (t_hierarchy's "subjects with at least one event"); else BIGN's N,
# when the table counts BIGN's subjects themselves (demog).  The rows or
# what bign_drop() kept aside of them.  A table with none of them: FALSE
# (its rows are shown).  A template's plan_empty(when = ) calls this.
records_none <- function(ard) {
  n_of <- function(d, keep) {
    if (!is.data.frame(d) || !all(c("stat_name", "stat") %in% names(d))) return(NULL)
    k <- keep(d) & as.character(d$stat_name) %in% "n"
    if (!any(k)) return(NULL)
    suppressWarnings(as.numeric(unlist(d$stat[k])))
  }
  id_is <- function(x) function(d) "analysis_id" %in% names(d) & as.character(d$analysis_id) %in% x
  over <- function(d) if ("variable" %in% names(d)) as.character(d$variable) %in% "..ard_hierarchical_overall.." else rep(FALSE, nrow(d))
  n <- NULL
  for (f in list(function() n_of(ard, id_is("ANY_RECORD")),
                 function() n_of(attr(ard, "tfl_any_record", exact = TRUE), id_is("ANY_RECORD")),
                 function() n_of(ard, over),
                 function() n_of(ard, id_is("BIGN")),
                 function() n_of(attr(ard, "tfl_bign", exact = TRUE), id_is("BIGN")))) {
    n <- f()
    if (!is.null(n)) break
  }
  !is.null(n) && all(!is.na(n) & n == 0)
}

# One statistic of an ARD, as text: the row of the analysis, the variable
# (and its level), the statistic and the groups named (`TRT01A =
# "Placebo"`); exactly one row, or the program stops and says how many.
# With `digits` the value is rounded by the study's rule (fmt_num()), as a
# table cell is; a figure's label gives `digits`.  Without it the text is
# the ARD's own (stat_fmt: the formats of study_setup.R, rounded by cards),
# which need not be a table's decimals: for reading the ARD's own text.
# A missing value is `na`.
#   ard_value(ard, "KM", "prob", "estimate", TRT01A = "Placebo", level = 0.5)
ard_value <- function(ard, analysis_id, variable, stat, ..., level = NULL,
                      digits = NULL, na = "NE") {
  chr <- function(x) {
    if (!is.list(x)) return(as.character(x))
    vapply(x, function(v) if (length(v)) as.character(v[[1L]]) else NA_character_, "")
  }
  k <- ard$analysis_id %in% analysis_id & ard$variable %in% variable &
    ard$stat_name %in% stat
  if (!is.null(level)) k <- k & chr(ard$variable_level) %in% as.character(level)
  groups <- list(...)
  for (g in names(groups)) {
    hit <- rep(FALSE, nrow(ard))
    for (col in grep("^group[0-9]+$", names(ard), value = TRUE)) {
      hit <- hit | (chr(ard[[col]]) %in% g &
                      chr(ard[[paste0(col, "_level")]]) %in% as.character(groups[[g]]))
    }
    k <- k & hit
  }
  if (sum(k) != 1L) {
    what <- paste(c(analysis_id, variable, if (!is.null(level)) paste("level", level), stat,
                    if (length(groups)) paste0(names(groups), " = ", unlist(groups))),
                  collapse = ", ")
    stop(sprintf("ard_value(): %d rows of the ARD are %s, not one.", sum(k), what),
         call. = FALSE)
  }
  i <- which(k)
  v <- if (is.list(ard$stat)) ard$stat[[i]] else ard$stat[i]
  if (!length(v) || is.na(v[[1L]])) return(na)
  if (!is.null(digits)) return(fmt_num(v[[1L]], digits, na = na))
  f <- if ("stat_fmt" %in% names(ard)) {
    if (is.list(ard$stat_fmt)) ard$stat_fmt[[i]] else ard$stat_fmt[i]
  }
  if (!length(f) || is.na(f[[1L]])) as.character(v[[1L]]) else as.character(f[[1L]])
}

# Statistics of an ARD as a data frame: a row per group (and level of the
# variable), a column per statistic (its value).  `by` names the group
# columns kept (by their variables' names: TRT01A); the variable's levels
# are a column of the variable's name; several analyses or variables add
# their columns `analysis_id`, `variable`.  A group column whose levels the
# ARD holds as a factor is a factor in their order; levels that are all
# numbers stay text, for as.numeric() to read.
#   ard_stats(ard, "KM", "time", "n.risk", by = "TRT01A")  # TRT01A, time, n.risk
ard_stats <- function(ard, analysis_id, variable = NULL, stats, by = NULL) {
  chr <- function(x) {
    if (!is.list(x)) return(as.character(x))
    vapply(x, function(v) if (length(v)) as.character(v[[1L]]) else NA_character_, "")
  }
  num <- function(x) suppressWarnings(as.numeric(chr(x)))
  k <- ard$analysis_id %in% analysis_id & ard$stat_name %in% stats
  if (!is.null(variable)) k <- k & ard$variable %in% variable
  a <- ard[k, , drop = FALSE]
  if (!nrow(a)) {
    stop(sprintf("ard_stats(): the ARD has no rows of %s, %s.",
                 paste(analysis_id, collapse = ", "), paste(stats, collapse = ", ")),
         call. = FALSE)
  }
  gcols <- grep("^group[0-9]+$", names(a), value = TRUE)
  if (is.null(by)) by <- unique(stats::na.omit(unlist(lapply(gcols, function(g) chr(a[[g]])))))
  keys <- data.frame(row.names = seq_len(nrow(a)))
  if (length(unique(a$analysis_id)) > 1L) keys$analysis_id <- a$analysis_id
  for (g in by) {
    v <- rep(NA_character_, nrow(a))
    lev <- character()
    for (col in gcols) {
      at <- chr(a[[col]]) %in% g
      l <- a[[paste0(col, "_level")]][at]
      v[at] <- chr(l)
      lev <- c(lev, unlist(lapply(if (is.list(l)) l else list(l), levels)))
    }
    lev <- unique(lev)
    ordered <- length(lev) && all(is.na(v) | v %in% lev) && anyNA(suppressWarnings(as.numeric(lev)))
    keys[[g]] <- if (ordered) factor(v, intersect(lev, v)) else v
  }
  vars <- unique(a$variable)
  if (length(vars) > 1L) keys$variable <- a$variable
  if ("variable_level" %in% names(a)) {
    lv <- chr(a$variable_level)
    if (!all(is.na(lv))) {
      nm <- if (length(vars) == 1L) vars else "level"
      keys[[nm]] <- if (all(is.na(lv) | !is.na(num(a$variable_level)))) num(a$variable_level) else lv
    }
  }
  id <- do.call(paste, c(lapply(keys, as.character), list(sep = "\r")))
  if (!ncol(keys)) id <- rep("", nrow(a))
  first <- !duplicated(id)
  out <- keys[first, , drop = FALSE]
  for (s in stats) {
    at <- a$stat_name == s
    out[[s]] <- num(a$stat)[at][match(id[first], id[at])]
  }
  rownames(out) <- NULL
  out
}

# A report's own ARD file (ext "rds") or its record (ext "csv"), in the
# fixed place of the reports' ARDs, output/ard/report/: the id with any
# character but a letter, a digit, `.`, `_` or `-` as `_`, as its ARD
# program's name
report_ard_file <- function(report_id, ext = "rds") {
  file.path("output", "ard", "report",
            paste0(gsub("[^A-Za-z0-9._-]", "_", report_id), ".", ext))
}

# The fingerprint of a report's ARD definition as its record
# (output/ard/report/<id>.csv) holds it from when its ARD was built (""
# when none was)
ard_fingerprint <- function(report_id) {
  f <- report_ard_file(report_id, "csv")
  if (!file.exists(f)) return("")
  st <- utils::read.csv(f, colClasses = "character")
  d <- st$definition[st$output_id == report_id]
  if (!length(d) || is.na(d[1L])) "" else d[1L]
}

# One report's ARD, from its own file (what save_ard() wrote), or the
# program stops and says which ARD program to run first: no file, or no
# rows.  What a program reading a report's ARD calls, its own or another
# report's.
#   ard <- read_ard("T-14-2-1")
read_ard <- function(report_id) {
  if (!is.character(report_id) || length(report_id) != 1L || is.na(report_id)) {
    stop("read_ard(): `report_id` is one output id.", call. = FALSE)
  }
  prog <- file.path("programs", "ard",
                    paste0(gsub("[^A-Za-z0-9._-]", "_", report_id), ".R"))
  f <- report_ard_file(report_id)
  if (!file.exists(f)) {
    stop(sprintf("There is no ARD of %s (%s): run %s first.", report_id, f, prog),
         call. = FALSE)
  }
  ard <- readRDS(f)
  if (!nrow(ard)) {
    stop(sprintf("The ARD of %s has no rows: run %s first.", report_id, prog),
         call. = FALSE)
  }
  ard
}

# The md5 of a setup file as an ARD depends on it ("" when the file is not
# there): of study_setup.R its common and ARD sections only -- from its
# line "# ==== common:" to its line "# ==== page:" -- so a change of the
# reports' page (the font, a header) does not mark the ARDs outdated; of a
# file without those lines, the whole file
setup_md5 <- function(file) {
  if (!file.exists(file)) return("")
  b <- readBin(file, "raw", file.size(file))
  from <- grepRaw("\n# ==== common:", b, fixed = TRUE)
  to <- grepRaw("\n# ==== page:", b, fixed = TRUE)
  if (length(from) && length(to) && to > from) {
    tmp <- tempfile(fileext = ".R")
    on.exit(unlink(tmp), add = TRUE)
    writeBin(b[(from + 1L):to], tmp)
    file <- tmp
  }
  unname(tools::md5sum(file))
}

# One report's ARD (the object named `ard`) into its own file,
# output/ard/report/<id>.rds, and what was built into its record next to
# it, <id>.csv: the report, its definition's fingerprint, when, how many
# rows, and the md5 of the files `sources` names (the study's setup:
# option tflspec.ard_sources; of study_setup.R its common and ARD
# sections, setup_md5()).  No other report's file is read or written: the
# study ARD is collect_ard() of these files.
save_ard <- function(ard, report_id, definition = NA_character_,
                     sources = getOption("tflspec.ard_sources")) {
  f <- report_ard_file(report_id)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(f, ".tmp")
  saveRDS(ard, tmp)
  if (!file.rename(tmp, f)) {
    stop(sprintf("save_ard(): %s could not be written (is it open elsewhere?).", f),
         call. = FALSE)
  }
  row <- data.frame(output_id = report_id, definition = definition,
                    built = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                    rows = as.character(nrow(ard)), error = "",
                    stringsAsFactors = FALSE)
  for (k in names(sources)) {
    row[[k]] <- setup_md5(sources[[k]])
  }
  utils::write.csv(row, report_ard_file(report_id, "csv"), row.names = FALSE)
  cat(sprintf("%s: %d rows into %s\n", report_id, nrow(ard), f))
  invisible(ard)
}

# The study ARD: every report's ARD file (output/ard/report/<id>.rds)
# bound into output/ard/ard.rds -- those of `ids` first, in that order
# (the order the run made them), then any other in the files' order -- and
# the reports' records (<id>.csv) bound into output/ard/ard_status.csv.
# Nothing is computed: the study ARD is the reports' files as they are.  A
# run calls it once, at its end; the files of the reports are left as they
# are.
#   collect_ard()
collect_ard <- function(ids = NULL) {
  dir <- file.path("output", "ard", "report")
  files <- list.files(dir, "[.]rds$", full.names = TRUE)
  if (length(ids)) {
    want <- report_ard_file(unique(ids))
    files <- c(want[want %in% files], sort(setdiff(files, want)))
  }
  ard <- do.call(dplyr::bind_rows, lapply(files, readRDS))
  if (is.null(ard)) ard <- data.frame()
  saveRDS(ard, file.path("output", "ard", "ard.rds"))
  recs <- list.files(dir, "[.]csv$", full.names = TRUE)
  if (length(ids)) {
    want <- report_ard_file(unique(ids), "csv")
    recs <- c(want[want %in% recs], sort(setdiff(recs, want)))
  }
  st <- lapply(recs, utils::read.csv, colClasses = "character")
  cols <- unique(unlist(lapply(st, names)))
  st <- lapply(st, function(s) {
    for (k in setdiff(cols, names(s))) s[[k]] <- rep("", nrow(s))
    s[cols]
  })
  st <- if (length(st)) do.call(rbind, st) else
    data.frame(output_id = character(), definition = character(), built = character(),
               rows = character(), error = character(), stringsAsFactors = FALSE)
  utils::write.csv(st, file.path("output", "ard", "ard_status.csv"), row.names = FALSE)
  cat(sprintf("the study ARD: %d report(s), %d rows into output/ard/ard.rds\n",
              length(files), nrow(ard)))
  invisible(ard)
}

# ---- tflspec's functions the programs call: tfl_read_ard()
# (tflspec's own, written here: the programs run without tflspec)
tfl_read_ard <- function (path, format = NULL) 
{
    if (is.character(path) && length(path) == 1L && !file.exists(path)) {
        .ard_stop(sprintf("tfl_read_ard(): no file %s.", path))
    }
    if (is.null(format) && tolower(tools::file_ext(path)) == "csv") 
        format <- "csv"
    format <- if (identical(format, "csv")) 
        "csv"
    else .ard_io_format(path, format)
    if (format == "rds") 
        return(readRDS(path))
    if (format %in% c("json", "yaml")) {
        obj <- if (format == "json") 
            jsonlite::fromJSON(path, simplifyVector = FALSE)
        else .yaml_read(path)
        if (is.null(obj$rows) || is.null(obj$columns)) {
            .ard_stop(sprintf(paste0("tfl_read_ard(): %s is not the \"rows\" shape of tfl_write_ard() ", 
                "(cards' nested shape cannot be read back)."), basename(path)))
        }
        cols <- names(obj$columns)
        d <- as.data.frame(lapply(stats::setNames(cols, cols), function(cn) {
            vals <- lapply(obj$rows, function(r) {
                v <- r[[cn]]
                if (is.null(v)) 
                  NA
                else if (is.list(v)) 
                  unlist(v)
                else v
            })
            if (identical(obj$columns[[cn]], "list")) 
                I(vals)
            else unlist(lapply(vals, function(v) if (length(v)) 
                v[1L]
            else NA))
        }), stringsAsFactors = FALSE, check.names = FALSE)
        for (cn in cols) if (inherits(d[[cn]], "AsIs")) 
            d[[cn]] <- unclass(d[[cn]])
        for (cn in intersect(c("warning", "error"), names(d))) {
            d[[cn]] <- lapply(d[[cn]], function(v) if (length(v) == 1L && is.na(v)) 
                NULL
            else v)
        }
        lv <- obj$levels %||% list()
        for (lc in .ard_level_cols(d)) {
            key <- if (lc == "variable_level") 
                d$variable
            else d[[sub("_level$", "", lc)]]
            d[[lc]] <- lapply(seq_len(nrow(d)), function(i) {
                v <- d[[lc]][[i]]
                if (length(v) == 1L && is.na(v)) 
                  return(NULL)
                l <- lv[[key[i]]]
                if (!is.null(l)) 
                  factor(as.character(v), levels = unlist(l))
                else v
            })
        }
        d$stat <- lapply(d$stat, function(v) if (length(v) == 1L && is.na(v)) 
            NULL
        else v)
    }
    else {
        d <- if (format == "csv") 
            .csv_read(path, stringsAsFactors = FALSE, colClasses = "character")
        else {
            .ard_need("haven", "tfl_read_ard() of an .xpt file")
            x <- as.data.frame(haven::read_xpt(path))
            x[] <- lapply(x, function(v) {
                for (a in c("label", "format.sas", "width", "display_width", "haven_meta")) attr(v, a) <- NULL
                v
            })
            x
        }
        back <- c(OUTID = "output_id", ANID = "analysis_id", POPID = "population_id", VARIABLE = "variable", 
            VARLVL = "variable_level", CONTEXT = "context", STATNAME = "stat_name", STATLBL = "stat_label", 
            STAT = "stat", STATFMT = "stat_fmt", PAIRWISE = "pairwise")
        up <- toupper(names(d))
        hit <- up %in% names(back)
        names(d)[hit] <- back[up[hit]]
        names(d) <- sub("^GRP([0-9]+)LVL$", "group\\1_level", sub("^GRP([0-9]+)$", "group\\1", names(d)))
        for (lc in c(.ard_level_cols(d), "stat")) {
            d[[lc]] <- lapply(d[[lc]], function(v) {
                if (is.na(v) || identical(v, "")) 
                  return(NULL)
                if (lc == "stat") {
                  n <- suppressWarnings(as.numeric(v))
                  if (!is.na(n)) 
                    return(n)
                }
                v
            })
        }
    }
    if (requireNamespace("cards", quietly = TRUE)) {
        d <- cards::as_card(d, check = FALSE)
    }
    d
}

.ard_stop <- function (...) 
stop(..., call. = FALSE)

.ard_io_format <- function (path, format) 
{
    if (!is.null(format)) {
        return(match.arg(tolower(format), c("json", "yaml", "xpt", "rds")))
    }
    ext <- tolower(tools::file_ext(path))
    switch(ext, json = "json", yaml = , yml = "yaml", xpt = "xpt", rds = "rds", .ard_stop(sprintf(paste0("The format of %s is not known from its extension; give `format` ", 
        "(json, yaml, xpt, rds)."), path)))
}

.yaml_read <- function (path, ...) 
{
    yaml::yaml.load(paste(.read_utf8(path), collapse = "\n"), error.label = path, ...)
}

`%||%` <- function (a, b) 
if (is.null(a)) b else a

.ard_level_cols <- function (d) 
{
    g <- grep("^group[0-9]+_level$", names(d), value = TRUE)
    c(g, intersect("variable_level", names(d)))
}

.csv_read <- function (path, ...) 
{
    x <- .read_utf8(path)
    if (!length(x)) 
        stop("no lines available in input", call. = FALSE)
    utils::read.csv(text = x, encoding = "UTF-8", ...)
}

.ard_need <- function (pkg, what) 
{
    if (!requireNamespace(pkg, quietly = TRUE)) {
        .ard_stop(sprintf("%s needs the package '%s'. Install it: install.packages(\"%s\").", what, pkg, 
            pkg))
    }
    invisible(TRUE)
}

.read_utf8 <- function (path) 
{
    x <- readLines(path, warn = FALSE, encoding = "UTF-8")
    if (length(x)) 
        x[1L] <- sub("^﻿", "", x[1L])
    x
}

# ---- (the end of tflspec's functions)
