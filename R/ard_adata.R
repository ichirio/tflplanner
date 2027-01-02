# The analysis data of a study's ARD definition (tflspec's sheet
# `analysis_data`): named data the analyses read -- made from a dataset or
# another analysis data, kept to a population's subjects and the records a
# condition keeps, with columns of the population's data added, columns
# derived, one row per set of values.  The study's: one name, one meaning,
# for every report.  The ARD tab shows a report's first (1. the analysis
# data, 2. the analyses); an analysis names one in `data`.

# the sheet (no rows when the study has none)
# (the sheet normalized once while it is the same: the report list asks
# for every report's rows)
.adata_memo <- new.env(parent = emptyenv())
.adata_rows <- function(x, output_id = NULL) {
  raw <- x$ard$analysis_data %||% data.frame()
  if (!identical(.adata_memo$raw, raw)) {
    .adata_memo$d <- .normalize_ard_sheet(raw, "analysis_data")
    .adata_memo$raw <- raw
  }
  d <- .adata_memo$d
  if (is.null(output_id)) d else
    d[!is.na(d$output_id) & d$output_id %in% output_id, , drop = FALSE]
}

# A report's rows of the sheet replaced by `rows` (in the place of its
# first row; a report with none yet: at the end).  An analysis data is a
# report's: its rows name the report.
.adata_set_rows <- function(x, output_id, rows) {
  .ard_edit(x, output_id, function(x) .adata_put_rows(x, output_id, rows))
}
.adata_put_rows <- function(x, output_id, rows) {
  rows <- .normalize_ard_sheet(as.data.frame(rows, stringsAsFactors = FALSE), "analysis_data")
  rows$output_id <- rep(output_id, nrow(rows))
  .draft_rows(x, "analysis_data", rows)
}

# the rows a data is made from, from the first to itself (NULL: none)
.adata_chain <- function(ad, id) {
  out <- character()
  while (length(id) && !is.na(id) && id %in% ad$data_id && !id %in% out) {
    out <- c(id, out)
    id <- ad$from[match(id, ad$data_id)]
  }
  if (length(out)) out
}

# The data a `join` cell (`join(<data>, ...) | join(...)`) reads
.adata_join_data <- function(v) {
  v <- as.character(v[!is.na(v)])
  m <- unlist(regmatches(v, gregexpr("\\bjoin\\(\\s*[A-Za-z.][A-Za-z0-9._]*", v)))
  unique(sub("^join\\(\\s*", "", m))
}

# `join` cells with the data named `from` (a vector) called `to`
.adata_join_rename <- function(v, from, to) {
  for (i in which(!is.na(v))) {
    at <- gregexpr("\\bjoin\\(\\s*[A-Za-z.][A-Za-z0-9._]*", v[i])
    nm <- sub("^join\\(\\s*", "", regmatches(v[i], at)[[1L]])
    regmatches(v[i], at) <- list(paste0("join(", ifelse(nm %in% from, to[match(nm, from)], nm)))
  }
  v
}

# The analysis data the `code` and `then` of the data `id` read by name
.adata_code_reads <- function(ad, id) {
  i <- match(id, ad$data_id)
  txt <- c(ad[["code"]][i], ad[["then"]][i])
  txt <- txt[!is.na(txt) & nzchar(trimws(txt))]
  unique(unlist(lapply(txt, function(x) {
    intersect(tryCatch(all.names(parse(text = x, keep.source = FALSE)),
                       error = function(e) character()), setdiff(ad$data_id, id))
  })))
}

# The data whose subjects each of a report's rows (`ad`) keeps, as the
# program makes it: its `subjects_in`; blank, the report's subjects data
# adsl_sub for a records row below it (tflspec's one rule, SR0237); `none`:
# nobody's, every subject (NA)
.adata_subjects <- function(ad) {
  if (is.null(ad) || !nrow(ad)) return(character())
  v <- as.character(tflspec::.adata_subjects_in_default(ad)$subjects_in %||% rep(NA, nrow(ad)))
  v[.is_blank_v(v) | (v == "none" & !"none" %in% ad$data_id)] <- NA_character_
  v
}
# The rows `ad` with `want` as what each keeps to (.adata_subjects()): the
# cell written only where it would say otherwise
.adata_put_subjects <- function(ad, want) {
  for (i in seq_len(nrow(ad))) {
    if (identical(.adata_subjects(ad)[i], want[i])) next
    ad$subjects_in[i] <- if (is.na(want[i])) "none" else want[i]
  }
  ad
}

# the datasets an analysis data is made from: the first one, its analysis
# set's, and those of the data whose subjects it keeps (in that order)
.adata_datasets <- function(ad, id, po = NULL, seen = character()) {
  out <- character()
  for (d in .adata_chain(ad, id)) {
    i <- match(d, ad$data_id)
    f <- ad$from[i]
    if (!f %in% ad$data_id) out <- c(out, f)
    p <- ad$population_id[i]
    if (!is.na(p) && !is.null(po)) out <- c(out, po$dataset[match(p, po$population_id)])
    s <- .adata_subjects(ad)[i]
    if (!is.na(s) && !s %in% c(seen, d)) out <- c(out, .adata_datasets(ad, s, po, c(seen, d)))
    # (the data a `join` reads: its dataset is read too, t_response's adrs_sub)
    # (and the data its `code` or `then` reads by name: a data made by R of its own)
    for (j in c(.adata_join_data(ad[["join"]][i]), .adata_code_reads(ad, d))) {
      if (j %in% ad$data_id && !j %in% c(seen, d)) out <- c(out, .adata_datasets(ad, j, po, c(seen, d)))
    }
  }
  unique(out[!is.na(out)])
}

# its analysis set: its own population, else that of the data whose
# subjects it keeps, else the nearest above it (tflspec's rule)
.adata_pop <- function(ad, id, seen = character()) {
  for (d in rev(.adata_chain(ad, id))) {
    i <- match(d, ad$data_id)
    p <- ad$population_id[i]
    if (!is.na(p)) return(p)
    s <- .adata_subjects(ad)[i]
    if (!is.na(s) && !s %in% c(seen, d)) return(.adata_pop(ad, s, c(seen, d)))
  }
  NA_character_
}

# The analysis data of one row a subject: made from the analysis sets'
# dataset (ADSL).  The others are kept to their subjects.
.adata_subject_level <- function(x, output_id) {
  ad <- .adata_rows(x, output_id)
  if (!nrow(ad)) return(character())
  ds <- unique(stats::na.omit(.study_rows(x, "populations")$dataset))
  if (!length(ds)) ds <- tflspec::.subject_data()
  ad$data_id[vapply(ad$data_id, function(id) .adata_dataset(ad, id) %in% ds, NA)]
}

# The subject key of the study (study.yml `keys: id`, USUBJID by default
# and when `x` is NULL: tflspec's one helper)
.adata_subject_key <- function(x = NULL) tflspec::.subject_key(x$ard)

# Keeps the analysis data `ids` to the subjects of `subj`: those kept to no
# subjects nor analysis set yet (themselves or the data they are made from),
# and not said to keep every subject (`subjects_in: none`).
# `subj` moves above the first of them (`subjects_in` names a data above),
# unless what it is made from is below: then only those below it.  The ids
# kept are in attribute "kept".
.adata_keep_to <- function(x, output_id, subj, ids) {
  ad <- .adata_rows(x, output_id)
  k <- match(subj, ad$data_id)
  free <- vapply(ids, function(id) id %in% ad$data_id && id != subj &&
                   !subj %in% .adata_chain(ad, id) && !id %in% .adata_chain(ad, subj) &&
                   is.na(.adata_subjects_of(ad, id)) && is.na(.adata_pop(ad, id)) &&
                   !any(ad$subjects_in[match(.adata_chain(ad, id), ad$data_id)] %in% "none"), NA)
  ids <- ids[free]
  # one made from another kept here follows it
  ids <- ids[!vapply(ids, function(id) any(setdiff(.adata_chain(ad, id), id) %in% ids), NA)]
  if (length(ids) && !is.na(k)) {
    up <- setdiff(.adata_chain(ad, subj), subj)
    first <- min(match(ids, ad$data_id))
    if (length(up) && max(match(up, ad$data_id)) >= first) {
      ids <- ids[match(ids, ad$data_id) > k]
      first <- if (length(ids)) min(match(ids, ad$data_id)) else k
    }
    if (length(ids)) {
      ad$subjects_in[match(ids, ad$data_id)] <- subj
      if (k > first) {
        ord <- c(setdiff(seq_len(first - 1L), k), k, setdiff(first:nrow(ad), k))
        ad <- ad[ord, , drop = FALSE]
      }
      rownames(ad) <- NULL
      x <- .adata_set_rows(x, output_id, ad)
    }
  }
  attr(x, "kept") <- ids
  x
}

# The names tflplanner gives an analysis data, one rule:
# <dataset>_<population>[_<PARAMCD>] -- adsl_saf, adae_saf,
# adtte_saf_ttde.  The parameter only when the condition keeps one
# (PARAMCD == "TTDE"); no other condition is in the name (its label says
# it).  A name the user gave is never changed.
.adata_param_part <- function(where) {
  if (.is_blank(where)) return(character())
  m <- regmatches(where, regexec('\\bPARAMCD\\s*(==|%in%)\\s*"([^"]+)"', where))[[1L]]
  if (length(m)) gsub("[^a-z0-9]", "", tolower(m[3L])) else character()
}
.adata_default_name <- function(from, population_id = NA, where = NA) {
  rn <- function(v) gsub("[^a-z0-9_.]", "_", tolower(v))
  paste(c(rn(from), if (!.is_blank(population_id)) rn(population_id),
          .adata_param_part(where)), collapse = "_")
}

# A name for a data from what it is made from, its analysis set and its
# condition (the rule above): adsl_saf for ADSL of the analysis set SAF, or
# kept to an analysis set's condition, or to a flag set to "Y" (SAFFL ==
# "Y"); NA when they say no such thing
.adata_name_from <- function(root, where, populations = NULL, pop = NA) {
  if (.is_blank(root)) return(NA_character_)
  if (!.is_blank(pop)) return(.adata_default_name(root, pop, where))
  if (.is_blank(where)) return(NA_character_)
  w <- trimws(where)
  k <- if (!is.null(populations)) match(w, trimws(populations$where)) else NA
  suf <- if (!is.na(k)) populations$population_id[k] else {
    m <- regmatches(w, regexec('^([A-Za-z0-9_]+)FL\\s*(==|%in%)\\s*"Y"$', w))[[1L]]
    if (length(m)) m[2L] else NA_character_
  }
  if (is.na(suf)) NA_character_ else .adata_default_name(root, suf)
}

# A condition's terms: what `&` joins, outermost first (NULL when it does
# not read as R)
.cond_terms <- function(where) {
  where <- .where_text(where)
  if (.is_blank(where)) return(list())
  e <- tryCatch(str2lang(where), error = function(err) NULL)
  if (is.null(e)) return(NULL)
  out <- list()
  while (is.call(e) && identical(e[[1L]], as.name("&"))) {
    out <- c(list(e[[3L]]), out)
    e <- e[[2L]]
  }
  c(list(e), out)
}

# Terms put back as one condition (NA: none)
.cond_join <- function(tm) {
  if (!length(tm)) return(NA_character_)
  paste(vapply(tm, function(x) {
    d <- deparse1(x)
    if (is.call(x) && identical(x[[1L]], as.name("|"))) paste0("(", d, ")") else d
  }, ""), collapse = " & ")
}

# The analysis set `pop` taken out of a condition whose first rows are its
# condition as it is: list(pop, where = the rest).  Changed (another value,
# "!="), or not first: pop NA and the condition as it is.
.cond_take_pop <- function(where, populations, pop) {
  out <- list(pop = NA_character_, where = if (.is_blank(where)) NA_character_ else where)
  if (.is_blank(pop) || is.null(populations)) return(out)
  pt <- .cond_terms(populations$where[match(pop, populations$population_id)])
  wt <- .cond_terms(where)
  if (!length(pt) || is.null(wt) || length(wt) < length(pt)) return(out)
  k <- seq_along(pt)
  if (!identical(unname(vapply(wt[k], deparse1, "")), unname(vapply(pt, deparse1, "")))) {
    return(out)
  }
  list(pop = pop, where = .cond_join(wt[-k]))
}

# A condition with an analysis set's condition as its first rows (NA when
# either is not R, or the set has none)
.cond_put_pop <- function(where, pop_where) {
  pt <- .cond_terms(pop_where)
  wt <- .cond_terms(where)
  if (!length(pt) || is.null(wt)) return(NA_character_)
  .cond_join(c(pt, wt))
}

# Whether a condition's first rows are `lead`'s rows, as they are
.cond_leads <- function(where, lead) {
  pt <- .cond_terms(lead)
  wt <- .cond_terms(where)
  if (!length(pt) || is.null(wt) || length(wt) < length(pt)) return(FALSE)
  k <- seq_along(pt)
  identical(unname(vapply(wt[k], deparse1, "")), unname(vapply(pt, deparse1, "")))
}

# A condition without `lead`'s rows when it starts with them (the filter
# field shows the rest: the analysis set's condition is the Population
# field's, not written twice); else as it is
.cond_drop_lead <- function(where, lead) {
  if (!.cond_leads(where, lead)) return(if (.is_blank(where)) NA_character_ else where)
  .cond_join(.cond_terms(where)[-seq_along(.cond_terms(lead))])
}

# The whole condition: the analysis set's (`pop_where`) first, then the
# filter field's rows (the set's rows there once more are not repeated).
# A filter that is not R is put after it as it is.
.cond_with_pop <- function(rest, pop_where) {
  rest <- if (.is_blank(rest)) NA_character_ else rest
  if (.is_blank(pop_where)) return(rest)
  rest <- .cond_drop_lead(rest, pop_where)
  if (.is_blank(rest)) return(pop_where)
  w <- .cond_put_pop(rest, pop_where)
  if (is.na(w)) paste0(pop_where, " & (", rest, ")") else w
}

# The program's lines that make the analysis data `id` of a report: the
# datasets read, the analysis sets and the data it is made from, then it
# (NA: it cannot be written; no `id`: the report's last).  The report's
# own code generator (tflspec::tfl_ard_code()), as "Start from the
# generated code" uses it.
.adata_code_view <- function(x, output_id, id = NULL) {
  ad <- .adata_rows(x, output_id)
  if (!nrow(ad)) return(NA_character_)
  if (is.null(id) || .is_blank(id)) id <- ad$data_id[nrow(ad)]
  code <- .adata_body_code(x, output_id, id)
  k <- which(startsWith(code, paste0(id, " <- ")))
  if (!length(k)) return(NA_character_)
  paste(code[seq_len(k[1L])], collapse = "
")
}

# The body of the program of a report's analysis data read by one
# analysis of `id` (character(0): it cannot be written)
.adata_body_code <- function(x, output_id, id) {
  a <- x$ard
  a$analysis_data <- .adata_rows(x, output_id)
  if (!id %in% a$analysis_data$data_id) return(character())
  # the report's own id: the code shown starts with `report_id <- "<it>"`
  out <- if (.is_blank(output_id)) ".try" else as.character(output_id)
  a$analysis_data$output_id <- rep(out, nrow(a$analysis_data))
  a$analyses <- .normalize_ard_sheet(data.frame(
    output_id = out, analysis_id = "TRY", method = "cards::ard_summary",
    data = id, variables = .adata_subject_key(x), stringsAsFactors = FALSE), "analyses")
  tryCatch(tflspec::tfl_ard_code(structure(a, class = "tfl_ard_spec"), part = "body"),
           error = function(e) character())
}

# An analysis data already there that is this same data (made from the
# same, the same subjects, analysis set and condition, nothing else): its
# name, else NA
.adata_same_as <- function(ad, from, pop, subjects, where, but = NULL) {
  if (is.null(ad) || !nrow(ad) || .is_blank(from)) return(NA_character_)
  norm <- function(v) {
    if (.is_blank(v)) return(NA_character_)
    tm <- .cond_terms(v)
    if (is.null(tm)) trimws(v) else .cond_join(tm)
  }
  val <- function(v) if (.is_blank(v)) NA_character_ else as.character(v)
  subj <- .adata_subjects(ad)
  if (identical(val(subjects), "none")) subjects <- NA
  for (i in seq_len(nrow(ad))) {
    if (!is.null(but) && identical(ad$data_id[i], but)) next
    other <- c("add", "derive", "keep", "distinct", "code")
    if (any(vapply(intersect(other, names(ad)), function(cn) !.is_blank(ad[[cn]][i]), NA))) next
    if (identical(val(ad$from[i]), val(from)) &&
        identical(val(ad$population_id[i]), val(pop)) &&
        identical(subj[i], val(subjects)) &&
        identical(norm(ad$where[i]), norm(where))) {
      return(ad$data_id[i])
    }
  }
  NA_character_
}

# An analysis set's id for a population flag (SAFFL: SAF, PPROTFL: PPS;
# tflspec::.population_flags()), not one the study has (`taken`: the
# second of PPROTFL and PPSFL is PPS2)
.population_id_for <- function(flag, taken = character()) {
  pf <- tflspec::.population_flags()
  id <- if (flag %in% pf$flag) pf$set_id[[match(flag, pf$flag)]] else sub("FL$", "", flag)
  base <- id
  k <- 1L
  while (id %in% taken) {
    k <- k + 1L
    id <- paste0(base, k)
  }
  id
}

# the subjects data it is kept to: its own `subjects_in`, else the nearest
# above it (NA when none)
.adata_subjects_of <- function(ad, id) {
  for (d in rev(.adata_chain(ad, id))) {
    s <- .adata_subjects(ad)[match(d, ad$data_id)]
    if (!is.na(s)) return(s)
  }
  NA_character_
}

# the dataset it is first made from
.adata_dataset <- function(ad, id) {
  ch <- .adata_chain(ad, id)
  if (is.null(ch)) NA_character_ else ad$from[match(ch[1L], ad$data_id)]
}

# The analysis data a report reads (`data`, `denominator`), with the rows
# they are made from, in the sheet's order
.adata_of_report <- function(x, output_id) {
  .adata_rows(x, output_id)$data_id
}

# Where an analysis data is used: the analyses that read it or divide by it
# ("T1 / AE"), and the analysis data made from it
.adata_uses <- function(x, output_id, id) {
  a <- x$ard$analyses
  a <- a[!is.na(a$output_id) & a$output_id == output_id, , drop = FALSE]
  d <- a$data %||% rep(NA_character_, nrow(a))
  hit <- (!is.na(d) & d == id) |
    (!is.na(a$denominator) & a$denominator == id)
  ad <- .adata_rows(x, output_id)
  subj <- .adata_subjects(ad)
  list(analyses = paste(a$output_id[hit], a$analysis_id[hit], sep = " / "),
       data = ad$data_id[(!is.na(ad$from) & ad$from == id) |
                           (!is.na(subj) & subj == id) |
                           vapply(ad[["join"]] %||% rep(NA, nrow(ad)),
                                  function(v) id %in% .adata_join_data(v), NA)])
}

# A name for a new analysis data: the dataset (or data) and the value a
# condition keeps (`AVISIT == "Week 24"`: advs_week24), else the analysis
# set; lower case, and not a name the program gives anything (a dataset, a
# population, a dataset x analysis set's own: adae_saf)
# The names the program has already: the datasets, the analysis sets, the
# data a dataset x analysis set is read as (adae_saf), the analysis data
.adata_taken_names <- function(x, output_id) {
  rn <- function(v) gsub("[^a-z0-9_.]", "_", tolower(v))
  ds <- .study_rows(x, "datasets")$dataset
  pops <- .study_rows(x, "populations")$population_id
  auto <- unlist(lapply(pops, function(p) vapply(ds, function(d)
    .an_data_name(d, p, .study_rows(x, "populations")), "")))
  # (a report's second of a dataset: _sub2 ...)
  subs <- as.vector(outer(paste0(rn(ds), "_sub"), c("", 2:9), paste0))
  c(rn(ds), paste0("pop_", rn(pops)), auto, subs,
    .adata_rows(x, output_id)$data_id, "data", "population", "ard", "ards", "status")
}

# What is wrong with `id` as the name of report `output_id`'s analysis data
# (`old`: the one the form changes), said before the ARD definition is
# checked (its messages are English): a text to translate, with `%s` for
# the name, or NULL.  The rule is the definition's (tflspec's
# tfl_ard_spec(): a lower-case letter first, then lower-case letters,
# digits, _ or . -- a syntactic R name -- and not the name of another
# object of the program).
.adata_name_problem <- function(x, output_id, id, old = NULL) {
  if (is.null(id) || is.na(id) || !nzchar(id)) return("Give the analysis data a name.")
  if (!grepl("^[a-z][a-z0-9_.]*$", id)) {
    return("%s: a name starts with a lower-case letter and holds only lower-case letters, digits, _ and .")
  }
  if (make.names(id) != id) return("%s is a word R keeps for itself: give another name.")
  rn <- function(v) make.names(tolower(v))
  taken <- c(rn(.study_rows(x, "datasets")$dataset), paste0("pop_", rn(.study_rows(x, "populations")$population_id)),
             "data", "population", "ard", "ards", "status")
  if (id %in% taken) {
    return("%s is the name of another object of the ARD program (a dataset, pop_<population>, data, population, ard ...): give another name.")
  }
  if (!identical(id, old) && id %in% .adata_rows(x, output_id)$data_id) {
    return("%s: this report has an analysis data of that name already.")
  }
  NULL
}

.adata_suggest <- function(x, output_id, from, population_id = NA, where = NA) {
  base <- .adata_default_name(from, population_id, where)
  if (!grepl("^[a-z]", base)) base <- paste0("d_", base)
  taken <- .adata_taken_names(x, output_id)
  nm <- base
  k <- 1L
  while (nm %in% taken) {
    nm <- paste0(base, "_", k)
    k <- k + 1L
  }
  nm
}

#' Add, change or remove an analysis data of the ARD definition
#'
#' The analysis data are named data the analyses read (tflspec's sheet
#' `analysis_data`): made `from` a dataset or an analysis data above,
#' kept to a population's subjects and the records `where` keeps, with
#' columns of the population's data added (`add`), columns derived
#' (`derive`) and one row per set of values (`distinct`) -- or, when the
#' columns cannot say it, made by R of its own (`code`, the other columns
#' but `from` blank).  An analysis names one in `data` (instead of
#' `dataset` / `population_id`), or as its `denominator`.
#'
#' `set_analysis_data()` adds one, or replaces the one named `old` (a new
#' name is followed in the analyses and the analysis data made from it).
#' `remove_analysis_data()` takes one out, refused while it is used.
#'
#' @param x A `tflplanner`.
#' @param output_id The report.
#' @param data_id The name (lower case; also the object's name in the ARD
#'   program).
#' @param from A dataset, or an analysis data above.
#' @param population_id,subjects_in,where,add,derive,keep,distinct The
#'   other columns (`subjects_in`: an analysis data above whose subjects it
#'   keeps, instead of `population_id`, `"none"`: every subject; not given,
#'   records keep to those of `adsl_sub` when the report has it above;
#'   `add`, `keep`, `distinct`: several columns with `" | "` between them).
#' @param old The name of the one to replace; `NULL`: a new one.  Its
#'   other columns (`arrange`, `then`, `join`, `levels`) stay as they are.
#' @param code R that makes the data itself (its value is the data); with
#'   it the other columns but `from` stay blank.
#' @return The `tflplanner`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it writes the study's spec files)
#' s <- create_sample_study(run = FALSE)
#' # the subjects aged 50 or more: a new analysis data made from ADSL
#' x <- set_analysis_data(s$planner, "14.1.1", "adsl_old", from = "adsl", where = "AGE >= 50")
#' ard_rows(x, "analysis_data", "14.1.1")[, c("data_id", "from", "where")]
#' }
#' options(old)
#' @export
set_analysis_data <- function(x, output_id, data_id, from, population_id = NA,
                              where = NA, add = NA, derive = NA,
                              distinct = NA, old = NULL,
                              subjects_in = NA, keep = NA, code = NA) {
  if (.is_blank(output_id)) stop("An analysis data is a report's: give the report.", call. = FALSE)
  row <- .normalize_ard_sheet(data.frame(
    output_id = output_id, data_id = data_id, from = from,
    population_id = population_id, subjects_in = subjects_in, where = where,
    add = add, derive = derive, keep = keep, distinct = distinct,
    code = code, stringsAsFactors = FALSE), "analysis_data")
  if (!nrow(row) || is.na(row$data_id)) {
    stop("An analysis data needs its name.", call. = FALSE)
  }
  .ard_edit(x, output_id, function(x) .adata_put_row(x, output_id, row, old))
}
# ... the row `row` added to the report's, or put in the place of the one named `old`
.adata_put_row <- function(x, output_id, row, old) {
  ad <- .adata_rows(x, output_id)
  if (is.null(old)) {
    if (row$data_id %in% ad$data_id) {
      stop("There is an analysis data '", row$data_id, "' already.", call. = FALSE)
    }
    ad <- rbind(ad, row)
  } else {
    i <- match(old, ad$data_id)
    if (is.na(i)) stop("No analysis data '", old, "'.", call. = FALSE)
    if (!identical(old, row$data_id) && row$data_id %in% ad$data_id) {
      stop("There is an analysis data '", row$data_id, "' already.", call. = FALSE)
    }
    # (the columns this has no argument for -- arrange, then, join, levels --
    # stay as they are; R that makes the whole data has none of them)
    other <- setdiff(names(row), c("output_id", names(formals(set_analysis_data))))
    if (is.na(row$code)) row[other] <- ad[i, other]
    subj <- .adata_subjects(ad)
    ad[i, ] <- row
    # a new name: what used the old one (in this report) uses it
    if (!identical(old, row$data_id)) {
      a <- x$ard$analyses
      k <- !is.na(a$output_id) & a$output_id == output_id
      if (!is.null(a$data)) a$data[k & !is.na(a$data) & a$data == old] <- row$data_id
      a$denominator[k & !is.na(a$denominator) & a$denominator == old] <- row$data_id
      x <- .draft_rows(x, "analyses", a)
      ad$from[!is.na(ad$from) & ad$from == old] <- row$data_id
      ad$subjects_in[!is.na(ad$subjects_in) & ad$subjects_in == old] <- row$data_id
      # (a row that says nothing goes by the name adsl_sub: each other row
      # keeps the subjects it had)
      now <- .adata_subjects(ad)
      now[-i] <- ifelse(subj[-i] %in% old, row$data_id, subj[-i])
      ad <- .adata_put_subjects(ad, now)
      if (!is.null(ad[["join"]])) ad$join <- .adata_join_rename(ad$join, old, row$data_id)
    }
  }
  .adata_put_rows(x, output_id, ad)
}

#' @rdname set_analysis_data
#' @export
remove_analysis_data <- function(x, output_id, data_id) {
  ad <- .adata_rows(x, output_id)
  if (!data_id %in% ad$data_id) {
    stop("No analysis data '", data_id, "' in ", output_id, ".", call. = FALSE)
  }
  u <- .adata_uses(x, output_id, data_id)
  if (length(u$analyses) || length(u$data)) {
    stop("'", data_id, "' is used: ",
         paste(c(u$analyses, u$data), collapse = ", "), call. = FALSE)
  }
  .adata_set_rows(x, output_id, ad[ad$data_id != data_id, , drop = FALSE])
}

#' @rdname set_analysis_data
#' @param from_output The report whose analysis data are copied.
#' @param data_ids Which of them (`NULL`: all), with what they are made
#'   from and kept to, when those are analysis data as well.
#' @details `import_analysis_data()` copies a report's analysis data into
#'   another report, under the same names (a name the report has already
#'   gets `_1`, `_2` ...); attribute `copied` names the rows added.
#' @export
import_analysis_data <- function(x, from_output, output_id, data_ids = NULL) {
  src <- .adata_rows(x, from_output)
  if (is.null(data_ids)) data_ids <- src$data_id
  miss <- setdiff(data_ids, src$data_id)
  if (length(miss)) {
    stop("No analysis data ", paste(miss, collapse = ", "), " in ", from_output, ".",
         call. = FALSE)
  }
  # with what they are made from, kept to and join (those of the same report)
  want <- character()
  ids <- data_ids
  while (length(new <- setdiff(unique(unlist(lapply(ids, function(id) .adata_chain(src, id)))),
                               want))) {
    want <- c(want, new)
    at <- match(new, src$data_id)
    ids <- intersect(c(stats::na.omit(.adata_subjects(src)[at]), .adata_join_data(src[["join"]][at])), src$data_id)
  }
  rows <- src[src$data_id %in% want, , drop = FALSE]
  src_ids <- rows$data_id
  # the names: the same, unless the report's program has them
  taken <- .adata_names_in_use(x, output_id)
  new_id <- vapply(rows$data_id, function(id) {
    nm <- id
    k <- 1L
    while (nm %in% taken) {
      nm <- paste0(id, "_", k)
      k <- k + 1L
    }
    taken <<- c(taken, nm)
    nm
  }, "")
  ren <- function(v) ifelse(!is.na(v) & v %in% rows$data_id, new_id[match(v, rows$data_id)], v)
  rows$from <- ren(rows$from)
  rows$subjects_in <- ren(rows$subjects_in)
  subj <- unname(ren(.adata_subjects(src)[src$data_id %in% want]))
  if (!is.null(rows[["join"]])) rows$join <- .adata_join_rename(rows$join, rows$data_id, unname(new_id))
  rows$data_id <- unname(new_id)
  # (each row keeps the subjects it had there, also where it says nothing)
  rows$output_id <- output_id
  have <- .adata_rows(x, output_id)
  ad <- rbind(have, rows)
  x <- .adata_set_rows(x, output_id, .adata_put_subjects(ad, c(.adata_subjects(ad)[seq_len(nrow(have))], subj)))
  # (a copy copies: each row's condition as its source item holds it)
  x <- .copy_where_forms(x, from_output, output_id, src_ids, unname(new_id))
  attr(x, "copied") <- unname(new_id)
  x
}

#' @rdname set_analysis_data
#' @param output_id The report.
#' @param dataset The dataset its analyses read (`NA`: the analysis set's
#'   own).
#' @noRd
name_analysis_data <- function(x, output_id, dataset, population_id,
                               data_id) {
  .ard_edit(x, output_id, function(x) .name_adata_rows(x, output_id, dataset, population_id, data_id))
}
.name_adata_rows <- function(x, output_id, dataset, population_id, data_id) {
  a <- x$ard$analyses
  if (is.null(a$data)) a$data <- NA_character_
  same <- function(v, w) if (.is_blank(w)) .is_blank_v(v) else !.is_blank_v(v) & v == w
  pop_ds <- .study_rows(x, "populations")$dataset[match(population_id, .study_rows(x, "populations")$population_id)]
  ds_now <- if (.is_blank(dataset)) pop_ds else dataset
  # the report's analyses on it (not inside another: those take its data);
  # the analysis set's own dataset written out is the same data
  ds_of <- ifelse(.is_blank_v(a$dataset),
                  .study_rows(x, "populations")$dataset[match(a$population_id,
                                                  .study_rows(x, "populations")$population_id)],
                  a$dataset)
  par <- a$parent %||% rep(NA_character_, nrow(a))
  hit <- !is.na(a$output_id) & a$output_id == output_id & .is_blank_v(a$data) &
    .is_blank_v(par) & same(a$population_id, population_id) &
    (if (.is_blank(ds_now)) .is_blank_v(ds_of) else !is.na(ds_of) & ds_of == ds_now)
  if (!any(hit)) stop("No analysis of ", output_id, " reads that data.", call. = FALSE)
  # a condition every one of them has moves into the data
  w <- unique(a$where[hit])
  common <- if (length(w) == 1L && !is.na(w)) w else NA_character_
  x <- set_analysis_data(x, output_id, data_id, from = ds_now, population_id = population_id,
                         where = common)
  a$data[hit] <- data_id
  a$dataset[hit] <- NA
  a$population_id[hit] <- NA
  if (!is.na(common)) a$where[hit] <- NA
  .draft_rows(x, "analyses", a)
}

# The analysis data `id` as the ARD program makes it (tflspec writes the
# code), read from the study folder; NULL when it cannot be made
.adata_make <- function(x, path, output_id, id) .adata_run(x, path, output_id, id)[[1L]]

# ... several of them, by name: made by one run, and each by its own when one
# of them cannot be made
.adata_make_all <- function(x, path, output_id, ids) {
  got <- .adata_run(x, path, output_id, ids)
  if (length(ids) < 2L || all(vapply(got, is.data.frame, NA))) return(got)
  stats::setNames(lapply(ids, .adata_make, x = x, path = path, output_id = output_id), ids)
}
.adata_run <- function(x, path, output_id, ids) {
  none <- function(v) stats::setNames(rep(list(v), length(ids)), ids)
  a <- x$ard
  a$analysis_data <- .adata_rows(x, output_id)
  a$analysis_data$output_id <- rep(".try", nrow(a$analysis_data))
  a$analyses <- .normalize_ard_sheet(data.frame(
    output_id = ".try", analysis_id = paste0("TRY", seq_along(ids)), method = "cards::ard_summary",
    data = ids, variables = .adata_subject_key(x), stringsAsFactors = FALSE), "analyses")
  code <- tryCatch(tflspec::tfl_ard_code(structure(a, class = "tfl_ard_spec"),
                                         part = "body"),
                   error = function(e) NULL)
  if (is.null(code)) return(none(NULL))
  stop_at <- match("# ---- analyses ----", code)
  if (is.na(stop_at)) return(none(NULL))
  env <- new.env(parent = .ard_program_env())
  old <- setwd(path)
  on.exit(setwd(old), add = TRUE)
  tryCatch({
    # its warnings (a file not there yet ...) are not the app's: the
    # error, if any, is said with the preview
    suppressWarnings(eval(parse(text = code[seq_len(stop_at - 1L)]), envir = env))
    stats::setNames(lapply(ids, function(id) as.data.frame(env[[id]])), ids)
  }, error = function(e) none(structure(list(), error = conditionMessage(e))))
}

# Where an ARD program's lines run in the app: as under its setup, with
# cards', dplyr's and tflspec's functions (the setup attaches them), the
# app's own session left as it is.  `study`: the study's spec, when a program
# reads study$adam_meta (adam_codes() of the helpers looks `study` up in the
# environment they are made in, as a program finds it in the global one)
.ard_program_env <- function(study = NULL) {
  # the functions the programs call (set_levels() ...), then the packages'
  e <- .helpers_env(globalenv())
  if (inherits(study, "tfl_study_spec")) {
    e$study <- list(adam_meta = study$adam_meta, codelists = study$codelists,
                    adam_org = new.env(), adam = new.env())
  }
  for (pk in c("tflspec", "dplyr", "cards")) {
    ns <- asNamespace(pk)
    e <- list2env(mget(getNamespaceExports(ns), envir = ns, inherits = TRUE),
                  parent = e)
  }
  e
}

# The lines the program makes a data with, as R its `code` can start from:
# the lines that write it, its name last (the value of the code); NA when
# the program cannot be written yet
.adata_code_start <- function(x, output_id, id) {
  code <- .adata_body_code(x, output_id, id)
  mine <- code[startsWith(code, paste0(id, " <- "))]
  if (!length(mine)) return(NA_character_)
  paste(c(mine, id), collapse = "
")
}

# Its records and subjects, as words (`words`: records, one_row): one row a
# subject (a denominator can be one) is said
.adata_count_words <- function(d, words) {
  if (is.null(d)) return(NA_character_)
  if (!is.null(attr(d, "error"))) return(NA_character_)
  key <- .adata_subject_key()
  n <- if (key %in% names(d)) length(unique(d[[key]])) else nrow(d)
  if (nrow(d) > n) sprintf(words$records, nrow(d), n) else
    sprintf(words$one_row %||% words$subjects, n)
}

# The preview's columns: the subject, those the data's own columns name
# (its condition, added, derived, one row per), then the rest
.adata_preview_cols <- function(d, r, subj = .adata_subject_key()) {
  named <- unique(c(subj, .split_bar(r$add), .split_bar(r$distinct),
                    sub("\\s*=.*$", "", tflspec::.split_bar(r$derive)),
                    if (!.is_blank(r$where)) {
                      tryCatch(all.vars(str2lang(.where_text(r$where))), error = function(e) NULL)
                    }))
  front <- intersect(named, names(d))
  c(front, setdiff(names(d), front))
}

# What an analysis data is, in a line: "ADAE x SAF, TRTEMFL == "Y", +
# TRT01A, one row per USUBJID" (`words`: added, per)
.adata_words <- function(ad, id, words = list(added = "+ %s", per = "one row per %s")) {
  r <- ad[match(id, ad$data_id), , drop = FALSE]
  if (!nrow(r)) return("")
  r$subjects_in <- .adata_subjects(ad)[match(id, ad$data_id)]
  src <- paste(c(r$from, if (!is.na(r$population_id)) r$population_id,
                 if (!is.na(r$subjects_in %||% NA)) sprintf(words$subj %||% "%s's subjects", r$subjects_in)),
               collapse = " \u00d7 ")
  bar <- function(v) paste(.split_bar(v), collapse = ", ")
  paste(c(src, if (!is.na(r$where)) r$where,
          if (!is.na(r$add)) sprintf(words$added, bar(r$add)),
          if (!is.na(r$derive)) bar(r$derive),
          if (!is.na(r$distinct)) sprintf(words$per, bar(r$distinct))),
        collapse = ", ")
}

#' @rdname set_analysis_data
#' @noRd
copy_analysis_data <- function(x, output_id, data_id) {
  ad <- .adata_rows(x, output_id)
  i <- match(data_id, ad$data_id)
  if (is.na(i)) stop("No analysis data '", data_id, "' in ", output_id, ".", call. = FALSE)
  k <- 2L
  while (paste0(data_id, "_", k) %in% ad$data_id) k <- k + 1L
  new <- ad[i, , drop = FALSE]
  new$data_id <- paste0(data_id, "_", k)
  x <- .adata_set_rows(x, output_id, rbind(ad[seq_len(i), , drop = FALSE], new,
                                           ad[seq_len(nrow(ad)) > i, , drop = FALSE]))
  # (a copy copies: the condition as its source item holds it)
  x <- .copy_where_forms(x, output_id, output_id, data_id, new$data_id)
  attr(x, "copied") <- new$data_id
  x
}
