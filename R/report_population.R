# A report's analysis set: one value, the report list's `population`
# (outputs$population, a population_id).  The TOC fills it, the report list
# and step 1 change it; step 1's defaults read it.  The analysis data of the
# set's subjects (adsl_<set>) is made when a report's set is chosen, and a
# report whose set changes has its analyses moved to the new set's data.

# a report's analysis set (NA: none given).  A listing's is its data's: its
# row's `population_id` (what a save writes onto its `data: population`),
# else the report list's -- tflspec's rule for the sheets (the data's own
# set wins, else the report's: .data_population(), convert), so its
# program, step 1 and the TOC read one set (review S5)
report_population <- function(x, output_id) {
  v <- .listing_row_set(x, output_id)
  if (!is.na(v)) return(v)
  o <- x$outputs
  v <- if (is.null(o$population)) NA_character_ else
    o$population[match(output_id, o$output_id)]
  if (length(v) != 1L || .is_blank(v)) .set_without_data(x, output_id) else v
}
# The set of a report that has no data yet: the TOC line's, the one place it
# is in till the first data row takes it (NA: none; a template with an
# analysis of its own says its set itself)
.set_without_data <- function(x, output_id) {
  o <- if (length(output_id) == 1L && !is.na(output_id)) x$spec$outputs[[output_id]]
  if (is.null(o) || length(.o_data_items(o)) || !is.null(.tpl_of(x, output_id))) return(NA_character_)
  for (e in x$spec$study$toc$outputs) {
    if (identical(as.character(e$id), output_id) && !.is_blank(e$population)) return(as.character(e$population))
  }
  NA_character_
}
# a listing's row's own set (NA: none, or no listing row)
.listing_row_set <- function(x, output_id) {
  lr <- if (is.list(x[["lf"]])) x[["lf"]][["listings"]]
  if (length(output_id) != 1L || is.null(lr) || is.null(lr[["population_id"]])) return(NA_character_)
  v <- lr[["population_id"]][match(output_id, lr[["output_id"]])]
  if (length(v) != 1L || .is_blank(v)) NA_character_ else as.character(v)
}
# The listing sheets with a listing's set as report_population() reads it
# (its own, else the report's) on its row: what its program is written
# from, as tflspec writes the saved listing's (review S5: the planner's
# program and tflspec's, of one SPEC, keep the same subjects).  A row that
# reads one of the report's analysis data (`data`) has that data's set
# (.data_population()): left as it is
.lf_with_report_set <- function(x, output_id) {
  lf <- x[["lf"]]
  lr <- if (is.list(lf)) lf[["listings"]]
  pop <- report_population(x, output_id)
  if (is.null(lr) || is.na(pop)) return(lf)
  mine <- !is.na(lr[["output_id"]]) & lr[["output_id"]] == output_id
  if (!is.null(lr[["data"]])) mine <- mine & .is_blank_v(lr[["data"]])
  if (!any(mine)) return(lf)
  if (is.null(lr[["population_id"]])) lr[["population_id"]] <- rep(NA_character_, nrow(lr))
  lr[["population_id"]][mine] <- pop
  lf[["listings"]] <- lr
  lf
}

# The study's analysis sets: what every control that offers a report's set
# offers -- the report list's, step 1's, a figure's, the TOC's, the Create
# dialog's, a template's data card, an analysis data's Population (canon
# 11-15 (2): a set is registered in the study, spec/data.yml `populations:`,
# and a report picks one of them; a flag no set says is no choice).  The
# rows of the populations sheet (data.yml's `populations:` as the planner
# holds it, its edits not saved yet with them) whose id tflspec's
# .study_set_ids() takes as the study's, read from the study's data
# catalog with those rows in it.  attr "none" TRUE when the study registers
# no set (data.yml names none): a control offers none and says so
# (.study_sets_none_label()).  A study with no data catalog (no
# spec/data.yml; a planner with no YAML spec), or a tflspec without the
# helper, has sets that are not known: the sheet's rows, as before.
.study_set_rows <- function(p) {
  po <- p$ard$populations
  if (is.null(po) || !nrow(po)) {
    po <- data.frame(population_id = character(), dataset = character(), where = character(),
                     stringsAsFactors = FALSE)
  }
  po <- po[!.is_blank_v(po$population_id), , drop = FALSE]
  ids <- .study_set_ids_now(p, po$population_id)
  if (!is.null(ids)) po <- po[po$population_id %in% ids, , drop = FALSE]
  rownames(po) <- NULL
  attr(po, "none") <- !is.null(ids) && !length(ids)
  po
}
# tflspec's .study_set_ids() of the study's data catalog with the
# populations sheet's ids `sheet` as its `populations:` (what a save
# writes there); NULL when the sets are not known
.study_set_ids_now <- function(p, sheet) {
  f <- get0(".study_set_ids", envir = asNamespace("tflspec"), mode = "function", inherits = FALSE)
  sp <- p[["spec"]]
  data <- if (is.list(sp) && is.list(sp[["study"]])) sp[["study"]][["data"]]
  if (is.null(f) || !length(data)) return(NULL)
  data[["populations"]] <- lapply(unique(as.character(sheet)), function(id) list(id = id))
  f(data)
}
# the "none" item of a control of a report's set: `none` ("(not chosen)"),
# or, the study registering no set, that it has none to offer
.study_sets_none_label <- function(rows, t = identity, none = t("(not chosen)")) {
  if (isTRUE(attr(rows, "none"))) {
    t("(none: the study has no analysis set; register one in spec/data.yml populations)")
  } else none
}

# An analysis set's label: the populations sheet's `label`, else the company
# standards' (their populations sheet's note), else the label of its flag in `data` (SAFFL: "Safety
# Population Flag"), else its id
.pop_label <- function(x, pop, data = NULL) {
  po <- x$ard$populations
  k <- match(pop, po$population_id)
  if (is.na(k)) return(pop)
  # the sheet's own label first, then the company standards' note
  lab <- if (!is.null(po$label)) po$label[k] else NA_character_
  if (!.is_blank(lab)) return(lab)
  std <- tryCatch(company_standards()$populations, error = function(e) NULL)
  note <- if (!is.null(std$note)) std$note[match(pop, std$population_id)] else NA
  if (length(note) == 1L && !.is_blank(note)) return(note)
  fl <- .pop_flag(po$where[k])
  if (!is.na(fl) && !is.null(data) && fl %in% names(data)) {
    l <- attr(data[[fl]], "label")
    if (length(l) == 1L && !is.na(l) && nzchar(l)) return(l)
  }
  pop
}

# the flag an analysis set's condition is (SAFFL == "Y": SAFFL); NA if it
# is not one flag set to "Y"
.pop_flag <- function(where) {
  if (.is_blank(where)) return(NA_character_)
  m <- regmatches(where, regexec('^\\s*([A-Za-z.][A-Za-z0-9._]*)\\s*(==|%in%)\\s*"Y"\\s*$', where))[[1L]]
  if (length(m)) m[2L] else NA_character_
}

# The analysis data of an analysis set's subjects: the one there (made from
# its dataset, its set, nothing else), else adsl_<set> is added.  The planner
# with it; attr "data_id" its name, "added" TRUE when it was made.
.ensure_pop_adata <- function(x, output_id, pop) {
  po <- x$ard$populations
  k <- match(pop, po$population_id)
  if (is.na(k)) stop("No population '", pop, "'.", call. = FALSE)
  from <- po$dataset[k]
  if (.is_blank(from)) from <- tflspec::.subject_data()
  have <- .adata_same_as(.adata_rows(x, output_id), from, pop, NA, NA)
  if (!is.na(have)) {
    attr(x, "data_id") <- have
    attr(x, "added") <- FALSE
    return(x)
  }
  nm <- .adata_free_name(x, output_id, .adata_default_name(from, pop))
  x <- set_analysis_data(x, output_id, nm, from = from, population_id = pop)
  attr(x, "data_id") <- nm
  attr(x, "added") <- TRUE
  x
}

# The counterpart of analysis data `id` for analysis set `to` (its set
# `from`, or the data whose subjects it keeps, moved to `to`'s): the one
# there with that definition, else one made.  NA when it is not of that
# kind (made from another analysis data, written as R, of no set).  The
# planner with attr "data_id".
.adata_for_pop <- function(x, output_id, id, from_pop, to_pop) {
  ad <- .adata_rows(x, output_id)
  i <- match(id, ad$data_id)
  out <- function(x, v) {
    attr(x, "data_id") <- v
    x
  }
  if (is.na(i)) return(out(x, NA_character_))
  r <- ad[i, , drop = FALSE]
  if (!.is_blank(r$code) || r$from %in% ad$data_id) return(out(x, NA_character_))
  if (identical(r$population_id, from_pop) && .is_blank(r$subjects_in)) {
    pop <- to_pop
    subj <- NA_character_
  } else if (!.is_blank(r$subjects_in)) {
    x <- .adata_for_pop(x, output_id, r$subjects_in, from_pop, to_pop)
    subj <- attr(x, "data_id")
    if (is.na(subj)) return(out(x, NA_character_))
    pop <- NA_character_
  } else {
    return(out(x, NA_character_))
  }
  # the subjects' own data of a set: adsl_<set>, made as a set's is
  if (!is.na(pop) && .is_blank(r$where) && .is_blank(r$add) && .is_blank(r$derive) &&
      .is_blank(r$keep) && .is_blank(r$distinct)) {
    x <- .ensure_pop_adata(x, output_id, pop)
    return(out(x, attr(x, "data_id")))
  }
  ad <- .adata_rows(x, output_id)
  same <- vapply(seq_len(nrow(ad)), function(j) {
    identical(ad$from[j], r$from) && identical(.blank_na(ad$population_id[j]), .blank_na(pop)) &&
      identical(.blank_na(ad$subjects_in[j]), .blank_na(subj)) &&
      all(vapply(c("where", "add", "derive", "keep", "distinct"), function(cn)
        identical(.blank_na(ad[[cn]][j]), .blank_na(r[[cn]])), NA)) &&
      .is_blank(ad$code[j])
  }, NA)
  if (any(same)) return(out(x, ad$data_id[which(same)[1L]]))
  # its name with the set's part changed (adae_saf: adae_itt), else the set's added
  lo <- function(v) gsub("[^a-z0-9_.]", "_", tolower(v))
  base <- if (endsWith(id, paste0("_", lo(from_pop)))) {
    paste0(substr(id, 1L, nchar(id) - nchar(from_pop)), lo(to_pop))
  } else paste0(id, "_", lo(to_pop))
  nm <- .adata_free_name(x, output_id, base)
  x <- set_analysis_data(x, output_id, nm, from = r$from, population_id = pop, subjects_in = subj,
                         where = r$where, add = r$add, derive = r$derive, keep = r$keep,
                         distinct = r$distinct)
  out(x, nm)
}

# `base`, else base_1, base_2 ...: a name no data of the program has (the
# datasets, the sets' pop_<id>, the analysis data, and the names of the
# dataset x set data the analyses read)
.adata_free_name <- function(x, output_id, base) {
  taken <- .adata_names_in_use(x, output_id)
  nm <- base
  k <- 1L
  while (nm %in% taken) {
    nm <- paste0(base, "_", k)
    k <- k + 1L
  }
  nm
}

# The names a report's program has: the datasets, the sets' pop_<id>, the
# report's analysis data, and the names of the dataset x set data its
# analyses read
.adata_names_in_use <- function(x, output_id) {
  rn <- function(v) gsub("[^a-z0-9_.]", "_", tolower(v))
  a <- x$ard$analyses
  a <- a[!is.na(a$output_id) & a$output_id == output_id, , drop = FALSE]
  used <- if (nrow(a)) unique(vapply(seq_len(nrow(a)), function(i)
    .an_data_name(a$dataset[i], a$population_id[i], x$ard$populations), "")) else character()
  ds <- x$ard$datasets$dataset
  subs <- as.vector(outer(paste0(rn(ds), "_sub"), c("", 2:9), paste0))
  c(rn(ds), paste0("pop_", rn(x$ard$populations$population_id)), subs,
    used, .adata_rows(x, output_id)$data_id, "data", "population", "ard", "ards", "status")
}

# How many subjects of `d` have another `flag` than in the subjects' data
# `subj` (by `key`); NA when either has no such column
.flag_disagrees <- function(d, subj, flag, key = .adata_subject_key()) {
  if (is.null(d) || is.null(subj) || !all(c(flag, key) %in% names(d)) ||
      !all(c(flag, key) %in% names(subj))) return(NA_integer_)
  v <- unique(d[c(key, flag)])
  s <- subj[[flag]][match(v[[key]], subj[[key]])]
  norm <- function(x) ifelse(is.na(x), "", as.character(x))
  length(unique(v[[key]][norm(v[[flag]]) != norm(s)]))
}

# The words a TOC may use for an analysis set, by its flag
# (tflspec::.population_flags()'s `toc_words`)
.pop_words <- function() {
  pf <- tflspec::.population_flags()
  stats::setNames(pf$toc_words, pf$flag)
}

# A TOC's word for an analysis set ("Safety Population") as a population_id
# of the study: its id, its label (.pop_label()), a usual word for its flag;
# "Safety Population (SAF)" by the id in it.  NA when none.
.pop_match <- function(x, text, data = NULL) {
  if (.is_blank(text)) return(NA_character_)
  norm <- function(v) gsub("\\s+", " ", trimws(tolower(v)))
  w <- norm(text)
  po <- x$ard$populations
  ids <- po$population_id[!is.na(po$population_id)]
  if (!length(ids)) return(NA_character_)
  hit <- ids[norm(ids) == w]
  if (length(hit)) return(hit[1L])
  labs <- vapply(ids, function(id) norm(.pop_label(x, id, data)), "")
  hit <- ids[labs == w]
  if (length(hit)) return(hit[1L])
  flags <- vapply(po$where[match(ids, po$population_id)], .pop_flag, "")
  # "... Population", "... Analysis Set" said or not
  w2 <- sub(" (analysis )?(population|set)$", "", w)
  for (k in seq_along(ids)) {
    words <- .pop_words()[[flags[k]]] %||% character()
    if (!is.na(flags[k]) && any(c(w, w2) %in% words)) return(ids[k])
  }
  # an id in brackets or as a word ("Safety Population (SAF)")
  for (id in ids) {
    if (grepl(paste0("(^|[^a-z0-9])", norm(id), "($|[^a-z0-9])"), w)) return(id)
  }
  NA_character_
}

.blank_na <- function(v) if (.is_blank(v)) NA_character_ else as.character(v)

#' A report's analysis set
#'
#' The one value the report list, the TOC and step 1 share: `set_report_population()`
#' writes it on the report's own analysis data, as step 1's form does: the
#' data that carry the set it had take the new one (data of another set, a
#' denominator, keep theirs), and the analyses that read them, or name that
#' set themselves, follow.  A
#' report of no set gets it on its subjects' data -- of several, the one
#' `BIGN` counts; its other data of all subjects, and the analyses with
#' another set of their own, are named in attribute `left`.  A report with no analysis data yet has the set's made
#' (`adsl_<set>`, attribute `made`), and so has a report that is in no SPEC
#' file yet, whose analyses move to it.  The set is written where the report's data keeps it:
#' a listing's row (its `population_id`); in the study's YAML spec, a
#' figure's and a listing's data (`data: population`), a table's subjects
#' rows or its template's set argument (never `common:`), and the report's
#' TOC line with it.
#'
#' Taking the set off (`NA`) stops, with nothing changed, when it could not be
#' put back as it was -- more than one data or analysis of the report carry it, or the
#' report has data of another set too: change the set of each data instead --
#' and when the report's template needs a set.
#'
#' @param x A `tflplanner`.
#' @param output_id The report.
#' @param population A population_id of the study (`NA`: none).
#' @return The `tflplanner`, with attributes `made` (the analysis data
#'   added) and `left`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: the sample study and its data)
#' s <- create_sample_study(run = FALSE)
#' # the report moves from the safety set to the full analysis set
#' p <- set_report_population(s$planner, "14.1.1", "FAS")
#' p$outputs$population[p$outputs$output_id == "14.1.1"]
#' }
#' options(old)
#' @export
set_report_population <- function(x, output_id, population) {
  if (length(output_id) != 1L) stop("One report at a time.", call. = FALSE)
  .write_report_population(x, output_id, population)
}

# The one way a report's analysis set is written: the report list, step 1,
# the TOC taken in, the Add dialog and a template report's writes all come
# here (codex review 2026-11-26, 3B).  `output_id` the reports, `population`
# their sets, one each (recycled; NA none).  The set goes where the
# report's data keeps it:
# - the planner's own (no `output`): the report list's column, a listing's
#   rows (`population_id`: a save writes it onto the listing's data), the
#   set's analysis data made and the report's analyses moved to it
#   (.report_set_view(); attributes `made` and `left`, every report's);
# - a report the YAML spec has: its file's set as .o_set_population() puts
#   it (tflspec::tfl_set_report_set(): a figure's and a data map's on the
#   data, a table's on its subjects rows or its template's set argument,
#   never `common:`), its toc
#   line following it (.spec_set_toc_population()), and the view's rows
#   made again from the file (.spec_set_output()), so the save does not
#   take it back.  The planner's own reports the spec has are written after
#   one sync of the view's edits (the analyses moved); a report new to the
#   view reaches the spec by the save, from the column and rows set here.
#   (A report that shares its file with others: the save's, as before.)
# - a template report whose template takes the set as an argument of its
#   own (its argument of role population, .tpl_role_arg(): forest_hr,
#   t_hierarchy ...): that
#   argument too, the same value, so the two never disagree (.o_write_set();
#   review H5).
# `output`: one report's tfl_output written with its set (a template
# report's argument or step write, what it writes beside the set as it
# is); `population` NULL keeps the set it has (its argument made the
# same).  Its analyses are its template's: none moved, no data made.
.write_report_population <- function(x, output_id, population = NULL, output = NULL) {
  n <- length(output_id)
  if (!is.null(output) && n != 1L) stop("One report's file is written at a time.", call. = FALSE)
  if (!is.null(output) && is.null(x$spec)) stop("The planner has no YAML spec.", call. = FALSE)
  # (a template report whose template has no argument of role population
  # (.tpl_role_arg()) has no set: its file written as it is, no set put
  # anywhere)
  if (!is.null(output) && .o_tpl_no_set(output)) return(.spec_set_output(x, output_id, output))
  pops <- NULL
  if (!is.null(population)) {
    pops <- as.character(rep_len(population, n))
    pops[vapply(pops, .is_blank, NA)] <- NA_character_
  }
  # (a template report's set lives in its file only -- its template's
  # argument or its subjects rows -- and its view's data and analyses are
  # its template's, not its own: each one written through its file, as the
  # template card writes it.  Through the view, the template's expanded
  # data and analyses became the report's own on the save, #1203 G7)
  if (is.null(output) && !is.null(x$spec) && n) {
    for (k in which(is.na(pops))) if (length(pops)) .none_check(x, output_id[k])
    tpl <- vapply(output_id, function(id) !is.null(.tpl_of(x, id)), NA)
    if (any(tpl)) {
      for (k in which(tpl)) {
        x <- .write_report_population(x, output_id[k], if (!is.null(pops)) pops[k],
                                      output = x$spec$outputs[[output_id[k]]])
      }
      if (all(tpl)) {
        attr(x, "made") <- attr(x, "left") <- character()
        return(x)
      }
      return(.write_report_population(x, output_id[!tpl], if (!is.null(pops)) pops[!tpl]))
    }
  }
  if (is.null(output)) {
    if (is.null(pops)) pops <- rep(NA_character_, n)
    made <- left <- left_of <- character()
    # (a report with data of its own: the set is put on them, as the data
    # form does; its analyses read them, none moved, no data made)
    on_rows <- integer()
    for (k in which(!is.na(pops))) {
      y <- .report_set_on_rows(x, output_id[k], pops[k])
      if (is.null(y)) next
      left <- c(left, attr(y, "left"))
      left_of <- c(left_of, rep(output_id[k], length(attr(y, "left"))))
      attr(y, "left") <- NULL
      x <- y
      on_rows <- c(on_rows, k)
    }
    # (the analyses moved and the data made: in the reports' SPEC at once)
    x <- .ard_edit(x, function(x) {
      for (k in setdiff(seq_len(n), on_rows)) {
        x <- .report_set_view(x, output_id[k], pops[k])
        made <<- c(made, attr(x, "made"))
        left <<- c(left, attr(x, "left"))
      }
      x
    }, first = TRUE)
  }
  if (!is.null(x$spec)) {
    ids <- if (!is.null(output)) output_id else intersect(output_id, names(x$spec$outputs))
    if (is.null(output) && length(ids)) {
      # (the view's edits -- the analyses moved, the data made -- in the
      # spec first: the file is written from it)
      # (those reports' rows only: the TOC's line is written below)
      x <- .spec_sync(x, x$spec$meta, only = ids)
      attr(x, "changed") <- NULL
    }
    for (id in ids) {
      o <- output %||% x$spec$outputs[[id]]
      if (is.null(o)) next
      # (the planner's own report of rows, no template and no data map: its
      # rows are the view's, synced above -- the set's data made, its
      # analyses moved -- and tflspec's writer then gives every row that
      # carries a set the new one: one set a report, never the old set's
      # row beside the new one's, tflspec#997)
      if (!is.null(pops)) {
        o <- .o_write_set(o, pops[match(id, output_id)], x$spec$study)
      } else {
        # (the set kept: its argument made the same -- the set where the
        # data keeps it, else, an older file's, the argument's)
        now <- .o_population(o)
        if (is.na(now)) now <- .o_arg_population(o)
        # (a set kept that the study does not have -- a template's default
        # such as FAS, before the report's set is chosen in the builder
        # (2-4-1) -- is left as it is: the other arguments are still written)
        # (... and a set the template gives, none written in the report: its
        # default, left out of the file as any other; one the report had
        # written is kept, also when its field is emptied)
        was <- x$spec$outputs[[id]]
        if (.o_set_by_template(o) && (is.null(was) || .o_set_by_template(was))) now <- NA_character_
        if (!is.na(now)) o <- tryCatch(.o_write_set(o, now, x$spec$study), error = function(e) o)
      }
      if (is.null(output)) {
        w <- x$spec$where
        rel <- if (id %in% names(w)) w[[id]]
        # (a file several reports share is written by the save, as before;
        # its TOC line follows the set now all the same)
        if (!is.null(rel) && sum(unlist(w) == rel) > 1L) {
          x <- .spec_set_toc_population(x, id, .o_population(o, x$spec$study))
          next
        }
      }
      x <- .spec_set_output(.spec_set_toc_population(x, id, .o_population(o, x$spec$study)), id, o)
    }
  }
  if (is.null(output)) {
    attr(x, "made") <- unique(made)
    attr(x, "left") <- unique(left)
    # (by report: a TOC taken in names them)
    if (length(left_of)) attr(x, "left_of") <- paste0(left_of, ": ", left[seq_along(left_of)])
  }
  x
}

# One report's file with its set (NA: none) in every place it lives:
# where its data keeps it (.o_set_population()) and, when its template
# takes the set as an argument of its own (its argument of role
# population, .tpl_role_arg()), that argument -- the same value, or taken
# out with it.  The one rule .write_report_population() writes by (H5).
.o_write_set <- function(o, population, study = NULL) {
  o <- .o_set_population(o, population, study)
  if (!.o_takes_set_arg(o)) return(o)
  has <- length(population) && !is.na(population[1L]) && nzchar(population[1L])
  t <- o$template
  args <- .tpl_args_of(t)
  # (the argument of role population)
  a <- .o_set_arg(o)
  if (!has && is.null(args[[a]])) return(o)
  if (has && identical(as.character(unlist(args[[a]])), as.character(population[1L]))) return(o)
  if (has) args[a] <- list(as.character(population[1L])) else args[[a]] <- NULL
  # (a series template's directly under `template:`, a built-in's where
  # the file has it: .tpl_write_args())
  o$template <- .tpl_write_args(t, args)
  o
}

# Whether the set of a template report is its template's default: neither
# its argument nor a data row of its own says one
.o_set_by_template <- function(o) {
  .o_takes_set_arg(o) && is.null(.tpl_args_of(o$template)[[.o_set_arg(o)]]) &&
    !any(vapply(.dcard_own(o) %||% list(), function(r) .dcard_is_row(r) && !is.null(r$population), NA)) &&
    is.null(names(o$data))
}

# Whether a report's template takes its set as an argument of its own (its
# argument of role population, .tpl_role_arg(); FALSE for a report of no
# template, a figure designer's name, a template not found)
.o_takes_set_arg <- function(o) !is.null(.o_set_arg(o))

# The name of a report's template argument of role population
# (.tpl_role_arg(); NULL: none, no template, or a template not found)
.o_set_arg <- function(o) {
  t <- o$template
  if (!is.list(t) || is.null(t$name)) return(NULL)
  tryCatch(.tpl_role_arg(.tpl_params(as.character(t$name)[1L])), error = function(e) NULL)
}

# Whether a report is a template report whose template has no argument of
# role population (.tpl_role_arg()): it has no analysis set to write.
# FALSE for any other report, and for a template not found
.o_tpl_no_set <- function(o) {
  t <- o$template
  if (!is.list(t) || is.null(t$name)) return(FALSE)
  prm <- tryCatch(.tpl_params(as.character(t$name)[1L]), error = function(e) list())
  length(prm) > 0L && is.null(.tpl_role_arg(prm))
}

# The set a report's template argument says (NA: none, or no such argument)
.o_arg_population <- function(o) {
  if (!.o_takes_set_arg(o)) return(NA_character_)
  v <- as.character(unlist(.tpl_args_of(o$template)[[.o_set_arg(o)]] %||% NA_character_))[1L]
  if (is.na(v) || !nzchar(v)) NA_character_ else v
}

# A report of its own rows, its set put on them (NULL: not such a report):
# the rows that carry the set it has take the new one, a report of none has it
# put on its subjects' rows; what reads them follows.  Attribute `left`: a
# report's of none, its data of all subjects that take theirs from no row.
.report_set_on_rows <- function(x, output_id, population) {
  if (is.null(x$spec) || !population %in% x$ard$populations$population_id) return(NULL)
  x <- .spec_in_step(x)
  if (!.has_own_file(x, output_id)) return(NULL)
  was <- x$spec$outputs[[output_id]]
  # (a listing's data are in its file, not among the view's analysis data)
  if (!length(.o_data_sets(was))) return(NULL)
  old <- .o_population(was, x$spec$study)
  o <- .o_write_set(was, population, x$spec$study)
  if (!identical(.o_population(o, x$spec$study), population)) return(NULL)
  # (several of its data could be the report's subjects: the one its N is
  # counted from, BIGN's; the others keep no set, and are named)
  if (is.na(old)) o <- .set_on_one(was, o, output_id)
  # (an analysis of a dataset and the old set: the new one)
  if (!is.na(old)) {
    o <- .o_analyses_map(o, function(a) {
      for (k in intersect(c("population", "denominator"), names(a))) if (identical(a[[k]], old)) a[[k]] <- population
      a
    })
  }
  # (the key where the data form writes it)
  put <- function(rows) lapply(rows, function(a) {
    v <- a[["population"]]
    if (is.null(v)) return(a)
    a[["population"]] <- NULL
    .put_key(a, "population", v, c("id", "label", "from", "population"))
  })
  if (is.list(o$data) && is.null(names(o$data))) o$data <- put(o$data)
  if (is.list(o$ard$analysis_data)) o$ard$analysis_data <- put(o$ard$analysis_data)
  x <- .spec_set_report(x, output_id, o)
  d <- .adata_rows(x, output_id)
  all <- .is_blank_v(d$population_id) & .is_blank_v(d$subjects_in) & !d$from %in% d$data_id
  sets <- .o_analysis_sets(o, x$ard$populations$population_id)
  attr(x, "left") <- if (is.na(old)) c(d$data_id[all], unique(names(sets)[sets != population]))
  x
}

# A report's analyses, one inside another too, each as `f` gives it
.o_analyses_map <- function(o, f) {
  go <- function(items) lapply(items, function(a) {
    a <- f(a)
    if (length(a[["analyses"]])) a[["analyses"]] <- go(a[["analyses"]])
    a
  })
  if (length(o$ard$analyses)) o$ard$analyses <- go(o$ard$analyses)
  o
}
# The sets a report's analyses name themselves (`population:`, or a
# `denominator:` that is one of the study's sets, `ids`), named by analysis
.o_analysis_sets <- function(o, ids) {
  v <- character()
  .o_analyses_map(o, function(a) {
    s <- c(a[["population"]], if (any(a[["denominator"]] %in% ids)) a[["denominator"]])
    s <- as.character(unlist(s))
    v <<- c(v, stats::setNames(s, rep(as.character(a$id %||% ""), length(s))))
    a
  })
  v[!is.na(v)]
}

# A report's own data rows (`data:`, `ard: analysis_data:`), each as `f` gives it
.o_data_rows_map <- function(o, f) {
  if (is.list(o$data) && is.null(names(o$data))) o$data <- lapply(o$data, f)
  if (is.list(o$ard$analysis_data)) o$ard$analysis_data <- lapply(o$ard$analysis_data, f)
  o
}
.o_data_sets <- function(o) {
  v <- character()
  .o_data_rows_map(o, function(a) {
    v[as.character(a$id %||% "")] <<- as.character(a$population %||% NA)[1L]
    a
  })
  v
}

# `o`, the report `was` with a set put on its data: on the one BIGN reads
# alone when it went on several
.set_on_one <- function(was, o, id) {
  now <- .o_data_sets(o)
  got <- names(now)[!is.na(now) & is.na(.o_data_sets(was)[names(now)])]
  if (length(got) < 2L) return(o)
  one <- unlist(lapply(o$ard$analyses, function(a) if (identical(as.character(a$id), "BIGN")) as.character(a$data)))
  if (length(one) != 1L || !one %in% got) {
    .stop_said(paste0("Report %s has several data of all subjects (%s), and none is the one its N is counted from: ",
                      "put the set on the right one in the analysis data."), id, paste(got, collapse = ", "))
  }
  .o_data_rows_map(o, function(a) {
    if (as.character(a$id %||% "") %in% setdiff(got, one)) a$population <- NULL
    a
  })
}

# May report `id`'s set be taken off?  Not where "none" loses what the
# report says -- more than one of its data and analyses carry the set, and
# which would not be known at the way back; data of another set, left, would be read as the
# report's --, nor where its template needs one: a stop with the reason, the
# report as it was.
.none_check <- function(x, id) {
  x <- .spec_in_step(x)
  o <- x$spec$outputs[[id]]
  study <- x$spec$study
  old <- .o_population(o, study)
  # (none, or its template's default: nothing to take off)
  if (is.null(o) || is.na(old)) return(invisible())
  a <- .o_set_arg(o)
  if (!is.null(a)) {
    if (.o_set_by_template(o)) return(invisible())
    if (isTRUE(.tpl_params(as.character(o$template$name)[1L])[[a]]$required)) {
      .stop_said("The template of report %s needs an analysis set: it cannot be none. Choose another set.", id)
    }
    # (without one of its own: the template's default, if the study has it)
    d <- .o_population(.o_write_set(o, NA, study), study)
    if (!is.na(d) && !d %in% x$ard$populations$population_id) {
      .stop_said(paste0("With none, the template of report %s takes the analysis set %s, which the study does not have. ",
                        "Choose a set of the study."), id, d)
    }
    return(invisible())
  }
  v <- .o_data_sets(o)
  v <- v[!is.na(v)]
  an <- .o_analysis_sets(o, x$ard$populations$population_id)
  mine <- unique(c(names(v)[v == old], names(an)[an == old]))
  if (length(mine) > 1L) {
    .stop_said(paste0("Report %s has its analysis set in more than one place (%s). Taken off here, where it belongs ",
                      "would not be known when it is put back. Change the set of each in its analysis data or analysis."),
               id, paste(mine, collapse = ", "))
  }
  v <- v[v != old]
  if (!length(v)) return(invisible())
  .stop_said(paste0("Report %s has data of another analysis set too (%s): its set cannot be taken off here. ",
                    "Change the set of each in the analysis data."), id, paste0(names(v), ": ", v, collapse = ", "))
}

# A stop whose text the screen says in the app's language (.error_text())
.stop_said <- function(words, ...) {
  stop(structure(class = c("tflplanner_said", "error", "condition"),
                 list(message = sprintf(words, ...), call = NULL, words = words, args = list(...))))
}

# The planner's own part of .write_report_population() for one report:
# the report list's column, a listing's rows, the set's data made and the
# report's analyses moved (attributes `made`, `left`)
.report_set_view <- function(x, output_id, population) {
  o <- x$outputs
  i <- match(output_id, o$output_id)
  if (is.na(i)) stop("No report '", output_id, "'.", call. = FALSE)
  new <- if (.is_blank(population)) NA_character_ else population
  if (!is.na(new) && !new %in% x$ard$populations$population_id) {
    stop("No population '", new, "' in the study.", call. = FALSE)
  }
  old <- report_population(x, output_id)
  # (no data of its own and every analysis of one set: that is the set it has)
  if (is.na(old) && !NROW(.adata_rows(x, output_id))) {
    a <- .ard_rows_of(x$ard$analyses, output_id)
    v <- unique(a$population_id[.is_blank_v(a$parent)])
    if (length(v) == 1L && !.is_blank(v)) old <- v
  }
  if (is.null(o$population)) o$population <- rep(NA_character_, nrow(o))
  o$population[i] <- new
  x$outputs <- o
  # (a listing's row holds its set: the save writes it onto its data)
  lr <- x$lf$listings
  if (!is.null(lr) && "population_id" %in% names(lr)) {
    mine <- !is.na(lr$output_id) & lr$output_id == output_id
    if (any(mine)) {
      lr$population_id[mine] <- new
      x$lf$listings <- lr
    }
  }
  before <- .adata_rows(x, output_id)$data_id
  left <- character()
  if (!is.na(new)) {
    x <- .ensure_pop_adata(x, output_id, new)
    if (!is.na(old) && !identical(old, new)) {
      a <- x$ard$analyses
      mine <- which(!is.na(a$output_id) & a$output_id == output_id)
      moved <- list()
      move <- function(id) {
        if (.is_blank(id) || !id %in% .adata_rows(x, output_id)$data_id) return(id)
        if (!is.null(moved[[id]])) return(moved[[id]])
        x <<- .adata_for_pop(x, output_id, id, old, new)
        v <- attr(x, "data_id")
        if (is.na(v)) {
          if (!id %in% left) left <<- c(left, id)
          v <- id
        }
        moved[[id]] <<- v
        v
      }
      for (j in mine) {
        if (!is.null(a$data)) a$data[j] <- move(a$data[j])
        a$denominator[j] <- move(a$denominator[j])
        if (identical(a$population_id[j], old)) a$population_id[j] <- new
        if (identical(a$denominator[j], old)) a$denominator[j] <- new
      }
      x$ard$analyses <- a
    }
  }
  attr(x, "data_id") <- NULL
  attr(x, "added") <- NULL
  attr(x, "made") <- setdiff(.adata_rows(x, output_id)$data_id, before)
  attr(x, "left") <- left
  x
}
