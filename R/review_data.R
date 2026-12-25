# ============================================================================
#  The study review's rules against the data and the ARD run
# ----------------------------------------------------------------------------
#  tflspec::tfl_review_spec() reviews each report from its definition and
#  the catalogs.  These rules need what the study holds: the facts of its
#  data (tfl_data_facts()) and of each report's last ARD (tfl_ard_facts()):
#  A01 / A02 / A03 / A04 / A16 (the columns, conditions and flags), A05 (a
#  method against the column's class), C02 / C03 / C05 (the code lists
#  against the values), L02 (a listing against its data), T06 / T07 / T08
#  (a table against its ARD) and A17 (what the ARD run said).  Their rows
#  are tflspec's review rows (tflspec::.rv()), from this package's catalog
#  (inst/review/rules.csv) with tflspec's.  Moved from tflspec as they were.
# ============================================================================

# The rows of these rules for the definitions tfl_review_spec() is given
# (the table, ARD and listing definitions: objects or their sheets) and the
# facts; none without facts.  A definition that cannot be built has none
# (tfl_review_spec() says why); a rule that fails is one row naming it.
.review_data_rows <- function(spec = NULL, ard = NULL, listings = NULL, facts = NULL,
                             coded = list()) {
  if (is.null(facts)) return(list())
  out <- list()
  run <- function(rule, expr) {
    tryCatch(out <<- c(out, expr), error = function(e) {
      out[[length(out) + 1L]] <<- .rv("review", args = c(rule, conditionMessage(e)))
    })
  }
  sp <- if (inherits(spec, "tfl_table_spec")) spec else if (is.list(spec) && !is.data.frame(spec)) {
    tryCatch(suppressMessages(tflspec::.table_spec_problems(spec))$sp, error = function(e) NULL)
  }
  x <- if (is.list(ard) && !is.data.frame(ard)) {
    tryCatch(tflspec::.review_ard_sheets(ard), error = function(e) NULL)
  }
  lf <- if (!is.null(listings)) {
    tryCatch(if (inherits(listings, "tfl_listing_spec")) listings else
      tflspec::tfl_listing_spec(listings, check = FALSE), error = function(e) NULL)
  }
  if (!is.null(sp)) run("T", .rules_table_ard(sp, x, facts))
  if (!is.null(x)) {
    run("A01", .rules_data_ard(x, facts))
    run("A05", .rule_a05(x, facts))
    if (!is.null(sp)) run("C02", .rules_codelists(sp, x, facts))
  }
  if (!is.null(lf)) run("L02", .rule_l02(lf, x, facts, coded))
  run("A17", .rule_a17(facts))
  out
}

# tfl_review_spec() and these rules' rows as one review: a report whose ARD
# is there has T06 (what it really has) in place of T03 (D11)
.review_with_data <- function(r, rows, facts) {
  if (length(facts$ard)) {
    r <- r[!(r$rule %in% "T03" & r$output_id %in% names(facts$ard)), , drop = FALSE]
  }
  if (!length(rows)) return(r)
  rows <- do.call(rbind, rows)
  class(r) <- "data.frame"
  tflspec::.review_finish(rbind(r, rows[names(r)]))
}

# A row of the review (tflspec::.rv()) from this package's catalog and
# tflspec's
.rv <- function(...) tflspec::.rv(..., cat = .review_catalog())

# The report's table rows against its ARD (T06 / T07 / T08): the table
# reports .rules_table() of tflspec reviews, each whose ARD facts are there
.rules_table_ard <- function(sp, x, facts) {
  a_all <- if (!is.null(x)) tflspec::.review_flat(tflspec::.items_by_row(x)) else NULL
  out <- list()
  for (o in names(facts$ard)) {
    has_a <- !is.null(a_all) && any(a_all$output_id %in% o)
    if (!has_a && !any(sp$tables$output_id %in% o)) next
    out <- c(out, .ard_spec_vs_ard(sp, o, facts$ard[[o]]))
  }
  out
}

# The report's table against what its ARD holds (`f`: tfl_ard_facts()):
# the keys and variables (T07), the statistics (T06), the levels (T08).
# Its own rows: a default serves many reports, each reading part of it.
.ard_spec_vs_ard <- function(sp, o, f) {
  out <- list()
  p <- tflspec::.ard_read_problems(tflspec::.review_rows(sp$tables, o),
                          sp$cells[sp$cells$output_id %in% o, , drop = FALSE],
                          names(f$variables), names(f$groups), f$stats)
  for (i in seq_len(nrow(p))) {
    out[[length(out) + 1L]] <- .rv(if (p$check[i] == "statistics") "T06" else "T07",
                                   o, p$sheet[i], p$row[i], p$field[i],
                                   args = p$args[[i]], template = p$template[i])
  }
  vr <- sp$variables[sp$variables$output_id %in% o & !is.na(sp$variables$levels), ,
                     drop = FALSE]
  for (i in seq_len(nrow(vr))) {
    v <- vr$variable[i]
    have <- c(f$variables[[v]]$levels, f$groups[[v]])
    if (!length(have)) next
    bad <- setdiff(tflspec::.ard_spec_split(vr$levels[i]), have)
    if (length(bad)) {
      out[[length(out) + 1L]] <- .rv("T08", o, "variables", v, "levels",
                                     args = c(v, paste(bad, collapse = ", ")))
    }
  }
  out
}

.facts_cols <- function(facts, ds) {
  f <- facts$datasets[[toupper(tflspec::.na_or(ds, ""))]]
  if (is.null(f)) NULL else f$columns
}

# The facts of a condition (NULL when not counted)
.facts_condition <- function(facts, ds, pop, where) {
  cd <- facts$conditions
  if (is.null(cd) || !nrow(cd)) return(NULL)
  eq <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
  i <- which(eq(toupper(cd$dataset), toupper(ds)) & eq(cd$population_id, pop) &
               eq(cd$where, where))
  if (!length(i)) return(NULL)
  cd[i[1L], , drop = FALSE]
}

# A01 / A02 / A03 / A04 / A16: the columns, conditions and flags of the ARD
# definition against the data
.rules_data_ard <- function(x, facts) {
  out <- list()
  add <- function(r) out[[length(out) + 1L]] <<- r
  pops <- x$populations
  # a dataset's own `derive` (the data catalog), against the file's own
  # columns (the facts are of the file as it is, before the derive)
  for (i in seq_len(NROW(x$datasets))) {
    ds <- x$datasets$dataset[i]
    cols <- .facts_cols(facts, ds)
    for (v in intersect(tflspec::.derive_names(x$datasets$derive[i]), cols$name)) {
      add(.rv("A16", NA_character_, "datasets", ds, "derive", args = c(v, ds)))
    }
  }
  # the analysis sets
  for (i in seq_len(nrow(pops))) {
    p <- pops$population_id[i]
    cols <- .facts_cols(facts, pops$dataset[i])
    if (is.na(p) || is.null(cols)) next
    avail <- c(cols$name, tflspec::.derive_names(x$datasets$derive[
      toupper(x$datasets$dataset) %in% toupper(pops$dataset[i])]))
    miss <- .where_missing(pops$where[i], avail)
    if (length(miss)) {
      add(.rv("A02", NA_character_, "populations", p, "where",
              args = c(pops$where[i], pops$dataset[i],
                       paste("no column", paste(miss, collapse = ", ")))))
      next
    }
    f <- facts$populations[[p]]
    if (is.null(f)) next
    if (!is.na(f$error %||% NA) && !length(miss)) {
      add(.rv("A02", NA_character_, "populations", p, "where",
              args = c(pops$where[i], pops$dataset[i], f$error)))
    } else if (identical(as.integer(f$n_subjects), 0L)) {
      add(.rv("A03", NA_character_, "populations", p, "where",
              args = c(tflspec::.na_or(pops$where[i], "(none)"), pops$dataset[i], "subjects")))
    }
    fv <- f$flag_values
    if (!is.na(f$flag %||% NA) && length(fv)) {
      odd <- setdiff(fv[!is.na(fv)], c("Y", "N", ""))
      if (length(odd)) {
        add(.rv("A04", NA_character_, "populations", p, "where",
                args = c(f$flag, pops$dataset[i], paste(odd, collapse = ", "))))
      }
    }
    for (v in tflspec::.derive_names(pops$derive[i])) {
      if (v %in% cols$name) {
        add(.rv("A16", NA_character_, "populations", p, "derive",
                args = c(v, pops$dataset[i])))
      }
    }
  }
  # the analysis data: their columns, made on the way
  ad <- x$analysis_data
  for (i in seq_len(nrow(ad))) {
    if (!is.na(ad$code[i] %||% NA) || is.na(ad$data_id[i])) next
    o <- ad$output_id[i]
    ado <- tflspec::.adata_of(ad, o)
    ch <- tflspec::.adata_chain(ado, ad$data_id[i])
    if (is.null(ch)) next
    rows <- ado[match(ch, ado$data_id), , drop = FALSE]
    if (any(!is.na(rows$code %||% NA))) next
    # (the R each row runs after it, `then:`: the columns its mutate() makes
    # count; a step the review cannot read leaves the data out, 4-2-2-2)
    th <- lapply(rows[["then"]] %||% rep(NA_character_, nrow(rows)), tflspec::.then_made)
    if (any(vapply(th, function(z) z$unknown, NA))) next
    ds <- tflspec::.adata_dataset(ado, ad$data_id[i])
    cols <- .facts_cols(facts, ds)
    if (is.null(cols)) next
    pop <- tflspec::.adata_pop(ado, ad$data_id[i])
    above <- rows[-nrow(rows), , drop = FALSE]
    avail <- c(cols$name, tflspec::.derive_names(above$derive), tflspec::.join_names(above[["join"]]),
               unlist(lapply(above$add, .split_bar)),
               unlist(lapply(th[-length(th)], function(z) z$made)),
               tflspec::.derive_names(pops$derive[pops$population_id %in% pop]),
               tflspec::.derive_names(x$datasets$derive[toupper(x$datasets$dataset) %in% toupper(ds)]))
    # `add` brings columns of the population's data (ADSL), by the subject
    pds <- pops$dataset[match(pop, pops$population_id)]
    pcols <- if (length(pds) && !is.na(pds[1L])) .facts_cols(facts, pds[1L])
    # (and those its dataset is given when it is read, `datasets: derive:`)
    from_pop <- c(pcols$name, tflspec::.derive_names(pops$derive[pops$population_id %in% pop]),
                  tflspec::.derive_names(x$datasets$derive[toupper(x$datasets$dataset) %in% toupper(pds)]))
    # (what its join adds and its derive makes: after its condition)
    # (not the row's own `then:`: it runs after the row's keep, distinct and
    # arrange, so what it makes is for the rows below and the analyses)
    later <- c(tflspec::.join_names(ad[["join"]][i]), tflspec::.derive_names(ad$derive[i]))
    for (cn in c("add", "keep", "distinct")) {
      have <- if (cn == "add") {
        if (is.null(pcols)) next
        from_pop
      } else c(avail, later)
      for (v in setdiff(tflspec::.bar_names(ad[[cn]][i]), have)) {
        add(.rv("A01", o, "analysis_data", ad$data_id[i], cn,
                args = c(ad$data_id[i], v, ds)))
      }
    }
    # `arrange` runs last of the keys, and keep keeps its columns: its
    # columns are those after derive;
    # an element that is not X, -X or desc(X) is reported as it stands
    have_arr <- c(avail, later, tflspec::.split_bar(ad$add[i]))
    for (v in setdiff(tflspec::.levels_reads(ad[["levels"]][i] %||% NA), c(have_arr, pcols$name))) {
      add(.rv("A01", o, "analysis_data", ad$data_id[i], "levels",
              args = c(ad$data_id[i], v, ds)))
    }
    for (piece in tflspec::.split_bar(ad$arrange[i] %||% NA)) {
      v <- if (grepl(tflspec::.arrange_re, piece)) sub("^(-|desc[(])([^)]*)[)]?$", "\\2", piece) else piece
      if (!v %in% have_arr) {
        add(.rv("A01", o, "analysis_data", ad$data_id[i], "arrange",
                args = c(ad$data_id[i], v, ds)))
      }
    }
    miss <- .where_missing(ad$where[i], c(avail, unlist(lapply(ad$add[i], .split_bar))))
    if (length(miss)) {
      add(.rv("A02", o, "analysis_data", ad$data_id[i], "where",
              args = c(ad$where[i], ds, paste("no column", paste(miss, collapse = ", ")))))
    }
    for (v in tflspec::.derive_names(ad$derive[i])) {
      if (v %in% cols$name) {
        add(.rv("A16", o, "analysis_data", ad$data_id[i], "derive", args = c(v, ds)))
      }
    }
  }
  # the analyses
  a <- tflspec::.review_flat(tflspec::.items_by_row(x))
  seen <- character()
  for (i in seq_len(nrow(a))) {
    if (a$method[i] %in% "custom") next
    s <- tflspec::.review_source(x, a, i)
    if (is.null(s)) next
    cols <- .facts_cols(facts, s$dataset)
    if (is.null(cols)) next
    avail <- c(cols$name, s$extra)
    for (cn in c("by", "strata", "variables")) {
      for (v in setdiff(tflspec::.bar_names(a[[cn]][i] %||% NA), avail)) {
        add(.rv("A01", a$output_id[i], "analyses", a$analysis_id[i], cn,
                args = c(paste0(a$analysis_id[i], tflspec::.row_note(a, i, cn)), v, s$dataset)))
      }
    }
    miss <- .where_missing(a$where[i], avail)
    if (length(miss)) {
      add(.rv("A02", a$output_id[i], "analyses", a$analysis_id[i], "where",
              args = c(a$where[i], s$dataset,
                       paste0("no column ", paste(miss, collapse = ", "),
                              tflspec::.row_note(a, i, "where")))))
      next
    }
    f <- .facts_condition(facts, s$dataset, s$population_id, s$where)
    if (is.null(f) || is.na(s$where)) next
    key <- paste(a$output_id[i], s$dataset, s$population_id, s$where)
    if (key %in% seen) next
    seen <- c(seen, key)
    # a condition that fails on columns the data have (not on one made on
    # the way, which the facts cannot see)
    if (!is.na(f$error) && !length(.where_missing(s$where, cols$name))) {
      add(.rv("A02", a$output_id[i], "analyses", a$analysis_id[i],
              if (!is.na(a$where[i])) "where" else "data",
              args = c(s$where, s$dataset, paste0(f$error, tflspec::.row_note(a, i, "where")))))
    } else if (identical(as.integer(f$n_rows), 0L)) {
      add(.rv("A03", a$output_id[i], "analyses", a$analysis_id[i],
              if (!is.na(a$where[i])) "where" else "data",
              args = c(s$where, s$dataset, paste0("rows", tflspec::.row_note(a, i, "where")))))
    }
  }
  out
}

# the columns a condition names that are not in `avail` (none when it does
# not read as R: tfl_ard_spec() says that)
.where_missing <- function(where, avail) {
  if (is.null(where) || is.na(where)) return(character())
  e <- tryCatch(str2lang(where), error = function(e) NULL)
  if (is.null(e)) return(character())
  v <- all.vars(e)
  # T / F and the constants R has
  setdiff(v, c(avail, "T", "F", "pi", "LETTERS", "letters", "month.abb",
               "month.name"))
}

# A05: a continuous method on a character column; a categorical one on a
# numeric column of many values
.rule_a05 <- function(x, facts) {
  a <- tflspec::.review_flat(tflspec::.items_by_row(x))
  keys <- tflspec::tfl_ard_methods()
  out <- list()
  for (i in seq_len(nrow(a))) {
    kind <- tflspec::.method_kind(a$method[i], keys)
    if (is.na(kind) || !kind %in% c("continuous", "categorical")) next
    s <- tflspec::.review_source(x, a, i)
    if (is.null(s)) next
    cols <- .facts_cols(facts, s$dataset)
    if (is.null(cols)) next
    for (v in tflspec::.bar_names(a$variables[i])) {
      k <- match(v, cols$name)
      if (is.na(k)) next
      cls <- cols$class[k]
      odd <- (kind == "continuous" && cls %in% c("character", "factor")) ||
        # (under a condition -- one PARAMCD's AVAL -- the values are fewer
        # than the column's, how many is not known)
        (kind == "categorical" && cls == "numeric" && cols$n_distinct[k] > 20L && is.na(s$where))
      if (odd) {
        out[[length(out) + 1L]] <- .rv("A05", a$output_id[i], "analyses",
                                       a$analysis_id[i], "method",
                                       args = c(v, kind, paste0(a$analysis_id[i],
                                                                tflspec::.row_note(a, i, "variables")), cls))
      }
    }
  }
  out
}

# C02 / C03 / C05: the code lists against the values of the data the
# report's analyses read
.rules_codelists <- function(sp, x, facts) {
  cl <- sp$codelists
  if (!nrow(cl)) return(list())
  a_all <- tflspec::.review_flat(tflspec::.items_by_row(x))
  maxl <- facts$max_levels %||% 200L
  out <- list()
  add <- function(r) out[[length(out) + 1L]] <<- r
  for (o in unique(stats::na.omit(cl$output_id))) {
    a <- a_all[a_all$output_id %in% o & !a_all$method %in% "custom", , drop = FALSE]
    if (!nrow(a)) next
    for (v in unique(cl$variable[cl$output_id %in% o & !is.na(cl$variable)])) {
      users <- which(vapply(seq_len(nrow(a)), function(i)
        v %in% unlist(lapply(c(a$by[i], a$strata[i] %||% NA, a$variables[i]),
                             tflspec::.bar_names)), NA))
      if (!length(users)) next
      seen <- NULL
      capped <- FALSE
      for (i in users) {
        s <- tflspec::.review_source(x, a, i)
        if (is.null(s)) next
        vals <- .facts_values_for(facts, s, v)
        if (identical(vals, "capped")) {
          capped <- TRUE
          next
        }
        if (is.null(vals)) next
        seen <- union(seen, vals)
      }
      if (capped) {
        add(.rv("C05", o, "codelists", v, "value", args = c(v, maxl)))
        next
      }
      if (is.null(seen)) next
      rows <- cl[cl$output_id %in% o & cl$variable %in% v, , drop = FALSE]
      listed <- rows$value
      for (val in setdiff(listed, seen)) {
        add(.rv("C02", o, "codelists", paste(v, val, sep = " / "), "value",
                args = c(sQuote(val, FALSE), v, o)))
      }
      for (val in setdiff(seen[nzchar(seen)], listed)) {
        add(.rv("C03", o, "codelists", v, "value",
                args = c(sQuote(val, FALSE), v, o)))
      }
    }
  }
  out
}

# The values of `v` in the data an analysis reads (`s`: .review_source()):
# its condition's rows when counted, else its analysis set's subjects,
# else the whole dataset; "capped" when there are too many; NULL unknown
.facts_values_for <- function(facts, s, v) {
  # (a number's values are not kept, few or many: unknown)
  of <- .facts_cols(facts, s$dataset)
  if (!all(of$class[of$name %in% v] %in% c("character", "factor"))) return(NULL)
  pick <- function(vals) {
    if (!v %in% names(vals)) return(NULL)
    if (is.null(vals[[v]])) "capped" else vals[[v]]
  }
  f <- .facts_condition(facts, s$dataset, s$population_id, s$where)
  if (!is.null(f) && is.na(f$error) && !is.na(f$n_rows)) {
    r <- pick(f$values[[1L]])
    if (!is.null(r)) return(r)
  }
  if (is.na(s$where) && !is.na(s$population_id)) {
    p <- facts$populations[[s$population_id]]
    if (!is.null(p) && identical(toupper(p$dataset), s$dataset)) {
      r <- pick(p$values)
      if (!is.null(r)) return(r)
    }
  }
  if (!is.na(s$where) || !is.na(s$population_id)) return(NULL)
  cols <- .facts_cols(facts, s$dataset)
  k <- match(v, cols$name)
  if (is.na(k)) return(NULL)
  if (is.null(cols$values[[k]])) {
    return(if (cols$class[k] %in% c("character", "factor")) "capped" else NULL)
  }
  cols$values[[k]]
}

# The columns a listing's records have.  Of a dataset: the file's and those
# its `derive:` gives when it is read.  Of an analysis data (`data`): those
# of the dataset it is made from and what its rows and its analysis set
# make, add or join on the way.  NULL when they cannot be known: the
# dataset's facts are not there, or a data row on the way is code (`code`, a
# data step `then`).  $dataset: what the rows of the review name
.listing_columns <- function(x, facts, output_id, dataset, data) {
  given <- function(ds) tflspec::.derive_names(
    x$datasets$derive[toupper(x$datasets$dataset) %in% toupper(ds)])
  if (is.na(data)) {
    cols <- .facts_cols(facts, dataset)
    return(if (!is.null(cols)) list(dataset = dataset, names = c(cols$name, given(dataset))))
  }
  ad <- tflspec::.adata_of(x$analysis_data, output_id)
  ch <- tflspec::.adata_chain(ad, data)
  if (is.null(ch)) return(NULL)
  rows <- ad[match(ch, ad$data_id), , drop = FALSE]
  if (any(!is.na(rows$code %||% NA)) || any(!is.na(rows$then %||% NA))) return(NULL)
  ds <- tflspec::.adata_dataset(ad, data)
  cols <- .facts_cols(facts, ds)
  if (is.null(cols)) return(NULL)
  pop <- tflspec::.adata_pop(ad, data)
  list(dataset = ds, names = c(
    cols$name, given(ds),
    tflspec::.derive_names(x$populations$derive[x$populations$population_id %in% pop]),
    tflspec::.derive_names(rows$derive), tflspec::.join_names(rows[["join"]]),
    unlist(lapply(rows$add, .split_bar))))
}

# L02: a listing's dataset and columns against the data (A01's and A03's
# rules for its `where`).  A listing of an analysis data (a template's)
# against that data's columns.  `coded`: the reports whose own code makes
# columns the definition cannot show -- `step` (a step of its own code: the
# definition's columns are not checked), `rework` (its columns and sort are
# those the rework leaves)
.rule_l02 <- function(lf, x, facts, coded = list()) {
  l <- lf$listings
  cl <- lf$listing_cols
  known <- toupper(c(names(facts$datasets), x$datasets$dataset))
  out <- list()
  add <- function(r) out[[length(out) + 1L]] <<- r
  for (i in seq_len(nrow(l))) {
    o <- l$output_id[i]
    ds <- l$dataset[i]
    data <- (l$data %||% rep(NA_character_, nrow(l)))[i]
    if (is.na(o) || (is.na(ds) && is.na(data))) next
    if (is.na(data) && !toupper(ds) %in% known) {
      add(.rv("L02", o, "listings", "", "dataset", args = c(o, ds),
              template = tflspec::.review_templates[["listing_dataset"]]))
      next
    }
    if (o %in% coded$step) next
    have <- .listing_columns(x, facts, o, ds, data)
    if (is.null(have)) next
    if (!is.na(data)) ds <- have$dataset
    if (!o %in% coded$rework) {
      miss <- setdiff(sub("^-", "", tflspec::.split_bar(l$sort[i])), have$names)
      if (length(miss)) {
        add(.rv("L02", o, "listings", "", "sort",
                args = c(o, paste(miss, collapse = ", "), ds),
                template = tflspec::.review_templates[["listing_sort"]]))
      }
      mine <- which(cl$output_id %in% o)
      for (j in seq_along(mine)) {
        miss <- setdiff(tflspec::.bar_names(cl$vars[mine[j]]), have$names)
        if (length(miss)) {
          add(.rv("L02", o, "listing_cols", as.character(j), "vars",
                  args = c(j, o, paste(miss, collapse = ", "), ds),
                  template = tflspec::.review_templates[["listing_col"]]))
        }
      }
    }
    miss <- .where_missing(l$where[i], have$names)
    if (length(miss)) {
      add(.rv("A02", o, "listings", "", "where", area = "listing",
              args = c(l$where[i], ds, paste("no column", paste(miss, collapse = ", ")))))
      next
    }
    # (counted on the dataset itself: not an analysis data's rows)
    f <- if (is.na(data)) .facts_condition(facts, ds, NA_character_, l$where[i])
    if (!is.null(f) && !is.na(l$where[i])) {
      if (!is.na(f$error)) {
        # (an error on a column the derive makes: the facts cannot see it)
        if (!length(.where_missing(l$where[i], .facts_cols(facts, ds)$name))) {
          add(.rv("A02", o, "listings", "", "where", area = "listing",
                  args = c(l$where[i], ds, f$error)))
        }
      } else if (identical(as.integer(f$n_rows), 0L)) {
        add(.rv("A03", o, "listings", "", "where", area = "listing",
                args = c(l$where[i], ds, "rows")))
      }
    }
  }
  out
}

# A17: what the last ARD run of each report said went wrong
.rule_a17 <- function(facts) {
  out <- list()
  for (o in names(facts$ard)) {
    cd <- facts$ard[[o]]$conditions
    if (is.null(cd) || !nrow(cd)) next
    for (i in seq_len(nrow(cd))) {
      aid <- if ("analysis_id" %in% names(cd)) cd$analysis_id[i] else NA
      out[[length(out) + 1L]] <- .rv(
        "A17", o, "analyses", tflspec::.na_or(aid, ""), "",
        level = if (identical(cd$level[i], "error")) "error" else "check",
        args = sprintf("%s%s: %s", tflspec::.na_or(cd$variable[i], ""),
                       if (nzchar(tflspec::.na_or(cd$groups[i], ""))) paste0(" (", cd$groups[i], ")") else "",
                       cd$message[i]))
    }
  }
  out
}
