# The study's own writers (tflplanner#1513, step 4): each changes the study's object and
# has it written by .spec_set_study_part() (R/page_spec.R).

# ---- the study's own values: study.yml's keys, options.yml's rounding ----------------

# `y` (a list, study.yml as read) with the value at `path` (c("settings",
# "treatment")) set; NULL or NA or blank takes the key away, and a map left
# with no key goes with it
.list_set_in <- function(y, path, value) {
  y <- y %||% list()
  blank <- is.null(value) || (length(value) == 1L && (is.na(value) || !nzchar(trimws(as.character(value)))))
  if (length(path) == 1L) {
    if (blank) y[[path]] <- NULL else y[[path]] <- if (is.character(value)) trimws(value) else value
    return(y)
  }
  inner <- .list_set_in(y[[path[1L]]], path[-1L], value)
  if (length(inner)) y[[path[1L]]] <- inner else y[[path[1L]]] <- NULL
  y
}

# One value of study.yml set in the object (the file's lines of it change, the
# rest of the file stays) -- a study token, the setup code, a setting: the
# planner, the view made again
.spec_set_study_value <- function(p, path, value) {
  .spec_study_edit(p, function(st) {
    st$study <- .list_set_in(st$study, path, value)
    st
  })
}

# ... several at once (`paths` and `values`, lists of the same length): one edit
.spec_set_study_values <- function(p, paths, values) {
  .spec_study_edit(p, function(st) {
    for (i in seq_along(paths)) st$study <- .list_set_in(st$study, paths[[i]], values[[i]])
    st
  })
}

# The study's rounding: options.yml's `rounding:` (tflspec's own setter), the
# file's other lines (tokens, options, comments) as they are; "sas" or "r"
.spec_set_rounding <- function(p, value) {
  v <- if (length(value) == 1L && !is.na(value) && nzchar(value)) as.character(value) else NA_character_
  if (!is.na(v) && !v %in% c("sas", "r")) {
    stop("The study's rounding is \"sas\" or \"r\" (spec/options.yml `rounding:`), not \"", v, "\".",
         call. = FALSE)
  }
  .spec_study_edit(p, function(st) tflspec::tfl_study_rounding(st, if (is.na(v)) NULL else v))
}

# ---- the study's sheets: datasets, populations, the study keys --------------------

# A study sheet (datasets, populations, study) with the rows `rows` put into the
# study's object, its data.yml / study.yml lines the lines of what changed
.study_sheet_put <- function(x, sheet, rows) {
  rows <- .normalize_ard_sheet(.drop_blank_rows(as.data.frame(rows, stringsAsFactors = FALSE)), sheet)
  if (!is.null(attr(x, "ard_draft"))) stop("The study's `", sheet, "` cannot change within a report's edit.", call. = FALSE)
  was <- x$ard[[sheet]]
  if (.same_ard_rows(was, rows)) return(x)
  .spec_study_edit(x, function(st) .study_put_sheet(st, sheet, rows, was))
}

# One study sheet's rows `now` as the study's object (`was`: the rows the object had):
# each entry (a dataset, a population) is the object's own where its row did not change,
# its row's changed cells put onto it where one did (what the sheet has no column for --
# a `where:` map, a key of its own, a comment's line -- stays), a new row is a new entry,
# a row gone is gone.  data.yml's `datasets:` and `populations:` (tflspec's own row
# conversion), study.yml's `keys:` (the ADaM levels' key is a setting).
.study_put_sheet <- function(st, sheet, now, was = NULL) {
  now <- .drop_blank_rows(as.data.frame(now, stringsAsFactors = FALSE))
  if (!is.null(was)) was <- .drop_blank_rows(as.data.frame(was, stringsAsFactors = FALSE))
  if (sheet %in% names(.study_entries)) {
    old <- st$data
    st$data[[sheet]] <- .study_entries_put(st$data[[sheet]], sheet, was, now)
    # (a condition that is R text is written by the rule of one condition: a map
    # where it was one, or is new and fits -- R/where_map.R)
    if (identical(sheet, "populations")) st$data <- .where_part_rule(st$data, old)
  } else if (sheet != "study") {
    stop("`", sheet, "` is not written from rows: write it in the study's data.yml.", call. = FALSE)
  } else {
    ok <- !is.na(now$key) & nzchar(now$key) & !is.na(now$value)
    v <- stats::setNames(as.list(now$value[ok]), now$key[ok])
    lv <- v[["adam_levels"]]
    v[["adam_levels"]] <- NULL
    y <- st$study %||% list()
    # (a key whose value did not change keeps the value the file has)
    for (k in names(v)) {
      w <- if (!is.null(was)) was$value[match(k, was$key)] else NA_character_
      if (!is.na(w) && identical(w, v[[k]]) && !is.null(y$keys[[k]])) v[[k]] <- y$keys[[k]]
    }
    y$keys <- if (length(v)) v
    st$study <- .list_set_in(y, c("settings", "adam_levels"), lv)
  }
  if (!length(st$data)) st$data <- list()
  st
}

# The lists of data.yml written from rows: the column that names a row, the key
# that names its entry, the cells that are R
.study_entries <- list(
  datasets = list(col = "dataset", key = "dataset"),
  populations = list(col = "population_id", key = "id", r = c("where", "derive")),
  records = list(col = "record_id", key = "id", r = "where"))

# The entries `old` of a list of data.yml for the rows `now`
# (`was`: the rows the entries made, as the sheet showed them): a row is matched to
# its entry by its id; one with another id and the same cells otherwise is a renamed
# entry; the order is `now`'s
.study_entries_put <- function(old, sheet, was, now) {
  if (!nrow(now)) return(NULL)
  e <- .study_entries[[sheet]]
  id_col <- e$col
  id_key <- e$key
  make <- function(r) {
    .tflspec_fn(".conv_rows")(r, function(...) NULL, NA, sheet, r_cols = as.character(e$r),
                              rename = stats::setNames(id_key, id_col))[[1L]]
  }
  old_ids <- vapply(old %||% list(), function(e) as.character(e[[id_key]] %||% NA_character_)[1L], "")
  was_ids <- if (!is.null(was)) as.character(was[[id_col]]) else character()
  used <- rep(FALSE, length(was_ids))
  from <- rep(NA_integer_, nrow(now))
  for (r in seq_len(nrow(now))) {
    k <- match(as.character(now[[id_col]][r]), was_ids)
    if (!is.na(k) && !used[k]) {
      from[r] <- k
      used[k] <- TRUE
    }
  }
  rest <- function(d, i) d[i, setdiff(names(d), id_col), drop = FALSE]
  for (r in which(is.na(from))) {
    cand <- which(!used & vapply(seq_along(was_ids), function(k) .same_ard_rows(rest(was, k), rest(now, r)), NA))
    if (length(cand)) {
      from[r] <- cand[1L]
      used[cand[1L]] <- TRUE
    }
  }
  lapply(seq_len(nrow(now)), function(r) {
    made <- make(now[r, , drop = FALSE])
    k <- from[r]
    e <- if (!is.na(k)) old[[match(was_ids[k], old_ids)]]
    if (is.null(e)) return(made)
    if (.same_ard_rows(was[k, , drop = FALSE], now[r, , drop = FALSE])) return(e)
    w <- was[k, , drop = FALSE]
    n <- now[r, , drop = FALSE]
    names(w)[names(w) == id_col] <- id_key
    names(n)[names(n) == id_col] <- id_key
    .cells_onto(e, w, n, made)
  })
}

# `obj` (a map) with what changed from `was` to `now` put onto it, key by key (a map
# in a map the same way); a key `now` has not is taken away, the other keys of `obj`
# stay as they are
.list_apply_diff <- function(obj, was, now) {
  if (!is.list(obj) || !is.list(was) || !is.list(now)) return(now)
  for (k in union(names(was), names(now))) {
    if (identical(was[[k]], now[[k]])) next
    if (is.list(was[[k]]) && is.list(now[[k]]) && is.list(obj[[k]]) && !is.null(names(now[[k]]))) {
      obj[[k]] <- .list_apply_diff(obj[[k]], was[[k]], now[[k]])
    } else if (is.null(now[[k]])) {
      obj[[k]] <- NULL
    } else {
      obj[k] <- list(now[[k]])
    }
  }
  obj
}
