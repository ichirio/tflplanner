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

.study_ard_sheets <- c("datasets", "populations", "study")

# The planner `before` with the study sheets `after` has changed (a grid's rows) put
# into the study's object, its data.yml / study.yml lines the lines of what changed;
# NULL when none of them changed.  The sheets of the result are the object's.
.study_sheets_put <- function(before, after) {
  sh <- intersect(.study_ard_sheets, names(after$ard))
  ch <- sh[!vapply(sh, function(s) .same_ard_rows(before$ard[[s]], after$ard[[s]]), NA)]
  if (!length(ch)) return(NULL)
  .spec_study_edit(before, function(st) {
    for (s in ch) st <- .study_put_sheet(st, s, after$ard[[s]])
    st
  })
}

# One study sheet's rows as the study's object: data.yml's `datasets:` and
# `populations:` (tflspec's own row conversion), study.yml's `keys:` (the ADaM
# levels' key is a setting)
.study_put_sheet <- function(st, sheet, rows) {
  rows <- .drop_blank_rows(as.data.frame(rows, stringsAsFactors = FALSE))
  conv <- .tflspec_fn(".conv_rows")
  none <- function(...) NULL
  if (identical(sheet, "datasets")) {
    st$data$datasets <- if (nrow(rows)) conv(rows, none, NA, "datasets")
  } else if (identical(sheet, "populations")) {
    st$data$populations <- if (nrow(rows)) {
      conv(rows, none, NA, "populations", r_cols = c("where", "derive"), rename = c(population_id = "id"))
    }
  } else {
    ok <- !is.na(rows$key) & nzchar(rows$key) & !is.na(rows$value)
    v <- stats::setNames(as.list(rows$value[ok]), rows$key[ok])
    lv <- v[["adam_levels"]]
    v[["adam_levels"]] <- NULL
    y <- st$study %||% list()
    y$keys <- if (length(v)) v
    st$study <- .list_set_in(y, c("settings", "adam_levels"), lv)
  }
  if (!length(st$data)) st$data <- list()
  st
}
