# The study's code lists as R functions (1-7-1-1, 1-7-1-2): which lists the
# study has and where each comes from, one list's values, a list changed or
# added, a changed one taken away again.  A study reads its copy of the
# series' lists (series.yml `codelists:`) under its own (spec/defaults.yml
# `codelists:`), a name whole, never code by code (tflspec
# R/series_codelists.R): a changed series list is therefore written whole
# into the study's defaults.yml, and taking it away gives the series' back.
# The series' copy is never written.  A define's lists (`adam_meta:`) are
# read only here.

#' The study's code lists
#'
#' The values, the order and the labels that hold for every report of the
#' study.  `study_codelists()` lists them, and says where each comes from;
#' `study_codelist()` gives one list's values in their order;
#' `set_study_codelist()` changes a list or adds one; `reset_study_codelist()`
#' takes the study's away, so that the series' list holds again.
#'
#' A changed list is written whole into the study's `spec/defaults.yml`
#' (`codelists:`); the study's copy of the series stays as it is.  A report
#' with a code list of its own keeps it.  A list read from a define is read
#' only: to change it, write its values as the study's list of the variable
#' (`set_study_codelist(x, "COMPLFL", study_codelist(x, "CL.NY"))`).
#' The edit is in the planner as it is open; [save_study()] writes it.
#'
#' A value or a list that a report picks by name
#' (`codelists: SEX: {list: SEX, codes: [F]}`) cannot be taken away: it
#' stops and names the reports.  The data is not read here: a value the
#' data has and the list has not stops the program of a report whose code
#' list it is (`{list: SEX}`), naming the variable and the value.
#'
#' @param x A `tflplanner`.
#' @param name The list's name: the variable's (`"SEX"`).
#' @param values A data frame, a row a value in the order to show them:
#'   `value` as the data has it, and `label`, what it is shown as (none or
#'   blank: the value itself).  With a column `order` (as [read_codelist()]
#'   gives), its numbers are the order.  The columns `colour`, `fill`,
#'   `shape` and `linetype` say how figures draw the value's group; without
#'   them the list's values keep the ones they have.
#' @return `study_codelists()`: a data frame, a row a list: `name`;
#'   `variables`, the variables it is for (`"ADSL.SEX"`; without the dataset
#'   when no define says it); `n`, how many values it has; `from`, where it
#'   comes from: `"series"` (as the series has it), `"changed"` (the
#'   series', written in the study), `"added"` (the study's own, no list of
#'   the series) or `"define"` (read only); `used_by`, the reports that name
#'   the list or take it by their variable's name (attribute `unknown` of the
#'   result: the reports whose program was not made yet, of which only those
#'   that say so in their definition are counted), and `own_list`, the reports with a list of their own for the
#'   variable (`" | "` between them; `NA`: none).
#'   `study_codelist()`: a data frame, a row a value in the list's order:
#'   `value`, `label`, and `in_series`, whether the series' list has the
#'   value (`NA`: the series has no such list).
#'   `set_study_codelist()` and `reset_study_codelist()`: the `tflplanner`.
#' @seealso [set_codelist()] for one report's own code list
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' s <- create_study("ABC-101", series = "tflspec_v1", title = "A phase 2 study")
#' p <- s$planner
#' study_codelists(p)
#' # men first, and shown as M / F, in every report
#' p <- set_study_codelist(p, "SEX", data.frame(value = c("M", "F"), label = c("M", "F")))
#' study_codelist(p, "SEX")
#' # the series' list again
#' p <- reset_study_codelist(p, "SEX")
#' }
#' options(old)
#' @export
study_codelists <- function(x) {
  sp <- .scl_spec(x)
  lists <- sp$study$codelists
  define <- .scl_define(sp)
  from <- ifelse(!names(lists) %in% names(.own_codelists(lists)), "series",
                 ifelse(names(lists) %in% names(.scl_series(sp)), "changed", "added"))
  uses <- .scl_uses(x)
  own <- .scl_own_lists(x)
  # (the reports that take a list by their variable's name, without naming it: SR1546)
  taken <- .study_codelists(x)
  taken <- taken[taken$open %in% TRUE, , drop = FALSE]
  # (and those whose program looked for it when it was made: a listing's columns)
  asked <- .scl_asked(x)
  vars <- sp$study$adam_meta$variables
  in_define <- function(k) paste(vars$dataset[k], vars$variable[k], sep = ".")
  bar <- function(v) if (length(v)) paste(unique(v), collapse = " | ") else NA_character_
  row <- function(name, variables, n, from, used_by = NA_character_, own_list = NA_character_) {
    data.frame(name = name, variables = variables, n = n, from = from, used_by = used_by,
               own_list = own_list, stringsAsFactors = FALSE)
  }
  rows <- lapply(seq_along(lists), function(i) {
    nm <- names(lists)[i]
    used <- uses[uses$list == nm, , drop = FALSE]
    # (the variable of its name, and those a report gives it)
    v <- lapply(unique(c(nm, stats::na.omit(used$variable))), function(k) {
      if (k %in% vars$variable) in_define(vars$variable %in% k) else k
    })
    has_own <- own$output_id[own$variable == nm]
    by_name <- if (from[i] != "series") setdiff(names(asked)[vapply(asked, function(a) nm %in% a, NA)], has_own)
    by <- c(used$output_id, taken$output_id[taken$variable == nm], by_name)
    row(nm, bar(unlist(v)), length(lists[[i]]), from[i], bar(intersect(c(names(asked), by), by)), bar(has_own))
  })
  rows <- c(rows, lapply(names(define), function(nm) {
    row(nm, bar(in_define(vars$codelist %in% nm)), length(define[[nm]]), "define")
  }))
  none <- row(character(), character(), integer(), character(), character(), character())
  # (`uses`: the reports that name a list, for the screen)
  structure(do.call(rbind, c(list(none), rows)), uses = uses,
            unknown = names(asked)[vapply(asked, function(a) is.null(a) || "*" %in% a, NA)])
}

# The study's lists each report's program looked for when it was last made, by
# report in the TOC's order (.program_lists(); NULL: not made yet)
.scl_asked <- function(p) {
  ids <- intersect(.toc_ids(p$spec$study$toc$outputs), names(p$spec$outputs))
  asked <- function() lapply(stats::setNames(nm = ids), function(id) .program_lists(p, id))
  if (is.null(p$spec$study$dir)) return(lapply(stats::setNames(nm = ids), function(id) NULL))
  .with_study_context(p$spec$study$dir, asked())
}

# The variables a define's list is of: `own`, those with a list of the study's own;
# `free`, those it can be written for as the study's
.scl_define_vars <- function(p, name) {
  v <- p$spec$study$adam_meta$variables
  v <- unique(v$variable[v$codelist %in% name])
  own <- v %in% names(.own_codelists(p$spec$study$codelists))
  list(own = v[own], free = v[!own])
}

# The variables the list `name` is of: its name, or those a report gives it
.scl_vars_of <- function(p, name) {
  uses <- .scl_uses(p)
  unique(c(name, stats::na.omit(uses$variable[uses$list == name])))
}

# The values the study's datasets have of the variables `vars` (a blank is none),
# sorted; `columns(<dataset>)`: a dataset's columns
.scl_data_values <- function(p, root, vars, columns) {
  d <- .study_rows(p, "datasets")
  v <- lapply(seq_len(nrow(d)), function(i) {
    at <- intersect(vars, columns(d$dataset[i]))
    if (!length(at)) return(NULL)
    x <- .dataset_made(root, p, d$dataset[i]) %||% read_data_head(.data_file(root, d$path[i]), n = Inf)
    unlist(lapply(at, function(k) as.character(sort(unique(x[[k]])))))
  })
  v <- unique(unlist(v))
  v[!is.na(v) & nzchar(trimws(v))]
}
# More values than these are not a code list's (subjects, free text)
.scl_most <- 200L

# The list `name` set to the screen's rows: value, label, and `was`, the value a
# row had (or has already, when the page was not told yet): a value written
# otherwise keeps its colours and shapes.  The rows the list has already: the
# planner as it is (a series' list does not become one the study changed)
.scl_set_rows <- function(p, name, x) {
  rows <- x[c("value", "label")]
  cl <- p$spec$study$codelists
  if (name %in% names(cl)) {
    have <- .study_codelist_shown(cl, name)
    said <- list(value = rows$value, label = ifelse(nzchar(trimws(rows$label)), rows$label, rows$value))
    if (identical(said, lapply(as.list(have[c("value", "label")]), as.character))) return(p)
    for (k in intersect(.sheet_optional("codelists"), names(have))) rows[[k]] <- have[[k]][match(ifelse(x$was %in% have$value, x$was, x$value), have$value)]
  }
  set_study_codelist(p, name, rows)
}

#' @rdname study_codelists
#' @export
study_codelist <- function(x, name) {
  sp <- .scl_spec(x)
  name <- .scl_name(name)
  cl <- sp$study$codelists[[name]] %||% .scl_define(sp)[[name]]
  if (is.null(cl)) .scl_stop_no_list(sp, name)
  codes <- .scl_codes(cl)
  series <- .scl_series(sp)[[name]]
  data.frame(value = codes, label = as.character(unname(cl)),
             in_series = if (is.null(series)) NA else codes %in% .scl_codes(series),
             stringsAsFactors = FALSE)
}

#' @rdname study_codelists
#' @export
set_study_codelist <- function(x, name, values) {
  name <- .scl_name(name)
  rows <- .scl_rows(values, name)
  sp <- .scl_spec(x)
  if (name %in% names(.scl_define(sp)) && !name %in% names(sp$study$codelists)) {
    v <- sp$study$adam_meta$variables
    v <- unique(v$variable[v$codelist %in% name])
    if (!name %in% v) {
      stop("The code list ", name, " is read from the define, read only here. Write its values as the ",
           "study's list of the variable: set_study_codelist(x, \"", v[1L], "\", ...).", call. = FALSE)
    }
  }
  if (name %in% names(sp$study$codelists)) {
    have <- .study_codelist_shown(sp$study$codelists, name)
    # (a figure's colours and shapes the rows do not say: as the list has them)
    rows <- .codelist_carry(rows, have, .sheet_optional("codelists"))
    rows <- rows[c("value", "label", .sheet_optional_used(rows, "codelists"))]
    # (the list as it is: nothing to write, a series' list stays the series')
    if (identical(have, rows)) return(x)
  }
  .scl_write(x, name, rows)
}

#' @rdname study_codelists
#' @export
reset_study_codelist <- function(x, name) {
  name <- .scl_name(name)
  sp <- .scl_spec(x)
  if (!name %in% names(sp$study$codelists)) {
    if (name %in% names(.scl_define(sp))) {
      stop("The code list ", name, " is read from the define, read only here.", call. = FALSE)
    }
    .scl_stop_no_list(sp, name)
  }
  if (!name %in% names(.own_codelists(sp$study$codelists))) return(x)
  .scl_write(x, name, NULL)
}

# The planner's spec, or the error: none, or one whose files do not read
.scl_spec <- function(x) {
  if (is.null(x$spec) || isTRUE(x$spec$unread)) {
    stop("The study has no definition to read code lists from yet.", call. = FALSE)
  }
  x$spec
}

.scl_name <- function(name) {
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(trimws(name))) {
    stop("`name` is the name of one code list (\"SEX\").", call. = FALSE)
  }
  trimws(name)
}

.scl_stop_no_list <- function(sp, name) {
  stop("The study has no code list ", name, ". It has ",
       paste(c(names(sp$study$codelists), names(.scl_define(sp))), collapse = ", "), ".", call. = FALSE)
}

# A list's codes (tflspec's form: the labels named by code, or the codes)
.scl_codes <- function(cl) as.character(names(cl) %||% unname(cl))

# The lists of the study's copy of its series, as tflspec reads them for a
# study with none of its own.  (two copies that differ: said when read)
.scl_series <- function(sp) .scl_with_series(list(), sp)

# The study's own lists `own` with the series' under them
.scl_with_series <- function(own, sp) {
  if (is.null(sp$study$dir)) return(own)
  suppressWarnings(.tflspec_fn(".study_codelists_with_series")(
    own, file.path(sp$study$dir, study_layout()[["spec"]])))
}

# The define's lists (`adam_meta:`) in the same form, by their name there
.scl_define <- function(sp) {
  cl <- sp$study$adam_meta$codelists
  if (!NROW(cl)) return(list())
  lapply(split(cl, factor(cl$codelist, levels = unique(cl$codelist))), function(d) {
    d <- d[order(suppressWarnings(as.numeric(d$order %||% seq_len(nrow(d))))), , drop = FALSE]
    lab <- as.character(d$decode %||% rep(NA_character_, nrow(d)))
    stats::setNames(ifelse(is.na(lab), as.character(d$value), lab), as.character(d$value))
  })
}

# `values` as the list's rows: value and label as text, in their order, and
# the display attributes they say
.scl_rows <- function(values, name) {
  if (!is.data.frame(values) || !"value" %in% names(values)) {
    stop("`values` is a data frame with the columns `value` and `label`, a row a value.", call. = FALSE)
  }
  if ("order" %in% names(values)) {
    values <- values[order(suppressWarnings(as.numeric(as.character(values$order)))), , drop = FALSE]
  }
  value <- as.character(values$value)
  label <- if (is.null(values$label)) value else as.character(values$label)
  none <- is.na(label) | !nzchar(trimws(label))
  label[none] <- value[none]
  if (!length(value)) {
    stop("The code list ", name, " has no value. reset_study_codelist() takes the study's list away.",
         call. = FALSE)
  }
  if (any(is.na(value) | !nzchar(trimws(value)))) {
    stop("The code list ", name, " has a row with no value.", call. = FALSE)
  }
  if (anyDuplicated(value)) {
    stop("The code list ", name, " has the value \"", value[anyDuplicated(value)],
         "\" twice: a list has each value once.", call. = FALSE)
  }
  out <- data.frame(value = value, label = label, stringsAsFactors = FALSE)
  for (k in intersect(.sheet_optional("codelists"), names(values))) {
    said <- trimws(as.character(values[[k]]))
    out[[k]] <- ifelse(nzchar(said), said, NA_character_)
  }
  out
}

# The planner with the study's list `name` set to `rows` (NULL: taken
# away): the text of spec/defaults.yml and the study's lists as tflspec reads
# them from it.  The save writes it.
.scl_write <- function(p, name, rows) {
  sp <- p$spec
  rel <- tflspec::.study_path("defaults")
  text <- .scl_text_set(as.character(sp$text[[rel]] %||% character()), name, rows,
                        .own_codelists(sp$study$codelists))
  was <- sp$study
  sp$study$codelists <- .scl_with_series(.scl_parse(text), sp)
  .scl_stop_in_use(was, sp, name)
  sp$text[[rel]] <- text
  sp$text <- sp$text[sort(names(sp$text), method = "radix")]
  p$spec <- sp
  p
}

# The lists of a defaults.yml's text (its lines), as tflspec reads them
.scl_parse <- function(text) {
  .defaults_block_read(text[.study_block_range(text, "codelists")])$codelists
}

# A list's lines under `codelists:`: a value a row
.scl_lines <- function(name, rows, indent = "  ") {
  shown <- .tflspec_fn(".cl_display_cells")
  c(paste0(indent, .ai_yaml_flow(name), ":"),
    vapply(seq_len(nrow(rows)), function(i) {
      paste0(indent, "  - ", .ai_yaml_flow(c(list(value = rows$value[i], label = rows$label[i]), shown(rows, i))))
    }, ""))
}

# defaults.yml's lines with the list `name` set to `rows` (NULL: gone), the
# other lists and the file's other blocks as they are written.  `own`: the
# study's lists now; a block in another form than a list a key (`codelists:
# {SEX: [...]}`) is written anew from them.
.scl_text_set <- function(lines, name, rows, own) {
  at <- .study_block_range(lines, "codelists")
  if (is.null(rows) && !length(setdiff(names(own), name))) {
    lines <- .set_study_block(lines, "codelists")
    # (nothing left: an empty map, as a new study's)
    return(if (any(grepl("^[^#[:space:]]", lines))) lines else c(lines[nzchar(trimws(lines))], "{}", ""))
  }
  if (!length(at)) return(.set_study_block(lines, "codelists", c("codelists:", .scl_lines(name, rows))))
  block <- .scl_block_set(lines[at], name, rows)
  as_rows <- function(cl) lapply(stats::setNames(names(cl), names(cl)), .study_codelist_shown, cl = cl)
  want <- as_rows(own)
  want[[name]] <- rows
  got <- if (!is.null(block)) tryCatch(as_rows(.scl_parse(block)), error = function(e) NULL)
  if (!identical(got, want)) {
    head <- lines[at][grepl("^#", lines[at])]
    block <- c(head, "codelists:", unlist(lapply(names(want), function(k) .scl_lines(k, want[[k]]))))
  }
  append(lines[-at], block, after = at[1L] - 1L)
}

# The `codelists:` block's lines with one list set, or NULL when the block
# has no line a list
.scl_block_set <- function(block, name, rows) {
  top <- grep("^codelists:", block)[1L]
  sub <- which(seq_along(block) > top & grepl("^ +[^ #-]", block))
  if (!length(sub)) return(NULL)
  indent <- sub("^( +).*$", "\\1", block[sub[1L]])
  keys <- which(seq_along(block) > top & grepl(paste0("^", indent, "[^ #-]"), block))
  key <- gsub("^['\"]|['\"]$", "", trimws(sub(":([[:space:]].*)?$", "", block[keys])))
  i <- match(name, key)
  last <- max(which(nzchar(trimws(block))))
  if (is.na(i)) return(append(block, .scl_lines(name, rows, indent), after = last))
  from <- keys[i]
  to <- if (i < length(keys)) keys[i + 1L] - 1L else last
  # (the comment lines just above the next list are that list's; this
  # list's own go with it)
  while (to > from && grepl("^ *(#|$)", block[to])) to <- to - 1L
  if (is.null(rows)) while (grepl("^ +#", block[from - 1L])) from <- from - 1L
  append(block[-(from:to)], if (!is.null(rows)) .scl_lines(name, rows, indent), after = from - 1L)
}

# Stops when a report names a value or a list the study would have no more
.scl_stop_in_use <- function(was, sp, name) {
  # (nothing taken away: no report is looked at, 0.6 s with 37 of them)
  codes <- function(study) .scl_codes(study$codelists[[name]])
  if (!is.null(sp$study$codelists[[name]]) && !length(setdiff(codes(was), codes(sp$study)))) return(invisible())
  bad <- function(study) {
    d <- tflspec::tfl_check_study_refs(study, sp$outputs)
    d <- d[d$list %in% name, c("output_id", "list", "code"), drop = FALSE]
    # (a report's codes of a list stand in one row)
    codes <- strsplit(d$code, " | ", fixed = TRUE)
    cbind(d[rep(seq_len(nrow(d)), lengths(codes)), c("output_id", "list")], code = as.character(unlist(codes)))
  }
  now <- bad(sp$study)
  if (!nrow(now)) return(invisible())
  old <- bad(was)
  key <- function(d) paste(d$output_id, d$list, d$code, sep = "\r")
  now <- now[!key(now) %in% key(old), , drop = FALSE]
  if (!nrow(now)) return(invisible())
  codes <- unique(now$code[!is.na(now$code)])
  stop(structure(class = c("scl_in_use", "error", "condition"), list(
    message = paste0(if (length(codes)) paste0("The value ", paste(codes, collapse = " | "), " of the code list ", name)
                     else paste0("The code list ", name),
                     " is used by ", paste(unique(now$output_id), collapse = ", "),
                     ": take it out of the report's `codelists:` first."),
    call = NULL, codes = codes, code = now$code, output_id = now$output_id)))
}

# The reports that name a list of the study's: `output_id`, `list` and the
# `variable` whose code list it is (NA: named as R text, `study$codelists$SEX`,
# elsewhere in the report, its template's own items read too)
.scl_uses <- function(p) {
  cl <- p$sheets$codelists
  cl <- cl[!is.na(cl$output_id) & !is.na(cl$list) & nzchar(trimws(cl$list)), , drop = FALSE]
  out <- data.frame(output_id = cl$output_id, list = vapply(cl$list, .cl_ref_name, "", USE.NAMES = FALSE),
                    variable = cl$variable, stringsAsFactors = FALSE)
  rx <- "study\\$codelists(\\$`?|\\[\\[[\"'])([A-Za-z0-9_.]+)"
  reports <- .rv_expanded(p)
  for (id in names(reports)) {
    said <- as.character(unlist(reports[[id]], use.names = FALSE))
    hit <- unique(unlist(regmatches(said, gregexpr(rx, said))))
    if (length(hit)) out <- rbind(out, data.frame(output_id = id, list = sub(rx, "\\2", hit), variable = NA_character_,
                                                  stringsAsFactors = FALSE))
  }
  unique(out)
}

# The variables a report has a code list of its own for (not one of the
# study's): `output_id`, `variable`
.scl_own_lists <- function(p) {
  cl <- p$sheets$codelists
  k <- !is.na(cl$output_id) & (is.na(cl$list) | !nzchar(trimws(cl$list)))
  unique(data.frame(output_id = cl$output_id[k], variable = cl$variable[k], stringsAsFactors = FALSE))
}
