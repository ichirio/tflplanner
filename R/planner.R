# The planner: one study's definition as the app edits it.
#
#   sheets   every rtfreporter sheet as an all-character data frame, the
#            columns tflspec::tfl_table_spec() gives it plus `note`
#   study    the study sheet's keys, a named character vector
#   outputs  the report list: output_id, description, process_code (a
#            table's normalization and rework of its ARD, a listing's
#            rework of its data: code inside the definition), section
#            (the TOC's heading it is under; blank: from its ID),
#            population (its analysis set: the TOC's, step 1's),
#            datasets (the report's: the TOC's, and those a step of its
#            own code reads, "ADSL | ADAE")
#   setup    code every report program runs before its own data code

#' The table and report sheets
#'
#' The sheet names of each half of the view, in their order.
#'
#' @return `table_sheets()` and `report_sheets()` return a character vector.
#' @noRd
table_sheets <- function() {
  c("tables", "variables", "codelists", "cells", "digits", "layout", "columns",
    "style", "cell_styles", "col_header")
}

#' @rdname table_sheets
#' @noRd
report_sheets <- function() {
  c("report", "page", "header", "footer", "titles", "footnotes", "tokens")
}

#' @rdname table_sheets
#' @noRd
report_types <- function() c("table", "listing", "figure")

# tflplanner wrote `program = {output_id}.R` on every study's default report
# row (and the company standards' default) up to 0.0.2.9057.  That was its
# default, not a choice: read as blank, so the program's own file name
# names it ({PROGRAM}) and the report's ID is only rtfreporter's last resort
# (tflspec's program_fallback).  A report's own row, or another default,
# is a choice and is kept.
.old_program_default <- function(p) {
  r <- p$sheets$report
  if (is.null(r) || !nrow(r) || !"program" %in% names(r)) return(p)
  old <- is.na(r$output_id) & !is.na(r$program) &
    trimws(r$program) == "{output_id}.R"
  if (any(old)) {
    r$program[old] <- NA_character_
    p$sheets$report <- r
  }
  p
}

#' Read a code list into a report
#'
#' `read_codelist()` reads a code list -- one row a value of a variable:
#' `variable`, `value`, `label` (what it prints as), `order` (its place)
#' and `under` (a nested count's inner value: the value, as the data have
#' it, of the variable one level out it sits under, for
#' `complete_hierarchy()`) -- from an `.xlsx` (its first sheet) or a `.csv`
#' file.  `set_codelist()` puts it into a report's rows of the definition's
#' `codelists` sheet: a value the report has already for the same variable
#' is replaced, the others are kept (rows with no `under` column keep the
#' `under` the report's values have).  A code list is a report's (tflspec:
#' every row names its report); to use one in several reports, copy it
#' ([import_codelist()], `standard_codelists()`).  A report's list that is
#' one of the study's lists (`{list: SEX}` in its file; the sheet's `list`
#' cell) has the study's rows, which are read only: `set_codelist()` stops
#' on rows of such a variable.
#'
#' @param path An `.xlsx` or `.csv` file.
#' @param x A `tflplanner`.
#' @param output_id The report.
#' @param rows A data frame with `variable` and `value` (`label`, `order`
#'   and `under` optional): what `read_codelist()` returns.
#' @return `read_codelist()`: a data frame; `set_codelist()`: the
#'   `tflplanner`.
#' @examples
#' f <- tempfile(fileext = ".csv")
#' writeLines(c("variable,value,label",
#'              "SEX,F,Female",
#'              "SEX,M,Male"), f)
#' cl <- read_codelist(f)
#' cl
#' # put it into a report
#' x <- add_output(new_planner(), "T-14-1-1", type = "table")
#' x <- set_codelist(x, "T-14-1-1", cl)
#' @export
read_codelist <- function(path) {
  ext <- tolower(tools::file_ext(path))
  d <- switch(ext,
    xlsx = as.data.frame(readxl::read_excel(path, col_types = "text")),
    csv = utils::read.csv(path, colClasses = "character",
                          fileEncoding = "UTF-8-BOM", check.names = FALSE),
    stop("A code list is an .xlsx or a .csv file.", call. = FALSE))
  names(d) <- tolower(trimws(names(d)))
  miss <- setdiff(c("variable", "value"), names(d))
  if (length(miss)) {
    stop("The code list has no column ", paste(sQuote(miss), collapse = ", "),
         ": it needs variable and value (label, order and under are optional).",
         call. = FALSE)
  }
  for (k in .codelist_cols) if (!k %in% names(d)) d[[k]] <- NA_character_
  d <- d[.codelist_cols]
  d[] <- lapply(d, function(v) {
    v <- trimws(as.character(v))
    v[!is.na(v) & !nzchar(v)] <- NA_character_
    v
  })
  d <- d[!is.na(d$variable) & !is.na(d$value), , drop = FALSE]
  rownames(d) <- NULL
  d
}

#' @rdname read_codelist
#' @export
set_codelist <- function(x, output_id, rows) {
  if (length(output_id) != 1L || is.na(output_id) ||
      !output_id %in% output_ids(x)) {
    stop("A code list is a report's: give one of the study's reports, not ",
         sQuote(paste(output_id, collapse = ", ")), ".", call. = FALSE)
  }
  rows <- as.data.frame(rows, stringsAsFactors = FALSE)
  has_under <- "under" %in% names(rows)
  for (k in .codelist_cols) if (!k %in% names(rows)) rows[[k]] <- NA_character_
  rows <- rows[.codelist_cols]
  rows[] <- lapply(rows, as.character)
  old <- sheet_rows(x, "codelists", output_id)
  # (a variable whose list is one of the study's -- its `list` cell -- has
  # the study's rows, read only: R/codelist_refs.R)
  refs <- intersect(.cl_ref_vars(old), rows$variable)
  if (length(refs)) {
    stop("The code list of ", paste(refs, collapse = ", "), " in ", output_id,
         " is one of the study's lists (its `list` cell): its rows are the study's, read only. ",
         "Change the study's list (spec/defaults.yml `codelists:`), or the report's file.",
         call. = FALSE)
  }
  key <- function(d) paste(d$variable, d$value, sep = "\r")
  # rows that do not say `under` (a file of variable, value, label and
  # order): each value's `under` as the report has it
  if (!has_under) rows$under <- old$under[match(key(rows), key(old))]
  old <- old[!key(old) %in% key(rows), , drop = FALSE]
  old$output_id <- NULL
  # (a column of the sheet besides these -- the note -- as it was)
  for (k in setdiff(names(old), names(rows))) {
    rows[[k]] <- rep(NA_character_, nrow(rows))
  }
  set_sheet_rows(x, "codelists", output_id, rbind(old, rows[names(old)]))
}

# a code list's columns (the codelists sheet's, without its report and note)
.codelist_cols <- c("variable", "value", "label", "order", "under")

.study_keys <- list(table = "rounding",
                    report = c("output_path", "program_dir"))

# The study's settings no workbook sheet holds: written into study.yml's
# `settings:` by the app itself (.spec_bridge()) -- `treatment`, the
# treatment variable the planner suggests (grey) for a template's by / group
# (settings.treatment; a report writes its own by),
# `sd_missing`, what a Mean (SD) cell prints for a group with no SD
# (settings.sd_missing), and the ADaM levels (#742): `adam_levels`, the
# source whose levels study$adam gets (define_xml or define_spec; not set:
# none), `adam_levels_file`, the file it was read from, and
# `adam_levels_applied`, when (R/adam_levels.R)
.study_own_settings <- c("treatment", "sd_missing", "adam_levels",
                         "adam_levels_file", "adam_levels_applied")

# Of those, the ones only the app reads (tflspec's study keys have
# adam_levels alone): left out of what tflspec reviews
.study_app_only_settings <- setdiff(.study_own_settings, "adam_levels")

# Of those, the ones for which "" is a value (sd_missing: "" prints the
# mean alone); for the others blank is not set.  NA is not set for all.
.study_settings_blank_ok <- "sd_missing"

# A study key's value (NA: not set; a planner kept before the key was one)
.study_setting <- function(p, key) {
  v <- if (key %in% names(p$study)) unname(p$study[[key]]) else NA_character_
  if (length(v) == 1L && !is.na(v) && nzchar(v)) v else NA_character_
}

.planner_sheet <- "_tflplanner"

# The columns a sheet has, straight from rtfreporter, plus the free `note`.
sheet_columns <- function(sheet) {
  .sheet_columns_all()[[sheet]]
}

# Every sheet's columns, made once a session (the tflspec loaded does not
# change): tfl_table_spec() builds every sheet each call, and a study read
# from its state asks for them sheet by sheet (most of open_study()'s time)
.sheet_cols_cache <- new.env(parent = emptyenv())
.sheet_columns_all <- function() {
  if (is.null(.sheet_cols_cache$cols)) {
    sp <- tflspec::tfl_table_spec()
    .sheet_cols_cache$cols <- lapply(sp, function(d) c(names(d), "note"))
  }
  .sheet_cols_cache$cols
}

.empty_sheet <- function(sheet) {
  cols <- sheet_columns(sheet)
  as.data.frame(stats::setNames(
    replicate(length(cols), character(), simplify = FALSE), cols),
    stringsAsFactors = FALSE)
}

# Any frame to the sheet's shape: every column text, blanks NA, the
# sheet's columns in its order, wholly blank rows dropped.
.normalize_sheet <- function(d, sheet) {
  cols <- sheet_columns(sheet)
  if (is.null(d)) return(.empty_sheet(sheet))
  d <- as.data.frame(d, stringsAsFactors = FALSE, check.names = FALSE)
  .check_retired_columns(d, sheet)
  out <- lapply(cols, function(cn) {
    v <- if (cn %in% names(d)) as.character(d[[cn]]) else
      rep(NA_character_, nrow(d))
    v <- trimws(v)
    v[!is.na(v) & !nzchar(v)] <- NA_character_
    v
  })
  out <- as.data.frame(stats::setNames(out, cols), stringsAsFactors = FALSE)
  keep <- rowSums(!is.na(out)) > 0L
  out <- out[keep, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Saved code that calls a name the table engine no longer has, rewritten as
# it is read (study workbooks, the app's state, the company standards):
# rtfreporter 0.8.0.9087 took the engine over from tflspec, with no alias
# for the former names.
.renamed_calls <- function(code) {
  code <- gsub("tflspec::tfl_ard_normalize(", "rtfreporter::normalize_ard(",
               code, fixed = TRUE)
  gsub("\\btfl_ard_normalize\\(", "normalize_ard(", code, perl = TRUE)
}

# Sheet columns a study saved before the plan verbs were redesigned
# (tflspec 0.0.23.9001, rtfreporter#498) may still have.  They are not read
# under their old names; the shape above would drop them, and their values
# with them, so a sheet that has one is refused instead, saying what to
# write.
.retired_sheet_columns <- list(
  layout = c(stub_into = "stub_name", group_show = "group_keep",
             colpages_carry = "colpages_keep",
             pages_by = "group_page = TRUE with group_col"))

.check_retired_columns <- function(d, sheet) {
  map <- .retired_sheet_columns[[sheet]]
  old <- intersect(names(map), names(d))
  if (length(old)) {
    stop("The `", sheet, "` sheet has column(s) from before tflplanner ",
         "0.0.1.9001: ", paste0(old, " (now ", map[old], ")",
                                collapse = ", "),
         ".
  Rename them in the study's workbook, or make the study ",
         "again.", call. = FALSE)
  }
  invisible(d)
}

.renamed_outputs <- function(p) {
  # a column the report list gained since (section): blank
  for (cn in setdiff(names(.empty_outputs()), names(p$outputs))) {
    p$outputs[[cn]] <- rep(NA_character_, nrow(p$outputs))
  }
  p$outputs$process_code <- .renamed_calls(p$outputs$process_code)
  r <- p$sheets$report
  for (cn in intersect(c("data_code", "content_code"), names(r))) {
    r[[cn]] <- .renamed_calls(r[[cn]])
  }
  p$sheets$report <- r
  p$setup <- .renamed_calls(p$setup)
  p
}

.empty_outputs <- function() {
  data.frame(output_id = character(), description = character(),
             process_code = character(),
             section = character(), population = character(),
             datasets = character(), batches = character(),
             stringsAsFactors = FALSE)
}

#' A new, empty study definition
#'
#' @param study Named study keys (`rounding`, `output_path`,
#'   `program_dir`, `treatment`, `sd_missing`).
#' @return An `tflplanner` object.
#' @examples
#' p <- new_planner(c(rounding = "sas"))
#' p <- add_output(p, "DM", description = "Demographics")
#' p
#' @export
new_planner <- function(study = NULL) {
  keys <- c(unlist(.study_keys, use.names = FALSE), .study_own_settings)
  st <- stats::setNames(rep(NA_character_, length(keys)), keys)
  if (length(study)) {
    bad <- setdiff(names(study), keys)
    if (length(bad)) {
      stop("Unknown study key(s): ", paste(bad, collapse = ", "),
           call. = FALSE)
    }
    st[names(study)] <- as.character(study)
  }
  sh <- c(table_sheets(), report_sheets())
  structure(list(sheets = stats::setNames(lapply(sh, .empty_sheet), sh),
                 study = st, outputs = .empty_outputs(),
                 setup = NA_character_, ard = .empty_ard_spec(),
                 lf = .empty_lf(), fig_designs = list()),
            class = "tflplanner")
}

#' @export
print.tflplanner <- function(x, ...) {
  cat("<tflplanner> ", nrow(x$outputs), " report(s)", sep = "")
  if (nrow(x$outputs)) cat(":", paste(x$outputs$output_id, collapse = ", "))
  cat("\n")
  n <- vapply(x$sheets, nrow, 1L)
  n <- n[n > 0L]
  if (length(n)) {
    cat("  rows:", paste(sprintf("%s %d", names(n), n), collapse = ", "),
        "\n")
  }
  invisible(x)
}

#' Report ids the definition names
#'
#' The report list first, then any id a sheet or the ARD definition names
#' that the list lacks.
#' @param x An `tflplanner`.
#' @return A character vector.
#' @examples
#' x <- add_output(new_planner(), "T-14-1-1", type = "table")
#' x <- add_output(x, "F-14-2-1", type = "figure")
#' output_ids(x)
#' @export
output_ids <- function(x) {
  seen <- unlist(lapply(x$sheets, `[[`, "output_id"), use.names = FALSE)
  # (a page pattern's rows, @<name>, are not a report's)
  seen <- seen[!.is_pattern_id(seen)]
  # an output may be defined in the ARD before it is on the report list
  unique(c(x$outputs$output_id, stats::na.omit(seen),
           stats::na.omit(x$ard$analyses$output_id)))
}

# ---------------------------------------------------------------- reading

# A line break in a cell comes back as "\n" (openxlsx on Windows writes
# it as "\r\n").
# `trim_ws = FALSE` keeps a cell's leading and trailing blanks (readxl
# drops them): a line of code keeps its indentation.
.read_sheet_text <- function(path, sheet, trim_ws = TRUE) {
  d <- readxl::read_excel(path, sheet, col_types = "text", .name_repair =
                            "minimal", trim_ws = trim_ws)
  d <- as.data.frame(d, stringsAsFactors = FALSE, check.names = FALSE)
  for (j in seq_along(d)) {
    if (is.character(d[[j]])) d[[j]] <- gsub("\r\n", "\n", d[[j]],
                                             fixed = TRUE)
  }
  d
}

# ---------------------------------------------------------------- editing

.check_id <- function(id) {
  if (!is.character(id) || length(id) != 1L || is.na(id) ||
      !nzchar(trimws(id))) {
    stop("An output_id is a single non-blank string.", call. = FALSE)
  }
  if (startsWith(trimws(id), "@")) {
    stop("output_id '", id, "': an @ starts a page pattern's name, not a report's ID.",
         call. = FALSE)
  }
  if (grepl("[\\\\/:*?\"<>|]", id)) {
    stop("output_id '", id, "' has a character a file name cannot hold.",
         call. = FALSE)
  }
  trimws(id)
}

# The report of the list an ID is the same as: the same letters, upper and
# lower case alike (the files of two IDs that differ in case are one file on
# Windows), whatever the kind (Table 14.2.1 and Figure 14.2.1 are one ID).
# NA when the ID is free.
.id_taken <- function(x, id) {
  have <- as.character(x$outputs$output_id)
  hit <- have[!is.na(have) & tolower(have) == tolower(trimws(id))]
  if (length(hit)) hit[[1L]] else NA_character_
}
# Stops with a sentence that names the ID in the list, its kind too, when the
# ID is taken (R and the Add dialog have the one rule)
.check_id_free <- function(x, id, except = NULL) {
  hit <- .id_taken(x, id)
  if (is.na(hit) || identical(hit, except)) return(invisible(id))
  kind <- tryCatch(report_info(x, hit)$type, error = function(e) "table")
  kind <- .type_labels[[kind]] %||% kind
  stop(if (identical(hit, id)) {
    sprintf("Report '%s' is already on the list (%s): an ID is used once, whatever its kind and its case.", id, kind)
  } else {
    sprintf("Report '%s' is already on the list as '%s' (%s): an ID is used once, whatever its kind and its case.", id, hit, kind)
  }, call. = FALSE)
}

#' Edit the report list
#'
#' `add_output()` puts a report on the list; `copy_output()` gives a new
#' report every row of an existing one (the quickest start for a report
#' like one already defined); `rename_output()` changes an id everywhere;
#' `remove_output()` takes a report and all its rows out;
#' `sort_outputs()` puts the list in its ids' order.
#'
#' The list's order is the order the reports are made in (the official run
#' too).  A new report goes where its id sorts among the others -- by the
#' numbers in the id, as numbers (`T-14-1-2` after `T-14-1-1` and before
#' `T-14-1-10`; `T-14-0-1` before `F-14-2-1`, the sections' order), then
#' its letters (`T-14-1-1` before `T-14-1-1S`) -- before the first report
#' whose id sorts after it, so a list kept in id order stays so; one
#' ordered by hand keeps that order.  `at = "end"` puts it last (a TOC's
#' reports come in the TOC's order).
#'
#' @param x An `tflplanner`.
#' @param output_id,from,to Report ids.
#' @param description A short description shown in the report list.
#' @param process_code A table's: its Rework, optional R that runs after
#'   [rtfreporter::normalize_ard()] and before [rtfreporter::table_plan()].
#'   It starts from `data`, the normalized ARD (`data <- ard |> normalize_ard()`,
#'   with the table's arguments, is written before it), and leaves the
#'   result in `data`, what the plan is given (`mutate()` ...); `NA`: none,
#'   the table's plan normalizes `ard` (`ard |> normalize_ard() |> table_plan()`).  A listing's: a rework of its `data`
#'   before it is sorted.  (A step that is the report's own code instead:
#'   [set_step_code()].)
#' @param type The report's type, one of `report_types()`; anything but
#'   `"table"` is written on the `report` sheet.
#' @param section The section of the TOC the report is under (its heading,
#'   "14.1 Demographics"); `NA`: from its ID's numbers.
#' @param population The report's analysis set, a population_id (see
#'   [set_report_population()], which also makes its analysis data).
#' @param at Where the new report goes: `"natural"` (where its id sorts
#'   among the others) or `"end"`.
#' @param template For a report of a template: the template and its arguments,
#'   `list(name = "tflspec_v1/t_summary", by = "TRT01A")`.  The study needs its
#'   YAML spec.  The report goes where its id sorts (`at` is not used), and
#'   takes no `process_code`.
#' @param params The template's arguments written in the report SPEC: `"full"`
#'   (every argument with its value) or `"minimal"` (the required ones and
#'   those that differ from the template's defaults); `NULL`: the app's
#'   setting (`setup_tflplanner(report_params = )`).
#' @return The updated `tflplanner`.
#' @examples
#' p <- add_output(add_output(new_planner(), "T-14-1-10"), "T-14-1-1")
#' p <- add_output(p, "T-14-1-2")
#' p$outputs$output_id
#' sort_outputs(add_output(p, "T-14-0-1", at = "end"))$outputs$output_id
#' @export
add_output <- function(x, output_id, description = NA_character_,
                       type = "table",
                       process_code = NA_character_, section = NA_character_,
                       population = NA_character_, at = c("natural", "end"),
                       template = NULL, params = NULL) {
  at <- match.arg(at)
  id <- .check_id(output_id)
  .check_id_free(x, id)
  type <- match.arg(type, report_types())
  if (!is.null(template)) {
    if (is.null(x$spec)) stop("A template report needs the study's YAML spec.", call. = FALSE)
    if (!is.na(process_code)) {
      stop("`process_code` is not for a template's report: its processing is the template's.", call. = FALSE)
    }
    if (length(description) != 1L || is.na(description) || !nzchar(trimws(description))) {
      message("Report '", id, "' has no title (`description`): a report's `label:` is its title, ",
              "and the template's label is not used; the check shows the error until it is set.")
    }
    o <- .new_template_output(id, type, template, x$spec$study, label = description, params = params)
    return(.spec_add_template(x, o, label = description, section = section, population = population))
  }
  if (!identical(report_info(x, id)$type, type)) x <- .set_report_type(x, id, type)
  row <- data.frame(
    output_id = id, description = as.character(description),
    process_code = as.character(process_code),
    section = as.character(section), population = as.character(population),
    datasets = NA_character_, batches = NA_character_, stringsAsFactors = FALSE)
  o <- x$outputs
  k <- if (identical(at, "natural")) .natural_slot(o$output_id, id) else nrow(o) + 1L
  x$outputs <- rbind(o[seq_len(k - 1L), , drop = FALSE], row,
                     o[seq_len(nrow(o)) >= k, , drop = FALSE])
  rownames(x$outputs) <- NULL
  x
}

#' @rdname add_output
#' @export
sort_outputs <- function(x) {
  o <- x$outputs
  if (NROW(o) < 2L) return(x)
  o <- o[order(.natural_key(o$output_id), method = "radix"), , drop = FALSE]
  rownames(o) <- NULL
  x$outputs <- o
  x
}

# An id's key for its natural order: the numbers in it first, as numbers
# ("T-14-1-2" before "T-14-1-10", and "T-14-0-1" before "F-14-2-1": the
# sections' order, as a TOC has it), then the id's letters ("T-14-1-1"
# before "T-14-1-1S"); ids with no number first, by their letters
# ("AE", "DM", then "L1")
.natural_key <- function(ids) {
  vapply(as.character(ids), function(s) {
    if (is.na(s)) return("")
    m <- gregexpr("[0-9]+", s)[[1L]]
    if (m[1L] < 0L) return(paste0("\r", s))
    d <- formatC(regmatches(s, list(m))[[1L]], width = 12L, flag = "0")
    regmatches(s, list(m)) <- list(d)
    paste(paste(d, collapse = "."), s, sep = "\r")
  }, "", USE.NAMES = FALSE)
}

# Where a new id goes among `ids`: before the first that sorts after it
.natural_slot <- function(ids, id) {
  if (!length(ids)) return(1L)
  later <- which(.natural_key(ids) > .natural_key(id))
  if (length(later)) later[1L] else length(ids) + 1L
}

#' @rdname add_output
#' @export
copy_output <- function(x, from, to) {
  to <- .check_id(to)
  if (!from %in% output_ids(x)) stop("No report '", from, "'.", call. = FALSE)
  .check_id_free(x, to)
  kept <- .spec_own_report(x, from)
  x <- kept$p
  for (s in names(x$sheets)) {
    d <- x$sheets[[s]]
    own <- d[!is.na(d$output_id) & d$output_id == from, , drop = FALSE]
    own$output_id <- rep(to, nrow(own))
    d <- rbind(d, own)
    rownames(d) <- NULL
    x$sheets[[s]] <- d
  }
  # its analysis data and its rows of the ARD sheets (a report's own)
  for (sh in c("analysis_data", .ard_report_sheets)) {
    an <- x$ard[[sh]]
    if (is.null(an) || !nrow(an)) next
    own <- an[!is.na(an$output_id) & an$output_id == from, , drop = FALSE]
    own$output_id <- rep(to, nrow(own))
    x$ard[[sh]] <- rbind(an, own)
    rownames(x$ard[[sh]]) <- NULL
  }
  for (sh in names(x$lf)) {
    d <- x$lf[[sh]]
    own <- d[!is.na(d$output_id) & d$output_id == from, , drop = FALSE]
    own$output_id <- rep(to, nrow(own))
    x$lf[[sh]] <- rbind(d, own)
    rownames(x$lf[[sh]]) <- NULL
  }
  x <- .set_fig_list(x, to, .fig_list(x, from))
  src <- x$outputs[x$outputs$output_id == from, , drop = FALSE]
  # the copy is the same kind of report (its report row was copied above)
  x <- add_output(x, to,
                  description = if (nrow(src)) src$description else NA,
                  process_code = if (nrow(src)) src$process_code else NA,
                  section = if (nrow(src)) src$section %||% NA_character_ else NA_character_,
                  population = if (nrow(src)) src$population %||% NA else NA,
                  type = report_info(x, from)$type)
  # (and its datasets: those a step of its own code reads)
  if (nrow(src)) x$outputs$datasets[match(to, x$outputs$output_id)] <- src$datasets
  .spec_put_own_report(x, kept, to)
}

#' @rdname add_output
#' @export
rename_output <- function(x, from, to) {
  to <- .check_id(to)
  if (identical(from, to)) return(x)
  # (the same report in other letters is allowed: its own case changed)
  .check_id_free(x, to, except = from)
  kept <- .spec_own_report(x, from)
  x <- kept$p
  for (s in names(x$sheets)) {
    i <- !is.na(x$sheets[[s]]$output_id) & x$sheets[[s]]$output_id == from
    x$sheets[[s]]$output_id[i] <- to
  }
  x$outputs$output_id[x$outputs$output_id == from] <- to
  for (sh in c("analysis_data", .ard_report_sheets)) {
    if (is.null(x$ard[[sh]]) || !nrow(x$ard[[sh]])) next
    i <- !is.na(x$ard[[sh]]$output_id) & x$ard[[sh]]$output_id == from
    x$ard[[sh]]$output_id[i] <- to
  }
  for (sh in names(x$lf)) {
    i <- !is.na(x$lf[[sh]]$output_id) & x$lf[[sh]]$output_id == from
    x$lf[[sh]]$output_id[i] <- to
  }
  d <- .fig_list(x, from)
  x <- .set_fig_list(.set_fig_list(x, from, NULL), to, d)
  # a table renamed: the figures that read its ARD read it under the new id
  x <- .rename_fig_ard_refs(x, from, to)
  .spec_put_own_report(x, kept, to)
}

# A report copied or renamed keeps its file under the new id: the SPEC says
# more than the sheets do.  A template report's rows hold its template's
# items expanded, its template and arguments gone (#1203 G7); a code
# report's say no `conditions:` of an analysis not theirs, no step of its
# data the sheets have no column for, no comment.
# .spec_own_report(): the planner with its view's edits in its spec, the
# report's SPEC and its file's lines (both NULL: a planner without a spec, a
# report it has none of, or one whose rows say all its file does);
# .spec_put_own_report(): that written as `to`.
.spec_own_report <- function(x, id) {
  if (is.null(x$spec) || .rows_say_all(x, id)) return(list(p = x))
  x <- .spec_in_step(x)
  rel <- if (id %in% names(x$spec$where)) x$spec$where[[id]]
  list(p = x, output = x$spec$outputs[[id]], text = if (length(rel)) x$spec$text[[rel]])
}

# Do a report's rows alone give its file, line by line (one not in the spec yet
# has nothing but its rows)?  Its copy then needs no more than the rows: only
# this report is bridged, not the study twice
.rows_say_all <- function(x, id) {
  sp <- x$spec
  if (!id %in% names(sp$where)) return(is.null(sp$outputs[[id]]))
  if (!is.null(.tpl_of(x, id))) return(FALSE)
  b <- tryCatch(.spec_bridge(.planner_body(x), sp$meta, sp$study$study$settings$style,
                             .own_codelists(sp$study$codelists %||% list()), sp$study$options$tokens,
                             .planner_series(x), only = id), error = function(e) NULL)
  if (is.null(b)) return(FALSE)
  on.exit(unlink(b$dir, recursive = TRUE), add = TRUE)
  rel <- sp$where[[id]]
  identical(b$text[[rel]], sp$text[[rel]])
}

.spec_put_own_report <- function(x, kept, to) {
  output <- kept$output
  if (is.null(output)) return(x)
  output$id <- to
  x <- .spec_set_output(x, to, output)
  # (the file's own lines, with the new id: its comments and its layout too,
  # where they read as the same report)
  lines <- kept$text
  at <- grep("^id:", lines)
  if (length(at) != 1L) return(x)
  lines[at] <- grep("^id:", x$spec$text[[x$spec$where[[to]]]], value = TRUE)[1L]
  f <- tempfile("tflplanner-output", fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  writeLines(enc2utf8(lines), f, useBytes = TRUE)
  back <- tryCatch(tflspec::tfl_read_output(f), error = function(e) NULL)
  if (identical(back, output)) x$spec$text[[x$spec$where[[to]]]] <- lines
  x
}

#' @rdname add_output
#' @export
remove_output <- function(x, output_id) {
  for (s in names(x$sheets)) {
    d <- x$sheets[[s]]
    d <- d[is.na(d$output_id) | d$output_id != output_id, , drop = FALSE]
    rownames(d) <- NULL
    x$sheets[[s]] <- d
  }
  x$outputs <- x$outputs[x$outputs$output_id != output_id, , drop = FALSE]
  rownames(x$outputs) <- NULL
  for (sh in c("analysis_data", .ard_report_sheets)) {
    an <- x$ard[[sh]]
    if (is.null(an) || !nrow(an)) next
    x$ard[[sh]] <- an[is.na(an$output_id) | an$output_id != output_id, , drop = FALSE]
    rownames(x$ard[[sh]]) <- NULL
  }
  for (sh in names(x$lf)) {
    d <- x$lf[[sh]]
    x$lf[[sh]] <- d[is.na(d$output_id) | d$output_id != output_id, ,
                    drop = FALSE]
    rownames(x$lf[[sh]]) <- NULL
  }
  .set_fig_list(x, output_id, NULL)
}

# The rows of a sheet one filter shows: "" = every row, NA = the defaults,
# an id = that report's own rows.
sheet_rows <- function(x, sheet, output_id = "") {
  # (a builder part's: the sheet rows its own items make, none of the
  # report's -- R/builder_parts.R)
  if (!is.null(.part_of(output_id))) return(.part_sheet_rows(x, sheet, output_id))
  d <- x$sheets[[sheet]]
  if (identical(output_id, "")) return(d)
  if (is.na(output_id)) return(d[is.na(d$output_id), , drop = FALSE])
  d[!is.na(d$output_id) & d$output_id == output_id, , drop = FALSE]
}

# A grid's empty rows (its spare row, a row cleared) say nothing -- and
# must be gone before a filtered view stamps its output_id on every row,
# or they would come back as rows of nothing but an output_id.
.drop_blank_rows <- function(rows) {
  cols <- setdiff(names(rows), "output_id")
  if (!length(cols) || !nrow(rows)) return(rows)
  filled <- vapply(cols, function(c) {
    v <- as.character(rows[[c]])
    !is.na(v) & nzchar(trimws(v))
  }, logical(nrow(rows)))
  filled <- matrix(filled, nrow = nrow(rows))
  rows[rowSums(filled) > 0, , drop = FALSE]
}

# Put back what the filter showed, edited: the rows outside the filter
# stay, in place, and the edited ones go where the first shown one was.
set_sheet_rows <- function(x, sheet, output_id = "", rows) {
  if (!is.null(.part_of(output_id))) {
    stop("A part has no rows in the sheets: its items are written into the report's spec.", call. = FALSE)
  }
  d <- x$sheets[[sheet]]
  rows <- .drop_blank_rows(as.data.frame(rows, stringsAsFactors = FALSE))
  if (!identical(output_id, "")) rows$output_id <- rep(output_id, nrow(rows))
  rows <- .normalize_sheet(rows, sheet)
  if (identical(output_id, "")) {
    x$sheets[[sheet]] <- rows
    return(x)
  }
  shown <- if (is.na(output_id)) is.na(d$output_id) else
    !is.na(d$output_id) & d$output_id == output_id
  at <- if (any(shown)) which(shown)[1L] - 1L else nrow(d)
  rest <- d[!shown, , drop = FALSE]
  before <- sum(!shown[seq_len(at)])
  x$sheets[[sheet]] <- rbind(rest[seq_len(before), , drop = FALSE], rows,
                             rest[setdiff(seq_len(nrow(rest)),
                                          seq_len(before)), , drop = FALSE])
  rownames(x$sheets[[sheet]]) <- NULL
  x
}

# ---------------------------------------------------------------- writing

# The codelists sheet without the rows that have no report (NA output_id):
# only an old workbook's (a state saved from one; a YAML spec has none,
# tflspec #659) and no report's.  tflspec's tfl_table_spec() refuses such a row (a
# workbook's blank output_id must not be ignored), so every call that hands
# the sheets to tflspec filters first.  NULL stays NULL.
.codelists_of_reports <- function(cl) {
  if (is.data.frame(cl) && nrow(cl) && "output_id" %in% names(cl)) {
    cl <- cl[!is.na(cl$output_id), , drop = FALSE]
  }
  cl
}

.spec_object <- function(x, sheets, keys) {
  st <- x$study[keys]
  st <- st[!is.na(st)]
  args <- x$sheets[sheets]
  if (!is.null(args$codelists)) args$codelists <- .codelists_of_reports(args$codelists)
  args <- lapply(args, function(d) {
    if (all(is.na(d$note))) d$note <- NULL
    d
  })
  args$study <- if (length(st)) st else NULL
  tflspec::tfl_table_spec(args)
}

#' Check the definition the way the report programs will read it
#'
#' Writes the planner's YAML spec to a temporary study folder (as a save
#' writes it) and reads each report back the way every report program
#' reads it: [tflspec::tfl_read_output()], then
#' [tflspec::tfl_resolve_output()] against the study.  (What needs the
#' data -- a column the ARD lacks -- shows only when the program runs.)
#'
#' @param x An `tflplanner`.
#' @return A data frame: `output_id`, `ok`, `message`, one row a report.
#'   When the spec cannot be written or its study does not read, one row
#'   `"(spec)"` with what went wrong.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: the spec is written and each report read back)
#' x <- add_output(new_planner(), "F-1", type = "figure")
#' check_planner(x)  # one row a report: ok, and the message when not
#' }
#' options(old)
#' @export
check_planner <- function(x) {
  failed <- function(msg) {
    data.frame(output_id = "(spec)", ok = FALSE, message = msg, stringsAsFactors = FALSE)
  }
  # (the study's code lists and company tokens as a save writes them)
  b <- tryCatch(.spec_bridge(x, list(),
                             codelists = if (!is.null(x$spec)) .own_codelists(x$spec$study$codelists %||% list()),
                             company = x$spec$study$options$tokens),
                error = function(e) e)
  if (inherits(b, "error")) return(failed(conditionMessage(b)))
  on.exit(unlink(b$dir, recursive = TRUE), add = TRUE)
  r <- .spec_read_back(b$dir)
  if (!is.null(attr(r, "error"))) return(failed(attr(r, "error")))
  r[c("output_id", "ok", "message")]
}

# A report's type, on its report row (added when it has none)
.set_report_type <- function(x, output_id, type) {
  type <- match.arg(type, report_types())
  r <- x$sheets$report
  i <- which(!is.na(r$output_id) & r$output_id == output_id)
  if (!length(i)) {
    r[nrow(r) + 1L, ] <- NA_character_
    i <- nrow(r)
    r$output_id[i] <- output_id
  }
  r$type[i] <- type
  x$sheets$report <- r
  x
}

# The planner from the sheets as tflspec reads them (`sp`: the table and
# report sheets and `study`, the key / value rows) and the report list (`pl`:
# the _tflplanner sheet's rows, its setup row's output_id blank; NULL
# none): what .planner_from_yaml() reads from the YAML spec.  The old data code of a
# _tflplanner sheet before 0.0.2.9206 is the attribute `old_data_code`.
.planner_from_sheets <- function(sp, pl = NULL) {
  p <- new_planner()
  for (s in names(p$sheets)) p$sheets[[s]] <- .normalize_sheet(sp[[s]], s)
  p <- .old_program_default(p)
  st <- sp$study
  for (i in seq_len(nrow(st %||% data.frame()))) {
    if (st$key[i] %in% names(p$study) && !is.na(st$value[i])) {
      p$study[[st$key[i]]] <- st$value[i]
    }
  }
  old <- NULL
  if (!is.null(pl)) {
    d <- as.data.frame(pl, stringsAsFactors = FALSE)
    for (cn in names(.empty_outputs())) {
      if (!cn %in% names(d)) d[[cn]] <- NA_character_
    }
    d$output_id <- trimws(d$output_id)
    d$output_id[!is.na(d$output_id) & !nzchar(d$output_id)] <- NA
    # the setup: its own column (before 0.0.2.9206, the data code's)
    setup_col <- if ("setup_code" %in% names(d)) "setup_code" else "data_code"
    setup <- d[[setup_col]][is.na(d$output_id)] %||% character()
    if (length(setup)) p$setup <- setup[1L]
    old <- .old_data_code(d)
    d <- d[!is.na(d$output_id), names(.empty_outputs()), drop = FALSE]
    p$outputs <- d[!duplicated(d$output_id), , drop = FALSE]
  }
  for (id in setdiff(output_ids(p), p$outputs$output_id)) p <- add_output(p, id, at = "end")
  rownames(p$outputs) <- NULL
  attr(p, "old_data_code") <- old
  p
}
