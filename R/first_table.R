# From data files to a first table, without knowing the sheets.
#
# catalog_add_files(): the files put in the study's data folders become the
# ARD definition's datasets (name, level, path), so nobody types them.
# first_table(): the few answers a summary table needs -- which data, which
# analysis set, which group for the columns, which variables for the rows --
# written as the rows of every sheet that says them (datasets, populations,
# analyses, tables, variables).  Everything stays editable in the grids.

# the level of a study data folder
.folder_level <- function(folder) {
  lay <- study_layout()
  if (identical(folder, lay[["adam"]])) return("ADaM")
  if (identical(folder, lay[["sdtm"]])) return("SDTM")
  NA_character_
}

.data_exts <- c("rds", "rda", "rdata", "csv", "xpt", "sas7bdat", "parquet")

# a dataset's name from its file: data/adam/adsl.rds -> ADSL
.dataset_name <- function(file) {
  toupper(tools::file_path_sans_ext(basename(file)))
}

# The formats a dataset's file may be in, the one to use first: the file R
# reads whole and fastest first
.data_pref <- c("rds", "rda", "rdata", "parquet", "csv", "xpt", "sas7bdat")

#' Put a study's data files into its data catalog
#'
#' Every data file of the data folders (`data/adam`, `data/sdtm`,
#' `data/other`, subfolders too; [study_files()]) that the ARD definition's
#' `datasets` sheet does not have yet -- by path, or by name -- gets a row:
#' `dataset` the file name in capitals, `level` the folder's (`ADaM`,
#' `SDTM`; blank for `other`), `path` relative to the study folder.  Rows
#' already there are left as they are.  When one name has files in several
#' formats (`adsl.rds`, `adsl.xpt`), the row is made for the format read
#' first (`rds`, `rda`, `parquet`, `csv`, `xpt`, `sas7bdat`); the others
#' stay files with no row of their own, and `catalog_name_clashes()` says
#' which names have more than one file.
#'
#' @param x A `tflplanner`.
#' @param files [study_files()] of the study.
#' @return The `tflplanner`, with attribute `added` (the names added).
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (needs the sample data; a few seconds)
#' s <- create_sample_study(run = FALSE)
#' # a new data file in the study's data folder ...
#' saveRDS(data.frame(USUBJID = 1, PARAMCD = "ALT"), file.path(s$path, "data/adam/adlb.rds"))
#' # ... gets its row in the data catalog
#' p <- catalog_add_files(s$planner, study_files(s))
#' attr(p, "added")
#' }
#' options(old)
#' @export
catalog_add_files <- function(x, files) {
  ds <- ard_rows(x, "datasets")
  lay <- study_layout()
  folders <- unname(lay[c("adam", "sdtm", "other")])
  lvl <- vapply(files$folder, .folder_level, "", USE.NAMES = FALSE)
  ext <- tolower(tools::file_ext(files$file))
  rel <- file.path(files$folder, files$file)
  ok <- files$folder %in% folders & ext %in% .data_exts
  # one file a name: the format read first, then the folder's order (ADaM,
  # SDTM, other); the rows are made in the files' order
  rank <- order(match(ext, .data_pref), match(files$folder, folders))
  best <- rank[ok[rank]]
  best <- best[!duplicated(.dataset_name(files$file[best]))]
  added <- character()
  for (i in sort(best)) {
    nm <- .dataset_name(files$file[i])
    if (rel[i] %in% ds$path || nm %in% ds$dataset) next
    ds[nrow(ds) + 1L, ] <- NA
    ds$dataset[nrow(ds)] <- nm
    ds$level[nrow(ds)] <- lvl[i]
    ds$path[nrow(ds)] <- rel[i]
    added <- c(added, nm)
  }
  if (length(added)) x <- set_ard_rows(x, "datasets", "", ds)
  attr(x, "added") <- added
  x
}

#' The dataset names with more than one data file
#'
#' A name several files make (`adsl.rds` and `adsl.xpt`, or `adam/adsl.rds`
#' and `other/adsl.rds`): the catalog's row uses one, and this says which
#' others there are.
#'
#' @param x A `tflplanner`.
#' @param files [study_files()] of the study.
#' @return A data frame: `dataset`, `path` (every file of that name),
#'   `used` (the catalog's row's path, `NA` when it has none).
#' @noRd
catalog_name_clashes <- function(x, files) {
  ds <- ard_rows(x, "datasets")
  lay <- study_layout()
  keep <- files$folder %in% unname(lay[c("adam", "sdtm", "other")]) &
    tolower(tools::file_ext(files$file)) %in% .data_exts
  f <- files[keep, , drop = FALSE]
  nm <- .dataset_name(f$file)
  rel <- file.path(f$folder, f$file)
  out <- lapply(unique(nm[duplicated(nm)]), function(n) data.frame(
    dataset = n, path = rel[nm == n],
    used = ds$path[match(n, ds$dataset)], stringsAsFactors = FALSE))
  if (!length(out)) return(data.frame(dataset = character(), path = character(),
                                      used = character(), stringsAsFactors = FALSE))
  do.call(rbind, out)
}

# a column's kind for a summary table: numbers are summarized, the rest
# counted (dates and times are neither)
.column_kind <- function(v) {
  if (inherits(v, c("Date", "POSIXt", "difftime"))) return(NA_character_)
  if (is.numeric(v)) "continuous" else "categorical"
}

# Does a report's column header print the subjects per group (`{n}`,
# `{n1}`, `{n:sum}`)?  Its own lines, else the ones it takes from the
# study: the sheets' study rows of a view built before tflspec#1078, else,
# with a spec, the header of the report resolved -- its template chain's,
# the study's copy of its series (#964)
.header_asks_n <- function(x, output_id) {
  h <- sheet_rows(x, "col_header", output_id)
  if (!nrow(h)) h <- inherited_rows(x, "col_header", output_id)
  txt <- h$text[!is.na(h$text)]
  if (!nrow(h)) txt <- .spec_header_texts(x, output_id)
  any(grepl("\\{n[0-9]*(:[^}]*)?\\}", txt))
}

# The texts of the column header of a report resolved (its plan_col_header()
# items' lines, as tflspec reads them for BIGN's N); none with no spec, a
# report the spec has not, or a definition that does not hold
.spec_header_texts <- function(x, output_id) {
  sp <- tryCatch(.code_spec(x), error = function(e) NULL)
  o <- sp$outputs[[output_id]]
  if (is.null(o)) return(character())
  r <- tryCatch(tflspec::tfl_resolve_output(o, sp$study), error = function(e) NULL)
  items <- r$content
  if (!is.list(items) || inherits(items, "tfl_r")) return(character())
  txt <- lapply(items, function(it) {
    if (!is.list(it) || !identical(sub("^.*::", "", it$fn %||% ""), "plan_col_header")) return(NULL)
    as.character(unlist(list(it$args$header, it$args$lines), use.names = FALSE))
  })
  txt <- unlist(txt, use.names = FALSE)
  txt[!is.na(txt)]
}

# The header's N is the report's BIGN analysis, and only BIGN's
# (tflspec#969): the subjects counted by the group, first among the
# report's analyses (`from`: where the subjects are -- `data`, an analysis
# data, or `dataset` and `population_id`; `method`: the keyword, or the
# cards function a starter writes its analyses as).  A stack by the group
# then does not count them again (`.by_stats = FALSE`, as stack_group()
# writes it: two counts are review rule A13).  Written when the report's
# header asks for N, or `always`; a report with a BIGN keeps it.
.starter_bign <- function(x, output_id, group, from, method = "categorical",
                          always = FALSE) {
  if (!always && !.header_asks_n(x, output_id)) return(x)
  a <- ard_rows(x, "analyses", output_id)
  a$output_id <- NULL
  for (cn in c(names(from), "parent", "args", "by")) {
    if (!cn %in% names(a)) a[[cn]] <- rep(NA_character_, nrow(a))
  }
  st <- which(a$method %in% .stack_fn & .is_blank_v(a$parent) &
                vapply(a$by, function(v) group %in% .split_bar(v), NA))
  st <- st[vapply(st, function(i) isTRUE(.stack_flags_of(a$args[i])$flags[[".by_stats"]]), NA)]
  if ("BIGN" %in% a$analysis_id && !length(st)) return(x)
  for (i in st) {
    f <- .stack_flags_of(a$args[i])
    f$flags[[".by_stats"]] <- FALSE
    a$args[i] <- .stack_args(f$flags, f$other)
  }
  if (!"BIGN" %in% a$analysis_id) {
    b <- a[0L, , drop = FALSE]
    b[1L, ] <- NA
    b$analysis_id <- "BIGN"
    b$label <- "Subjects per group"
    b$method <- method
    for (cn in names(from)) b[[cn]] <- from[[cn]]
    b$variables <- group
    a <- rbind(b, a)
  }
  set_ard_rows(x, "analyses", output_id, a)
}

# Does a report's ARD give the column headers their N, the subjects per
# group?  The header's N is the report's BIGN analysis, and only BIGN's
# (tflspec#969): a BIGN that counts the group (in its variables or its
# by).  A stack or a hierarchy that counts them too is not read for it.
.has_group_n <- function(x, output_id, group) {
  a <- ard_rows(x, "analyses", output_id)
  if (!nrow(a) || is.na(group)) return(FALSE)
  b <- a[a$analysis_id %in% "BIGN", , drop = FALSE]
  any(vapply(seq_len(nrow(b)), function(i)
    group %in% c(.split_bar(b$variables[i]), .split_bar(b$by[i])), NA))
}

#' Count the subjects per group for a report's column headers
#'
#' Adds to the report's ARD analyses the subjects per group, which clinical
#' reporting calls big N (`BIGN`: the group counted, by nothing) -- what
#' the column headers' `(N={n})` read, and the only analysis they read it
#' from -- with the data and analysis set of its first analysis (its
#' denominator, when it has one).  A stack by the group then does not count
#' them again (`.by_stats = FALSE`).  A report whose `BIGN` counts the
#' group already is left as it is; one whose `BIGN` counts something else
#' is an error.
#'
#' @param x A `tflplanner`.
#' @param output_id The report.
#' @param group The group column (`TRT01A`).
#' @return The `tflplanner`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it writes the study's spec files)
#' s <- create_sample_study(run = FALSE)
#' # (14.3.6.1 has no BIGN; its analyses count by TRT01A, the group)
#' x <- add_group_n(s$planner, "14.3.6.1", "TRT01A")  # the subjects per group, for (N=n)
#' ard_rows(x, "analyses", "14.3.6.1")$analysis_id
#' }
#' options(old)
#' @export
add_group_n <- function(x, output_id, group) {
  a <- ard_rows(x, "analyses", output_id)
  if (!nrow(a)) stop("'", output_id, "' has no analyses.", call. = FALSE)
  # (one BIGN a report: the header reads the one named so)
  if ("BIGN" %in% a$analysis_id && !.has_group_n(x, output_id, group)) {
    stop("'", output_id, "' has a BIGN that does not count ", group, ": count it by ",
         group, " in step ", .step_no("ard"), " (analysis).", call. = FALSE)
  }
  # the subjects: the first analysis's denominator, else its own data
  first <- a[1L, , drop = FALSE]
  den <- first$denominator %||% NA_character_
  from <- if (!.is_blank(den)) list(data = den) else {
    f <- list(dataset = first$dataset, population_id = first$population_id,
              data = first$data %||% NA_character_)
    f[!vapply(f, .is_blank, NA)]
  }
  .starter_bign(x, output_id, group, from, method = "cards::ard_tabulate", always = TRUE)
}

#' A Total column for a report
#'
#' Switches a table's Total column on or off, in both halves of its
#' definition at once: the `tables` sheet's `total` (the heading) and
#' `total_position`, written as `plan_total()`; and `overall = TRUE` on the
#' report's own analyses grouped by the column variable, which makes each
#' ARD program run those analyses again without their `by` -- cards' own
#' overall rows, with no group, which the table reads as the column and
#' the ARS writes as an analysis without the grouping.  No `"Total"` value
#' of the arm is made up in the data.
#'
#' @param x A `tflplanner`.
#' @param output_id The report.
#' @param label The column's heading (`"Total"`); `NULL` or `""` switches
#'   the column off.
#' @param position Where it goes among the column variable's values.
#' @return The `tflplanner`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it writes the study's spec files)
#' s <- create_sample_study(run = FALSE)
#' x <- set_total_column(s$planner, "14.1.2", "All subjects")  # switch it on
#' x$sheets$tables[x$sheets$tables$output_id == "14.1.2", c("output_id", "total", "total_position")]
#' x <- set_total_column(x, "14.1.2", NULL)  # and off again
#' }
#' options(old)
#' @export
set_total_column <- function(x, output_id, label = "Total",
                             position = c("last", "first")) {
  position <- match.arg(position)
  .stop_part(output_id)
  on <- !is.null(label) && !is.na(label) && nzchar(trimws(label))
  key <- .report_cols(x, output_id)[1L]
  if (on && is.na(key)) {
    stop("'", output_id, "' has no column variable yet (tables$cols).",
         call. = FALSE)
  }
  # the table's half: the report's plan_total card
  # (only what the card changes is made again: a note typed on another
  # sheet of the report has no place in the object and stays)
  x <- if (on) {
    .spec_set_items(x, output_id, list(list(fn = "plan_total", args = c(
      list(label = trimws(label)), if (position == "first") list(position = "first")))),
      changes_only = TRUE)
  } else {
    .spec_revert_item(x, output_id, "plan_total", changes_only = TRUE)
  }
  # the ARD's half: the report's own analyses by the column variable (a
  # stack's row, not the rows inside it; not what has no by to leave out)
  a <- ard_rows(x, "analyses", output_id)
  if (!nrow(a)) return(x)
  if (is.null(a$overall)) a$overall <- NA_character_
  a$overall[.total_rows(a, key)] <- if (on) "TRUE" else NA_character_
  a$output_id <- NULL
  set_ard_rows(x, "analyses", output_id, a)
}

# Which of a report's analyses a Total column runs over all subjects too:
# those grouped by the column variable, a stack's own row (not the rows
# inside it), not a subject count, own code, strata or pairwise (no by to
# leave out)
.total_rows <- function(a, key) {
  if (!nrow(a) || is.na(key)) return(logical(nrow(a)))
  par <- a$parent %||% rep(NA_character_, nrow(a))
  kw <- .method_kw(a$method)
  grouped <- vapply(a$by, function(b) key %in% .split_bar(b), NA)
  grouped & is.na(par) & !kw %in% c("custom", "subjects") &
    !a$method %in% c("cards::ard_strata", "cards::ard_pairwise")
}

# A yes in the definition's `overall` column
.overall_on <- function(x) {
  !is.null(x) && !is.na(x) && toupper(trimws(x)) %in% c("TRUE", "YES", "Y", "1")
}

# A report's column variables, its own `tables$cols` or the inherited one
.report_cols <- function(x, output_id) {
  tb <- sheet_rows(x, "tables", output_id)
  v <- if (nrow(tb)) tb$cols[1L] else NA_character_
  if (is.na(v)) {
    inh <- inherited_rows(x, "tables", output_id)
    v <- if (nrow(inh)) inh$cols[1L] else NA_character_
  }
  if (is.na(v)) NA_character_ else .split_bar(v)
}

# The folder (the pill of the Data tab) each catalog row is shown under: the
# folder its file is in; a row with no file, by its level (ADaM, SDTM); a
# file outside the three folders, or a row of neither level: "other".  A
# file not in the study folder (a path written whole, or ../) goes by its
# level too: ADaM kept outside is under ADaM.
.dataset_pill <- function(path, level) {
  lay <- study_layout()
  vapply(seq_along(path), function(i) {
    p <- path[i]
    whole <- !is.na(p) && (.is_abs_path(p) || grepl("^\\.\\.([/\\\\]|$)", p))
    if (!is.na(p) && nzchar(p) && !whole) {
      for (k in c("adam", "sdtm", "other")) {
        if (startsWith(p, paste0(lay[[k]], "/"))) return(k)
      }
      return("other")
    }
    switch(if (is.na(level[i])) "" else toupper(level[i]),
           ADAM = "adam", SDTM = "sdtm", "other")
  }, "")
}

# The catalog's rows with a folder's grid (`now`, as edited) put back.  The
# grid shows the folder's rows that are `shown` (those with a file,
# 1-10-1-2); each grid row goes back to the place of the row it shows, and
# every other row -- another folder's, or one not shown -- stays as it was,
# where it was.  The same number of rows: an edit, row for row.  Rows added
# or removed: the rows kept are found by their dataset and path, a row
# removed leaves, a row added goes after the folder's last row shown.
.datasets_put_back <- function(full, now, pill, shown = rep(TRUE, nrow(full))) {
  now <- .drop_blank_rows(now[, names(full), drop = FALSE])
  n <- nrow(full)
  slots <- which(.dataset_pill(full$path, full$level) == pill & shown)
  idx <- seq_len(n)
  if (length(slots) == nrow(now)) {
    idx[slots] <- n + seq_len(nrow(now))
    added <- integer()
  } else {
    key <- function(x) {
      k <- paste(x$dataset, x$path, sep = "\r")
      paste(k, stats::ave(seq_along(k), k, FUN = seq_along))
    }
    j <- match(key(full[slots, , drop = FALSE]), key(now))
    idx[slots] <- n + j
    added <- n + setdiff(seq_len(nrow(now)), j)
  }
  idx <- append(idx, added, after = if (length(slots)) slots[length(slots)] else n)
  out <- rbind(full, now)[idx[!is.na(idx)], , drop = FALSE]
  rownames(out) <- NULL
  out
}
