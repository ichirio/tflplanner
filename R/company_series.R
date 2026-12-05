# The company series (tflplanner#963, canon 12-05 3d2b3ca): the company
# standards' look -- the workbook's default_<sheet> rows (header, footer,
# page, cells, layout ...) and its font -- moved into a template series, so
# that a new study gets it as its copy of that series (PR-3b: a study's look
# is its copy of its series; the sheets hold reports only, tflspec#1078).
#
#   <company standard folder>/series/<name>/series.yml
#   <company standard folder>/series/<name>/templates/<template>.yml
#
# laid out as a study's spec/series/<name>/ (S1's T1 plan, tflspec#1051).
# The company standard folder is the home's standards/ (company_standards.xlsx
# is there).  The folder holds any number of series (canon 12-05 54f066e):
# every function here takes a series' name.  The conversion of the rows into
# the series' files is tflspec's (tfl_series_look_from_sheets()); tflplanner
# picks the folder, starts it as a copy of the base series, hands it the
# rows and copies the series into a study.  Design: s2asm/963-design.md;
# the points marked OPEN there are each one constant or one function here.

# OPEN-3: the series a company series starts as a copy of
.company_series_base <- "tflspec_v1"

# The folder of the company's series: <home>/standards/series (canon G5
# 11-16; what .series_dir_option() tells tflspec).  OPEN-2: the installed
# form (series.yml and templates/ at the top of a series' folder).
.home_series_dir <- function(home = tflplanner_home()) {
  file.path(home, "standards", "series")
}

# A tflspec export, or a stop that says the installed tflspec is too old:
# `need` says what it is needed for
.tflspec_export <- function(name, need) {
  if (!name %in% getNamespaceExports("tflspec")) {
    stop("The installed tflspec has no ", name, "(): ", need, " needs a newer tflspec (",
         "tflspec ", format(utils::packageVersion("tflspec")), " is installed).", call. = FALSE)
  }
  getExportedValue("tflspec", name)
}

# The sheets the company's look rows are on: every sheet of the definition
# workbooks but the study's own rows (tokens) and the code lists
.company_look_sheet_names <- function() {
  setdiff(c(table_sheets(), report_sheets()), c("codelists", "tokens"))
}

# The workbook's look rows as tflspec's tfl_series_look_from_sheets() takes
# them -- the list tfl_yaml_from_sheets() takes, the sheets under `$table`:
# each default_<sheet> the company has (rows in it), named without the
# prefix, its columns as the workbook has them, only its rows with a blank
# output_id (a default sheet has none: all its rows).  The settings' font
# and font size (points, .half_points()) go into the page row as `font` and
# `font_size_half_points`, winning over the row's own (as the old path's
# .std_font() put them in); a company with no page row gets one.
.company_look_sheets <- function(std = company_standards()) {
  tab <- list()
  for (k in grep("^default_", names(std), value = TRUE)) {
    d <- std[[k]]
    if (!is.data.frame(d) || !nrow(d)) next
    if ("output_id" %in% names(d)) {
      d <- d[is.na(d$output_id) | !nzchar(trimws(d$output_id)), , drop = FALSE]
      if (!nrow(d)) next
    }
    rownames(d) <- NULL
    tab[[sub("^default_", "", k)]] <- d
  }
  font <- c(font = .std_setting("font", std = std),
            font_size_half_points = .half_points(.std_setting("font_size", std = std)))
  font <- font[!is.na(font)]
  if (length(font)) {
    pg <- tab$page %||% std$default_page
    if (!is.data.frame(pg)) pg <- data.frame(row.names = 1L)
    if (!nrow(pg)) pg[1L, ] <- NA
    for (k in names(font)) {
      if (!k %in% names(pg)) pg[[k]] <- NA_character_
      pg[[k]][1L] <- font[[k]]
    }
    tab$page <- pg
  }
  list(table = tab)
}

# A sheet's rows as text, one a row ("" for none), for comparing a
# workbook's look with the built-in draft's: blank cells and the notes
# left out, the report sheet's study settings (file, program ...) too
.company_look_rows <- function(d, sh) {
  if (is.null(d) || !nrow(d)) return(character())
  keep <- setdiff(names(d), c("output_id", "note",
                              if (identical(sh, "report")) .study_report_cols))
  d <- d[sort(keep)]
  rows <- vapply(seq_len(nrow(d)), function(i) {
    v <- vapply(d[i, , drop = FALSE], function(x) as.character(x)[1L], "")
    v <- v[!is.na(v) & nzchar(trimws(v))]
    paste0(names(v), "=", v, collapse = "\t")
  }, "")
  rows[nzchar(rows)]
}

# Whether a company's look is its own: a look sheet's rows or the font
# other than the built-in draft's (a workbook that keeps the draft's look,
# like no workbook, takes the base series as it is; OPEN-7)
.company_has_look <- function(std = company_standards()) {
  b <- .builtin_standards()
  for (sh in setdiff(.company_look_sheet_names(), "digits")) {
    k <- paste0("default_", sh)
    if (!identical(.company_look_rows(std[[k]], sh), .company_look_rows(b[[k]], sh))) {
      return(TRUE)
    }
  }
  for (k in c("font", "font_size")) {
    if (!identical(.std_setting(k, std = std), .std_setting(k, std = b))) return(TRUE)
  }
  FALSE
}

# A YAML file's top-level `key:` line set to `value` (a quoted text); the
# key added after the first line when the file has none.  The rest of the
# text as it is.
.yml_top_set <- function(txt, key, value) {
  line <- paste0(key, ": ", encodeString(value, quote = "\""))
  m <- regexpr(paste0("(^|\n)", key, ":[^\r\n]*"), txt, perl = TRUE)
  if (m < 0L) return(sub("\n", paste0("\n", line, "\n"), txt, fixed = TRUE))
  hit <- regmatches(txt, m)
  regmatches(txt, m) <- paste0(if (startsWith(hit, "\n")) "\n" else "", line)
  txt
}

# The base series copied into the folder `to` (made): series.yml, named
# `name`, and every template, byte for byte
.company_series_copy_base <- function(from, to, name) {
  src <- tflspec::tfl_series_dir(from)
  dir.create(file.path(to, "templates"), recursive = TRUE, showWarnings = FALSE)
  f <- file.path(src, "series.yml")
  txt <- rawToChar(readBin(f, "raw", file.size(f)))
  Encoding(txt) <- "UTF-8"
  txt <- .yml_top_set(txt, "name", name)
  txt <- .yml_top_set(txt, "label", paste0("Company standards (from ", from, ")"))
  writeBin(charToRaw(enc2utf8(txt)), file.path(to, "series.yml"))
  tpl <- list.files(file.path(src, "templates"), "[.]yml$", full.names = TRUE)
  if (!length(tpl)) stop("The series ", from, " has no templates (", src, ").", call. = FALSE)
  ok <- file.copy(tpl, file.path(to, "templates"), overwrite = TRUE)
  if (!all(ok)) stop("Could not copy the templates of ", from, " (", src, ").", call. = FALSE)
  invisible(to)
}

# tflspec's not_converted as one message (none: nothing said)
.company_not_converted_say <- function(nc, name) {
  if (!is.data.frame(nc) || !nrow(nc)) return(invisible())
  # (tflspec's shape: sheet, item, reason)
  cols <- intersect(c("sheet", "item", "reason"), names(nc))
  if (!length(cols)) cols <- names(nc)
  lines <- apply(nc[cols], 1L, function(r) paste(paste0(cols, ": ", r), collapse = ", "))
  message("The company series ", name, " was made; not converted (", nrow(nc), "):\n  ",
          paste(lines, collapse = "\n  "))
  invisible()
}

#' Make the company series from the company standards
#'
#' The company standards' look -- the workbook's `default_<sheet>` rows
#' (header, footer, page, cells, layout, columns ...) and its font -- as a
#' template series in the company standard folder,
#' `<home>/standards/series/<name>/` (`series.yml` and `templates/`, as a
#' study's copy is laid out).  It starts as a copy of the series `from`;
#' then `tflspec::tfl_series_look_from_sheets()` writes the rows into it
#' (the page into `standard.yml`, the table cards into `standard_table.yml`),
#' and what it could not convert is said.  A new study made from these
#' standards copies this series ([create_study()]).
#'
#' This is a one-time migration.  The company standard's source is its
#' folder (YAML), the workbook only a view of it: once made, the company
#' series is the source of the company's look and is edited as a series
#' (its `templates/` and `series.yml`), not through the workbook.  Nothing
#' makes it again from the workbook by itself: [create_study()] and
#' [add_standard_defaults()] use the series that is there and convert the
#' workbook only when the company standard folder has no series yet.  A
#' series already there is kept as it is; `overwrite = TRUE` is an explicit
#' re-conversion from the workbook, which replaces the series' edits (the
#' one before is kept as `<name>.prev`).
#'
#' @param name The company series' name (lower-case letters, digits and
#'   `_`): the company's choice.
#' @param from The series it starts as a copy of.
#' @param overwrite Convert the workbook again when the series is there.
#' @param home tflplanner's home.
#' @return Invisibly, a list: `name`, `path`, `made` (`FALSE`: it was
#'   there and kept) and `not_converted` (tflspec's).
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' if ("tfl_series_look_from_sheets" %in% getNamespaceExports("tflspec")) {
#'   r <- make_company_series()
#'   list.files(r$path, recursive = TRUE)
#' }
#' options(old)
#' @export
make_company_series <- function(name = "company_v1", from = .company_series_base,
                                overwrite = FALSE, home = tflplanner_home()) {
  fn <- "make_company_series()"
  .copy_check_name(name, fn)
  .copy_check_name(from, fn)
  if (identical(name, from)) {
    stop(fn, ": the company series needs a name of its own, not ", from, ".", call. = FALSE)
  }
  root <- .home_series_dir(home)
  to <- file.path(root, name)
  if (file.exists(file.path(to, "series.yml")) && !isTRUE(overwrite)) {
    return(invisible(list(name = name, path = normalizePath(to, "/"), made = FALSE,
                          not_converted = NULL)))
  }
  look <- .tflspec_export("tfl_series_look_from_sheets", "the company series")
  std <- company_standards(home)
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  # made beside it under a name no lister reads, put in place when done
  tmp <- tempfile(paste0(".", name, "-"), root)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  .company_series_copy_base(from, tmp, name)
  res <- look(.company_look_sheets(std), tmp)
  if (dir.exists(to)) {
    prev <- paste0(to, ".prev")
    unlink(prev, recursive = TRUE)
    if (!isTRUE(file.rename(to, prev))) {
      stop(fn, ": the series ", to, " could not be moved aside (is a file in it open?).",
           call. = FALSE)
    }
  }
  if (!isTRUE(file.rename(tmp, to))) {
    stop(fn, ": the new series could not be put in place: ", to, ".", call. = FALSE)
  }
  nc <- if (is.list(res)) res$not_converted
  .company_not_converted_say(nc, name)
  invisible(list(name = name, path = normalizePath(to, "/"), made = TRUE,
                 not_converted = nc))
}

# The series in the company standard folder (.home_series_dir()): each
# folder with a series.yml and a series' name (a `.prev` copy, a folder
# being made, are none), sorted
.company_series_found <- function(home = tflplanner_home()) {
  root <- .home_series_dir(home)
  if (!dir.exists(root)) return(character())
  s <- sort(list.dirs(root, full.names = FALSE, recursive = FALSE))
  s[grepl(.copy_name_re, s) & file.exists(file.path(root, s, "series.yml"))]
}

# The company series a study made from the company standards `std` takes:
# the series found in the company standard folder (the source once made:
# never converted again here, canon 12-01), else, when the workbook has a
# look of its own, the one-time migration (make_company_series() with its
# default name); NULL when there is none to take.  Several found: NULL with
# attribute "several" (their names): which one is the caller's to say.
.company_series_take <- function(std, home = tflplanner_home()) {
  found <- .company_series_found(home)
  if (length(found) == 1L) return(found)
  if (length(found) > 1L) return(structure(character(), several = found))
  if (!file.exists(.standards_file(home)) || !.company_has_look(std)) return(NULL)
  make_company_series(home = home)$name
}

# The series a new study made from the company standards `std` copies
# (create_study(), no planner): when `series` is the company series' base,
# the company series instead (.company_series_take(); a message says it);
# else `series` as asked.  Several series in the company standard folder:
# a stop asking for the one (create_study(series = )).  OPEN-6: a
# transition step, so the company look keeps reaching a new study as the
# old path's rows did.
.study_series_choice <- function(series, std, home = tflplanner_home()) {
  if (!identical(series, .company_series_base)) return(series)
  name <- .company_series_take(std, home)
  several <- attr(name, "several")
  if (length(several)) {
    stop("The company standard folder has several series (", paste(several, collapse = ", "),
         "): name the one the study copies, create_study(series = ).", call. = FALSE)
  }
  if (!length(name)) return(series)
  message("The study copies the company series ", name, " (",
          file.path(.home_series_dir(home), name), ") instead of ", series, ".")
  name
}

# add_standard_defaults()'s look (OPEN-8): a planner of a study folder that
# copies no series gets the company series copied in (its `series` set);
# a study that copies one keeps it, the company series' name (or names) in
# attribute `look` (its look is its copy; a second series is the series
# card's step).  `added` gets "series" when copied.  The series is the one
# found, else the one-time migration (.company_series_take()).
.std_series_into_study <- function(x, home = tflplanner_home()) {
  dir <- x$spec$study$dir
  if (!is.character(dir) || length(dir) != 1L || is.na(dir) || !dir.exists(dir) ||
      .spec_is_view_dir(dir)) {
    return(x)
  }
  have <- .study_series_copy_of(x)$series
  found <- .company_series_found(home)
  if (length(have) || length(found) > 1L) {
    if (any(found %in% have)) return(x)
    look <- found
    # (none made yet: the name the migration would give it; nothing made here)
    if (!length(look) && file.exists(.standards_file(home)) &&
        .company_has_look(company_standards(home))) {
      look <- eval(formals(make_company_series)$name)
    }
    if (length(look)) attr(x, "look") <- look
    return(x)
  }
  name <- .company_series_take(company_standards(home), home)
  if (!length(name)) return(x)
  tfl_copy_templates(dir, series = name, dir = .home_series_dir(home))
  x$series <- name
  attr(x, "added") <- c(attr(x, "added"), "series")
  x
}
