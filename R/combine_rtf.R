# The file part of combining a run's reports into one RTF (spec 5-7): the
# run's RTF files matched to the study's reports, and the combined file
# written with rtfreporter::assemble_rtf().  Which reports, in what order and
# with what TOC line is the SPEC's: tflspec::tfl_combine_rows().

# The study's reports combined: `spec` (the study's folder or the study
# read), `rtf_dir` (a folder of RTFs, or the files); the rest as
# combine_batch()'s.  With no `output_file` nothing is written and `rows`
# lists the reports.  Invisibly: file, rows (every report, in the combined
# file's order: output_id, number, title, toc, rtf -- NA when none -- and
# in_set), included (output_id, number, title, toc, rtf) and missing
# (output_id, number, title); the last two NULL when nothing is written.
.combine_rtf <- function(spec, rtf_dir, set = NULL, output_file = NULL, overwrite = FALSE,
                         output_ids = NULL, cover = NULL, toc = TRUE,
                         toc_title = "Table of Contents",
                         book_page = "Page {AUTO_PAGE} of {AUTO_TOTAL_PAGES}",
                         fn = "combine_batch()") {
  stop_ <- function(...) stop(fn, ": ", ..., call. = FALSE)
  one_string <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
  if (!is.null(output_file) && (!one_string(output_file) || !nzchar(output_file))) {
    stop_("`output_file` is the combined RTF's path, a single string ",
          "(NULL: nothing written, the reports listed).")
  }
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    stop_("`overwrite` is TRUE or FALSE.")
  }
  if (!is.null(output_ids) && (!is.character(output_ids) || !length(output_ids) ||
                               anyNA(output_ids) || !all(nzchar(output_ids)))) {
    stop_("`output_ids` is the ids of the reports to combine, a character ",
          "vector (NULL: every report, in the order of their numbers).")
  }
  if (anyDuplicated(output_ids)) {
    stop_("`output_ids` gives ", paste(unique(output_ids[duplicated(output_ids)]), collapse = ", "),
          " more than once.")
  }
  .combine_rtf_check_opts(cover, toc, toc_title, book_page, stop_)
  rtf <- .combine_rtf_files(rtf_dir, stop_)
  rows <- tflspec::tfl_combine_rows(spec, set = set)
  # each report's RTF: the file its program writes, by name (case aside,
  # as Windows names it)
  rows$rtf <- unname(rtf[match(tolower(rows$file), tolower(basename(rtf)))])
  unknown <- setdiff(output_ids, rows$output_id)
  if (length(unknown)) {
    stop_("`output_ids` names ", length(unknown), " id(s) that are not reports of ",
          "the study: ", paste(unknown, collapse = ", "), ".")
  }
  listed <- rows[c("output_id", "number", "title", "toc", "rtf", "in_set")]
  rownames(listed) <- NULL
  if (is.null(output_file)) {
    return(invisible(list(file = NULL, rows = listed, included = NULL, missing = NULL)))
  }

  # the reports to combine: the set's (or all), in output_ids' order and
  # only those when it is given
  sel <- rows[rows$in_set, , drop = FALSE]
  if (!is.null(output_ids)) {
    sel <- sel[match(intersect(output_ids, sel$output_id), sel$output_id), , drop = FALSE]
    if (!nrow(sel)) {
      stop_("none of `output_ids` (", paste(output_ids, collapse = ", "), ") is in set ", set, ".")
    }
  }
  have <- !is.na(sel$rtf)
  cols <- c("output_id", "number", "title")
  missing <- sel[!have, cols, drop = FALSE]
  included <- sel[have, c(cols, "toc", "rtf"), drop = FALSE]
  rownames(missing) <- NULL
  rownames(included) <- NULL
  if (!is.null(output_ids) && nrow(missing)) {
    stop_(nrow(missing), " report(s) of `output_ids` with no RTF in `rtf_dir`: ",
          paste(sprintf("%s (%s)", missing$output_id, sel$file[!have]), collapse = ", "), ".")
  }
  if (!nrow(included)) {
    stop_("none of the ", nrow(sel), " report(s)", if (!is.null(set)) paste0(" of set ", set),
          " has an RTF in `rtf_dir` (", paste(sel$file, collapse = ", "), ").")
  }
  if (nrow(missing)) {
    message(sprintf("%s: %d report(s) with no RTF left out: %s.", fn, nrow(missing),
                    paste(missing$output_id, collapse = ", ")))
  }
  if (nrow(included) == 1L) {
    # (rtfreporter::assemble_rtf() combines two files or more: one is the
    # file itself)
    if (file.exists(output_file) && !isTRUE(overwrite)) {
      stop_("`output_file` already exists. Set overwrite = TRUE.")
    }
    if (!file.copy(included$rtf, output_file, overwrite = TRUE)) {
      stop_("the RTF could not be copied to ", output_file, ".")
    }
    message(sprintf(paste0("%s: one report has an RTF (%s): copied as it is, with no cover, ",
                           "table of contents or book page number."),
                    fn, included$output_id))
  } else {
    # (the book page only when a file has a slot for it: filling none costs
    # the whole file's lines, for nothing)
    if (!is.null(book_page) && !any(vapply(included$rtf, .rtf_has_book_page_slot, NA))) {
      book_page <- NULL
    }
    rtfreporter::assemble_rtf(included$rtf, output_file, overwrite = overwrite,
                              cover = cover, toc = if (isTRUE(toc)) included$toc,
                              toc_title = toc_title, book_page = book_page)
  }
  invisible(list(file = output_file, rows = listed, included = included, missing = missing))
}

# Does an RTF file reserve a {BOOK_PAGE} slot?  rtfreporter writes the slot
# as the ignorable destination `{\*\rtfreporterbookpage}` (its
# rtf_commands.R, fields$book_page_slot) and assemble_rtf() fills that text
# where it is found; the same text is looked for here.
.rtf_has_book_page_slot <- function(file) {
  n <- file.size(file)
  if (is.na(n) || !n) return(FALSE)
  txt <- readChar(file, n, useBytes = TRUE)
  grepl("{\\*\\rtfreporterbookpage}", txt, fixed = TRUE, useBytes = TRUE)
}

# The options passed on to rtfreporter::assemble_rtf(), checked here too so
# that the one-RTF copy (which does not call it) refuses the same values
.combine_rtf_check_opts <- function(cover, toc, toc_title, book_page, stop_) {
  one_string <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
  if (!is.logical(toc) || length(toc) != 1L || is.na(toc)) stop_("`toc` is TRUE or FALSE.")
  if (!one_string(toc_title)) stop_("`toc_title` is a single string.")
  if (!is.null(book_page) && !one_string(book_page)) stop_("`book_page` is NULL or a single string.")
  fields <- c("title", "subtitle", "date", "version", "meta")
  if (!is.null(cover) && (!is.list(cover) || is.data.frame(cover) ||
                          (length(cover) && (is.null(names(cover)) ||
                                             !all(names(cover) %in% fields))))) {
    stop_("`cover` is NULL or a list of title, subtitle, date and version (and meta).")
  }
  invisible(NULL)
}

# The RTF files: a folder's (its .rtf files) or the files given
.combine_rtf_files <- function(rtf_dir, stop_) {
  if (!is.character(rtf_dir) || !length(rtf_dir) || anyNA(rtf_dir)) {
    stop_("`rtf_dir` is a folder of RTF files, or the RTF files.")
  }
  if (length(rtf_dir) == 1L && dir.exists(rtf_dir)) {
    return(list.files(rtf_dir, "[.]rtf$", ignore.case = TRUE, full.names = TRUE))
  }
  rtf_dir[file.exists(rtf_dir) & !dir.exists(rtf_dir)]
}
