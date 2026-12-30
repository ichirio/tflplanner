# Workbooks in the tests: tflplanner reads none (its study is the YAML spec).
#
# books_planner(): tflspec's example workbooks (extdata/ard-spec) as a
# planner -- the sheets tflspec's reader gives, the report list every sheet
# names -- the fixture of the tests of the sheets' view.
books_planner <- function(paths = NULL) {
  paths <- paths %||% file.path(system.file("extdata", "ard-spec", package = "tflspec"),
                                c("report.xlsx", "study.xlsx"))
  sp <- tflspec::tfl_read_table_spec(paths)
  # (the report list given: the fixture stays the view of the rows, no spec)
  v <- .empty_view()
  for (s in names(v$sheets)) v$sheets[[s]] <- .normalize_sheet(sp[[s]], s)
  p <- .planner_from_sheets(sp, data.frame(output_id = output_ids(v)))
  attr(p, "old_data_code") <- NULL
  .renamed_outputs(p)
}

# books_study_planner(): the books' reports as a study holds them.  The
# workbooks' study rows of the look (cells, header, footer ...) are no study's
# -- the sheets hold reports only, tflspec#1078, and a study's look is its
# copy of its series --; the study rows kept are the tokens, the decimals, the
# code lists and the report sheet's settings (.study_row_sheets).  The study's
# tokens: the sample standard's COMPANY and STATUS, which the header of the
# test series' standard page says (a token with no value stops the program)
books_study_planner <- function() {
  p <- books_planner()
  for (sh in intersect(c(table_sheets(), report_sheets()), names(p$sheets))) {
    x <- p$sheets[[sh]]
    if (!is.data.frame(x) || !nrow(x) || is.null(x$output_id)) next
    st <- is.na(x$output_id) | !nzchar(x$output_id)
    if (!any(st)) next
    if (identical(sh, "report")) {
      for (cn in setdiff(names(x), c("output_id", "note", .study_report_cols))) x[[cn]][st] <- NA
    } else if (!sh %in% c(.study_row_sheets, "codelists")) {
      x <- x[!st, , drop = FALSE]
      rownames(x) <- NULL
    }
    p$sheets[[sh]] <- x
  }
  rows_planner(with_sample_tokens(p))
}

# old_books_write(): a planner as the two workbooks of an earlier tflplanner
# (spec/table_spec.xlsx, spec/report_spec.xlsx with its _tflplanner sheet),
# what the import converts with tflspec::tfl_convert_sheets_to_yaml()
old_books_write <- function(p, dir) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  book <- function(sp, file, extra = list()) {
    sh <- c(Filter(function(d) is.data.frame(d) && nrow(d) > 0L, unclass(sp)), extra)
    wb <- openxlsx::createWorkbook()
    for (s in names(sh)) {
      openxlsx::addWorksheet(wb, s)
      openxlsx::writeData(wb, s, sh[[s]], keepNA = FALSE)
    }
    openxlsx::saveWorkbook(wb, file.path(dir, file), overwrite = TRUE)
  }
  book(.spec_object(p, table_sheets(), .study_keys$table), .table_file)
  o <- p$outputs[names(.empty_outputs())]
  o$setup_code <- rep(NA_character_, nrow(o))
  meta <- rbind(data.frame(output_id = NA_character_, description = "(every report)",
                           setup_code = p$setup, process_code = NA_character_,
                           section = NA_character_, population = NA_character_,
                           datasets = NA_character_, batches = NA_character_,
                           stringsAsFactors = FALSE), o)
  book(.spec_object(p, report_sheets(), .study_keys$report), .report_file,
       stats::setNames(list(meta), .planner_sheet))
  invisible(file.path(dir, c(.table_file, .report_file)))
}
