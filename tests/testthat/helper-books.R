# Workbooks in the tests: tflplanner reads none (its study is the YAML spec).
#
# books_planner(): tflspec's example workbooks (extdata/ard-spec) as a planner: the spec
# tflspec's converter makes of the sheets its reader gives
books_planner <- function(paths = NULL, edit = identity) {
  paths <- paths %||% file.path(system.file("extdata", "ard-spec", package = "tflspec"),
                                c("report.xlsx", "study.xlsx"))
  sp <- unclass(edit(tflspec::tfl_read_table_spec(paths)))
  sheets <- Filter(function(d) is.data.frame(d) && nrow(d) > 0L, sp)
  ids <- unique(unlist(lapply(sheets, `[[`, "output_id")))
  ids <- ids[!is.na(ids) & nzchar(ids) & !startsWith(ids, "@")]
  o <- .empty_outputs()[rep(NA_integer_, length(ids)), ]
  o$output_id <- ids
  o$setup_code <- rep(NA_character_, nrow(o))
  dir <- withr::local_tempdir()
  root <- .series_copy_root(dir)
  dir.create(root, recursive = TRUE)
  s <- .planner_series(new_planner())
  file.copy(s$from, root, recursive = TRUE)
  tflspec::tfl_yaml_from_sheets(list(table = sp, planner = o, study = list()), dir, overwrite = TRUE, series = s$series)
  .spec_of_fields(.planner_with(.spec_load(.spec_view_dir(dir))), list())
}

# books_study_planner(): the books' reports as a study holds them.  The
# workbooks' study rows of the look (cells, header, footer ...) are no study's
# -- the sheets hold reports only, tflspec#1078, and a study's look is its
# copy of its series --; the study rows kept are the tokens, the decimals, the
# code lists and the report sheet's settings (.study_row_sheets).  The study's
# tokens: the sample standard's COMPANY and STATUS, which the header of the
# test series' standard page says (a token with no value stops the program)
books_study_planner <- function() {
  # (the sheets as read, before they are a planner's: what a study holds)
  held <- function(sp) {
    for (sh in intersect(c(table_sheets(), report_sheets()), names(sp))) {
      x <- sp[[sh]]
      if (!is.data.frame(x) || !nrow(x) || is.null(x$output_id)) next
      st <- is.na(x$output_id) | !nzchar(x$output_id)
      if (!any(st)) next
      if (identical(sh, "report")) {
        for (cn in setdiff(names(x), c("output_id", "note", .study_report_cols))) x[[cn]][st] <- NA
      } else if (!sh %in% c(.study_row_sheets, "codelists")) {
        x <- x[!st, , drop = FALSE]
        rownames(x) <- NULL
      }
      sp[[sh]] <- x
    }
    sp
  }
  with_sample_tokens(books_planner(edit = held))
}

# old_books_write(): a planner as the two workbooks of an earlier tflplanner
# (spec/table_spec.xlsx, spec/report_spec.xlsx with its _tflplanner sheet),
# what the import converts with tflspec::tfl_convert_sheets_to_yaml(); `sheets`: report
# sheets in place of the planner's
old_books_write <- function(p, dir, sheets = list()) {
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
  report <- .spec_object(p, report_sheets(), .study_keys$report)
  report[names(sheets)] <- sheets
  o <- p$outputs[names(.empty_outputs())]
  o$setup_code <- rep(NA_character_, nrow(o))
  meta <- rbind(data.frame(output_id = NA_character_, description = "(every report)",
                           setup_code = p$setup, process_code = NA_character_,
                           section = NA_character_, population = NA_character_,
                           datasets = NA_character_, batches = NA_character_,
                           stringsAsFactors = FALSE), o)
  book(report, .report_file,
       stats::setNames(list(meta), .planner_sheet))
  invisible(file.path(dir, c(.table_file, .report_file)))
}
