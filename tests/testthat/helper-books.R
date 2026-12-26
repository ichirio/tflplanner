# Workbooks in the tests: tflplanner reads none (its study is the YAML spec).
#
# books_planner(): tflspec's example workbooks (extdata/ard-spec) as a
# planner -- the sheets tflspec's reader gives, the report list every sheet
# names -- the fixture of the tests of the sheets' view.
books_planner <- function(paths = NULL) {
  paths <- paths %||% file.path(system.file("extdata", "ard-spec", package = "tflspec"),
                                c("report.xlsx", "study.xlsx"))
  p <- .planner_from_sheets(tflspec::tfl_read_table_spec(paths))
  attr(p, "old_data_code") <- NULL
  .renamed_outputs(p)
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
