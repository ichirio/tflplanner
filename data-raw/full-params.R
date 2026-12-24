# Writes every report that is on a series template in full: all the template's
# arguments, with their values, so that the cards show them
# (tflspec::tfl_report_params(params = "full")).  A report whose content is code
# comes back unchanged.  Used by make-sample-study.R --migrate, last, after the header
# form and the argument names are converted and the series copy holds its own
# settings (the reports then carry those values as their own).
# full_params(<study folder>) returns the ids written, invisibly.
full_params <- function(study) {
  spec <- tflspec::tfl_read_study_spec(study)
  done <- character()
  for (f in list.files(file.path(study, "spec", "outputs"), "[.]yml$", full.names = TRUE)) {
    o <- tflspec::tfl_read_output(f)
    if (is.null(o$template) || is.null(o$template$name)) next
    b <- tflspec::tfl_report_params(o, spec, params = "full", sample = FALSE)
    tflspec::tfl_write_output(b, f)
    done <- c(done, sub("[.]yml$", "", basename(f)))
  }
  invisible(done)
}
