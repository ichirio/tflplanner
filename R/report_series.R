# The series a report belongs to.  A study may copy several series
# (spec/series/<series>/) and has no main one (canon 12-04): what belongs
# to a report -- its page styles, its cells, the code templates of its
# program -- is its own template's series'; what no report says is asked of
# the study only when it copies one series, else it stops naming them.

# The series a report is of, one name: the one its template names
# (`tflspec_v1/t_summary`), else -- no report given, or a template that
# names none -- the study's only series (.planner_series()); a stop when the
# study copies several
.report_series <- function(p, output_id = NULL) {
  own <- if (!is.null(output_id)) .output_series(.spec_output(p, output_id))
  own %||% .only_series(.planner_series(p)$series, output_id)
}

# The series a report's object names (`o`, a tfl_output; NULL: it names none)
.output_series <- function(o) if (!is.null(o)) .tflspec_fn(".report_named_series")(o)

# The one of a study's series, a stop naming them when there are several
.only_series <- function(series, output_id = NULL) {
  if (length(series) < 2L) return(series)
  stop(structure(class = c("tflplanner_several_series", "error", "condition"), list(
    message = sprintf(paste("The study has several series (%s), and none is its main one: %s."),
                      paste(series, collapse = ", "),
                      if (is.null(output_id)) "this is asked of one report, by its template's series" else
                        sprintf("name the template of %s with its series (<series>/<template>)", output_id)),
    call = NULL)))
}
