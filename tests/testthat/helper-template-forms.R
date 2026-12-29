# The defaults of the templates that were registered as variants (km_survival,
# km_cumulative, ae_soc_pt, ae_ser_soc_pt, ae_disc_soc_pt), which a report now
# writes itself: its own arguments win over them.  A test that needs one of the
# old forms takes the template `km` / `hierarchical` with these arguments.
.form_args <- function(defaults, ...) {
  utils::modifyList(defaults, list(...), keep.null = TRUE)
}

km_survival_args <- function(...) {
  .form_args(list(y_type = "survival", median_line = TRUE, risk_table = TRUE, ci = "none",
                  pvalue = TRUE, censor_marks = TRUE, legend = "inside"), ...)
}

km_cumulative_args <- function(...) {
  .form_args(list(y_type = "risk", y_percent = TRUE, ci = "bars", risk_table = TRUE,
                  median_line = FALSE, pvalue = TRUE, censor_marks = FALSE,
                  legend = "bottom"), ...)
}

ae_soc_args <- function(...) {
  .form_args(list(hierarchy = c("AEBODSYS", "AEDECOD"), where = "TRTEMFL == \"Y\"",
                  any_row = TRUE, any_row_label = "Any TEAE"), ...)
}

ae_ser_args <- function(...) {
  .form_args(ae_soc_args(where = "TRTEMFL == \"Y\" & AESER == \"Y\"",
                         any_row_label = "Any SAE"), ...)
}

ae_disc_args <- function(...) {
  .form_args(ae_soc_args(where = "TRTEMFL == \"Y\" & AEACN == \"DRUG WITHDRAWN\"",
                         any_row_label = "Subjects with at least one AE leading to treatment discontinuation"), ...)
}

# a figure report's `template:` of the km layout written as one of the
# removed forms ("km_survival" or "km_cumulative"), its arguments added
km_form_template <- function(form = c("km_survival", "km_cumulative"), ...) {
  form <- match.arg(form)
  list(name = "km", args = if (form == "km_survival") km_survival_args(...) else km_cumulative_args(...))
}

# A list field of columns (type list, several, its first field `vars`): the
# columns widget's (.tpl_is_columns()).  l_records declares its columns as a
# table; a series template that declares them so gets this field -- here a
# mock of l_records with it
.cols_prm <- function() structure(list(
  name = "columns", type = "list", multiple = TRUE, required = TRUE, doc = "The columns",
  fields = c("vars", "label", "width", "collapse_repeats")), class = "tfl_param")
local_cols_listing <- function(env = parent.frame()) {
  orig <- .tpl_params
  testthat::local_mocked_bindings(.tpl_params = function(name) {
    p <- orig(name)
    # (in the step its definition says, as every parameter has it)
    if (identical(name, "tflspec_v1/l_records")) {
      p$columns <- utils::modifyList(.cols_prm(), list(arg_step = p$columns$arg_step))
    }
    p
  }, .package = "tflplanner", .env = env)
}
