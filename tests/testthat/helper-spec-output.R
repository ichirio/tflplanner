# Test-only: a report on its kind's style of the package's series (P12).
# Every report names a template (canon 12-01 :520); a report written as its
# own code names its kind's page and look (tflspec:::.kind_style()).  `...` are tfl_output()'s
# other arguments (the id first); `template` another template.
#   spec_output("table", "T-1", content = list(...))
spec_output <- function(kind, ..., template = list(name = paste0("tflspec_v1/", tflspec:::.kind_style(kind)))) {
  tflspec::tfl_output(..., kind = kind, template = template)
}
