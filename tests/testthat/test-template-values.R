# A template of the series with no value in the test's list (helper-template-values.R)
# goes red here, in seconds and on CI, not only in the long official run
# (test-e2e-programs.R, Linux).  The message names the template and the argument.

test_that("every template the official run takes has the values its report needs", {
  skip_on_cran()
  home <- local_home()
  st <- e2e_study("TPL-ALL", c("adsl", "adae", "adlb", "adtte", "adrs", "advs", "adex", "adtr"), home)
  cases <- template_value_cases(st$path, st$data)
  expect_gt(length(cases), 10L)
  for (cs in cases) {
    report <- list(spec_version = 3, id = cs$id, kind = cs$kind, label = cs$short,
                   template = c(list(name = cs$name), cs$args))
    msg <- tryCatch({
      suppressMessages(tflspec::tfl_template_resolve(report, study = st$path))
      NULL
    }, error = function(e) conditionMessage(e))
    expect_null(msg, info = paste0("template ", cs$name, " gets no report from the test's values: ",
                                   "add them to helper-template-values.R. ", msg))
  }
})
