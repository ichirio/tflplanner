# What the bundled templates' own rules (`check:` in tflspec_v1) say when they
# refuse the arguments: tflspec's sentences word for word, a "{name}" in one
# as %s, so that .error_view() says each in the app's language.  A rule of a
# company's own template is shown as it is written there.  A test asks
# for a line here, and its Japanese in inst/i18n/strings/template_rules.csv,
# for every rule the installed series has (test-template-rules.R).
.tpl_rule_texts <- c(
  "needs ref_group for hr and hr_ci: give the control group, one of the values of %s.",
  "compare needs ref_group: give the control group, one of the values of %s.",
  "quadrant_labels name the four areas the reference lines make: write one ref_x and one ref_y.",
  "by_break: block needs exactly one `by` variable; got %s.",
  "by_heading is not used with by_break: block (a block has no page name).",
  paste0("ref_group takes one by variable: the difference is between two groups of it. With several ",
         "by variables there is no such pair; give one, or leave ref_group out."),
  "compare needs ref_group, the control group the difference is taken from.",
  "ref_group (the risk difference) and worst_var are two layouts of the columns; give one of them.",
  "sort_column picks the count of the frequency order; it is not used with sort_by levels.",
  "event_count and worst_var are two layouts of the columns; give one of them.",
  "event_count and ref_group (the risk difference) are two layouts of the columns; give one of them.",
  "odds_ratio needs ref_group: give the control group, one of the values of %s.",
  "pvalue needs ref_group: give the control group, one of the values of %s.",
  "test: cmh needs strata, the variables the test is stratified by; without strata, use chisq.",
  "strata is used by the Cochran-Mantel-Haenszel test only: write test: cmh, or leave strata out.",
  "strata is used by the p-value only: add pvalue to stats, or leave strata out.",
  "Give continuous or categorical (or both): the variables of the rows.",
  "needs ref_group for pvalue: give the control group, one of the values of %s.",
  "hr needs ref_group: give the control group, one of the values of %s, or take hr out of stats.",
  "rate needs times: give the times, such as [6, 12], or take rate out of stats.",
  "diff needs ref_group: give the control group, one of the values of %s.",
  "min_diff is a risk difference: write ref_group, the control group the difference is taken from.",
  "sort_column picks the count of the frequency order; it is not used with sort_by levels or risk_diff.",
  paste0("sort_by risk_diff orders the rows by the risk difference: write ref_group, the control ",
         "group the difference is taken from."),
  "row_var and events are two sources of the rows; give one of them, not both.",
  paste0("Give the rows' source: row_var (a variable whose values are the rows) or events ",
         "(the rows as conditions); one of them."))
