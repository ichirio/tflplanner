# The warnings of tflspec's check: each of the sentences has its Japanese, with the same slots
# (the checks' own template and values come with the row; the app translates the template)

.slots <- function(x) {
  m <- regmatches(x, gregexpr("%([0-9]+[$])?[.0-9]*[sd]", x))[[1L]]
  # (a slot written `%2$s` or `%s`: the places 1, 2, ... in the order of writing for the plain ones)
  n <- 0L
  sort(unique(vapply(m, function(z) {
    k <- regmatches(z, regexec("^%([0-9]+)[$]", z))[[1L]]
    if (length(k)) as.integer(k[2L]) else { n <<- n + 1L; n }
  }, 1L)))
}

test_that("every sentence of the check's warnings has its Japanese, with the same slots", {
  skip_if_not_installed("tflspec")
  ts <- asNamespace("tflspec")
  en <- c(get(".check_sentences", ts), K42 = get(".nc_template_cond", ts), K44 = get(".nc_template_own", ts))
  expect_gte(length(en), 12L)
  for (k in names(en)) {
    ja <- tr(en[[k]], "ja")
    expect_false(identical(ja, en[[k]]), info = paste(k, "has no Japanese"))
    expect_identical(.slots(ja), .slots(en[[k]]), info = k)
  }
})

test_that("a Japanese sentence fills with the values of its row, with no warning", {
  skip_if_not_installed("tflspec")
  en <- get(".check_sentences", asNamespace("tflspec"))
  args <- list(
    K40 = c("adlb_sub", "t_lab_shift", "filter(ANL01FL == \"Y\")"),
    K41_set = c("SAF", "adlb_all", "SAF2", "SAF", "adlb_all", "adlb_saf"),
    K41_all = c("SAF", "adlb_all", "SAF", "adlb_all", "adlb_saf"),
    partner_none = c("ADLB", "AVISIT", "AVISITN", "AVISITN"),
    partner_value = c("ADLB", "AVISIT", "AVISITN", "Week 2", "AVISITN"),
    partner_number = c("ADLB", "AVISIT", "AVISITN", "4", "AVISITN"),
    n_records_group = c("2", "6", "s", "Drug X", "12", "8", "USUBJID", "TRT01A"),
    n_records_rows = c("2", "6", "s", "12", "8", "USUBJID", "none"),
    n_records_group_over = c("2", "6", "s", "Drug X", "12", "8", "USUBJID", "TRT01A", "adsl_sub"),
    n_records_rows_over = c("2", "6", "s", "12", "8", "USUBJID", "none", "adsl_sub"),
    n_own_rows = c("adae_top", "adsl_all"),
    K36 = c("SEX == \"U\"", "SEX", "\"U\"", "\"F\", \"M\""),
    K36_more = c("SEX == \"U\"", "SEX", "\"U\"", "\"F\", \"M\", \"A\", \"B\", \"C\""),
    reads_all = c("adae_rows", "ADAE", "adsl_saf", "adsl_saf"),
    K37 = c("T-1: data adae_rows", "AESERR", "ADAE", "AESERR == \"Y\""),
    K37_near = c("T-1: data adae_rows", "AESERR", "ADAE", "AESERR == \"Y\"", "AESER"),
    K38 = c("T-1: data adae_rows", "AESER", "ADAE", "AESER"),
    K39 = c("T-1", "where", "TRTEMFL == \"Y\"", "`TRTEMFL`", "where"),
    K31_unlisted = c("RACE", "\"ASIAN\"", "RACE"),
    K31_unlisted_more = c("RACE", "\"A\", \"B\", \"C\", \"D\", \"E\"", "RACE"),
    K31_none = c("RACE", "RACE", "\"ASIAN\""),
    K31_none_more = c("RACE", "RACE", "\"A\", \"B\", \"C\", \"D\", \"E\""),
    param_texts = c("ALT", "2", "ADLB", "Alanine Aminotransferase (U/L); ALT (U/L)"),
    param_same = c("ALT, ALTL", "Alanine Aminotransferase (U/L)", "ADLB"),
    no_set_listing = character(), no_set_figure = character(),
    toc_only = c("SAF", "SAF"),
    no_step = c("tflspec_v1/t_summary", "digits", "data, analysis, content, page"),
    odd_step = c("tflspec_v1/t_summary", "digits", "contents", "data, analysis, content, page"))
  # (a group with no record: one sentence for each ending, and one more naming the value)
  for (k in grep("^group_gone_", names(en), value = TRUE)) {
    args[[k]] <- c("Drug Z", "TRT01A", "41", "s", if (grepl("_slip$", k)) c("TRT01A", "\"Drug A 10mg\""))
  }
  expect_setequal(names(args), names(en))
  for (k in names(en)) {
    ja <- tr(en[[k]], "ja")
    expect_no_warning(out <- do.call(sprintf, c(list(ja), as.list(args[[k]]))))
    expect_false(grepl("%", out, fixed = TRUE), info = k)
  }
  # the cap's second form says "など", not a count
  expect_match(do.call(sprintf, c(list(tr(en[["K36_more"]], "ja")), as.list(args$K36_more))), "などです")
  # a group, never a subject, is named in the example
  expect_match(do.call(sprintf, c(list(tr(en[["n_records_group"]], "ja")), as.list(args$n_records_group))),
               "Drug X は 8 名に 12 レコード", fixed = TRUE)
})
