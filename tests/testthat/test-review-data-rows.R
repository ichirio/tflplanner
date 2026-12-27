# The study review's data rules on a data row's `join:` and `levels:`
# (spec 1-10-13 to 1-10-16-2): the columns a join adds, a levels: variable
# the data have not got.  (Moved from tflspec's test-data-rows.R with the
# rules.)  Fictional data only.

# A study of one figure, F-1, whose data rows are `rows`
rvd_rows_study <- function(rows) {
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- tempfile("data-rows-")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  adsl <- data.frame(USUBJID = c("1", "2", "3", "4"), SAFFL = "Y", SEX = c("F", "M", "F", "M"),
                     GRP = c("low", "high", "", "mid"), GRPN = c(1, 3, NA, 2))
  adlb <- data.frame(USUBJID = rep(c("1", "2", "3"), each = 2L), PARAMCD = rep(c("ALT", "AST"), 3L),
                     AVAL = c(10, 20, 11, 21, 12, 22))
  haven::write_xpt(adsl, file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(adlb, file.path(d, "adam", "adlb.xpt"))
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c(paste0("spec_version: ", tflspec:::.spec_version), "study_id: ROWS", "title: ROWS",
               "settings: {output_path: output/tfl, program_dir: programs/tfl, file: '{output_id}.rtf'}",
               "keys: {id: USUBJID}"), file.path(d, "study.yml"))
  writeLines(c("datasets:", "  - {dataset: ADSL, level: ADaM, path: adam/adsl.xpt}",
               "  - {dataset: ADLB, level: ADaM, path: adam/adlb.xpt}",
               "populations:", "  - {id: SAF, dataset: ADSL, where: !r 'SAFFL == \"Y\"', label: Safety}"),
             file.path(d, "spec", "data.yml"))
  copy_series_templates(d, series = "tflspec_v1")
  writeLines(c("id: F-1", "kind: figure", "label: Rows",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
               "data:", rows,
               "analysis:", "  - {id: SEX, method: categorical, data: adsl_sub, variables: [SEX]}",
               "content:", "  - ggplot: {data: !r adsl_sub}", "  - geom_bar: {mapping: {x: SEX}}"),
             file.path(d, "spec", "outputs", "F-1.yml"))
  d
}

rvd_alt <- c("  - {id: alt, from: ADLB, where: PARAMCD == \"ALT\"}")
rvd_sub <- function(...) c("  - id: adsl_sub", "    from: ADSL", "    population: SAF", ...)

test_that("SR1195 SR1199: the review knows the columns a join adds, and names a levels: variable there is not", {
  skip_on_cran()
  rv <- function(...) {
    d <- rvd_rows_study(c(rvd_alt, rvd_sub(...)))
    on.exit(unlink(d, recursive = TRUE), add = TRUE)
    st <- tflspec::tfl_read_study_spec(d)
    facts <- tfl_data_facts(list(ADSL = data.frame(USUBJID = "1", SAFFL = "Y", SEX = "F", GRP = "a", GRPN = 1),
                                 ADLB = data.frame(USUBJID = "1", PARAMCD = "ALT", AVAL = 1)))
    r <- as.data.frame(.rvd(ard = tflspec:::.ard_spec_of_study(st)$spec, facts = facts))
    r[r$rule %in% c("A01", "A02"), , drop = FALSE]
  }
  expect_identical(nrow(rv("    join: {data: alt, vars: {ALT: AVAL}}", "    arrange: [ALT]", "    keep: [ALT, SEX]")), 0L)
  expect_match(paste(rv("    levels: {SXE: [M, F]}")$message, collapse = " "), "SXE")
})
