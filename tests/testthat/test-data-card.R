# The data step's card (R/data_card.R, 3-6-6 to 3-6-6-3): drawn from
# tflspec's map of a template's data rows (tflspec#1383), here a made-up one

dcard_map <- function() {
  row <- function(row_id, kind, field, text, params = character(), edit = "fixed", via = NA_character_)
    data.frame(row_id = row_id, kind = kind, field = field, text = text, params = I(list(params)),
               edit = edit, via = via, stringsAsFactors = FALSE)
  m <- rbind(
    row("adsl_sub", "subject", "id", "adsl_sub"),
    row("adsl_sub", "subject", "population", "{population}", "population", "param"),
    row("adtte_sub", "records", "id", "adtte_sub"),
    row("adtte_sub", "records", "then", "{rec_then}", "time_unit", via = "rec_then <- time_unit"),
    row("adtte_sub", "records", "subjects_in", "adsl_sub"),
    row("adtte_sub", "records", "where", 'PARAMCD == "{param}"', "param", "part"),
    row("adtte_sub", "records", "where", "{where}", "where", "param"),
    row("adtte_sub", "records", "add", "{by}", "by", "param"),
    row("adtte_sub", "records", "when", "{has_cmp}", "has_cmp", "param"),
    row("adtte_cmp", "records", "id", "adtte_cmp"),
    row("adtte_cmp", "records", "where", "{rec_where}", c("where", "param"), "part", via = "rec_where"),
    row("adtte_cmp", "records", "then", "dplyr::mutate({by} = {cmp_groups})", c("by", "ref_group"), "part",
        via = "cmp_groups"))
  m$order <- seq_len(nrow(m))
  m
}

dcard_html <- function(own = NULL, over = function(row, field) NULL) {
  vals <- list(population = "ITTFL", param = "OS", where = "", by = "TRT01P", has_cmp = "TRUE")
  as.character(.dcard_ui(dcard_map(), identity, value = function(n) vals[[n]],
                         step_of = function(n) if (n == "by") "ard" else "data",
                         input_id = function(n) paste0("dcp_", n), own = own,
                         own_id = function(r, f) paste0("dco_", r, "_", f), over = over,
                         computed = function(n) if (n == "rec_then") "mutate(AVAL = AVAL / 30.4375)"))
}

test_that("a part's text is split into its fixed bits and its params", {
  b <- .dcard_split('PARAMCD == "{param}" & AVISITN == {visit}')
  expect_identical(vapply(b, function(x) x$text %||% paste0("<", x$param, ">"), ""),
                   c('PARAMCD == "', "<param>", '" & AVISITN == ', "<visit>"))
  expect_identical(.dcard_split("USUBJID"), list(list(text = "USUBJID")))
})

test_that("3-6-6: every row in the map's order, its fields in the rows' order, the first ones shown", {
  h <- dcard_html()
  expect_true(regexpr('data-row="adsl_sub"', h) < regexpr('data-row="adtte_sub"', h))
  # (the records row: subjects_in, where, add shown in that order; then in the fold)
  r <- substring(h, regexpr('data-row="adtte_sub"', h))
  r <- substr(r, 1L, regexpr('data-row="adtte_cmp"', r) - 1L)
  at <- function(f) regexpr(sprintf('data-field="%s"', f), r)
  expect_true(at("id") < at("subjects_in") && at("subjects_in") < at("where") && at("where") < at("add"))
  expect_true(regexpr("<details", r) < at("then"))
  # (a where list: one label, two lines)
  expect_identical(lengths(regmatches(r, gregexpr('data-field="where"', r))), 1L)
})

test_that("3-6-6-1: a param's field edits its value and names it; a part's params in place; another step's param read only", {
  h <- dcard_html()
  expect_match(h, 'id="dcp_population"[^>]*value="ITTFL"|value="ITTFL"[^>]*id="dcp_population"', perl = TRUE)
  expect_match(h, "Template argument population", fixed = TRUE)
  expect_match(h, 'id="dcp_param"', fixed = TRUE)
  expect_match(h, "PARAMCD == \"", fixed = TRUE)
  # (by is the analysis step's: shown, no input here)
  expect_false(grepl('id="dcp_by"', h, fixed = TRUE))
  expect_match(h, "Template argument by, set in step 2 analysis", fixed = TRUE)
  # (a computed value: the code it makes, read only, and what it is made from)
  expect_match(h, "mutate(AVAL = AVAL / 30.4375)", fixed = TRUE)
  expect_false(grepl("{rec_then}", h, fixed = TRUE))
  expect_match(h, "rec_then &lt;- time_unit", fixed = TRUE)
})

test_that("3-6-6-2: a template row's id is an input; a row of the report's own drawn the same, every field an input", {
  own <- data.frame(id = "adae_sev", from = "adae", subjects_in = "adsl_sub", where = "AESEV == 'SEVERE'",
                    stringsAsFactors = FALSE)
  h <- dcard_html(own)
  expect_match(h, 'id="dco_adtte_sub_id"', fixed = TRUE)
  expect_match(h, 'id="dco_adae_sev_where"', fixed = TRUE)
  r <- substring(h, regexpr('data-row="adae_sev"', h))
  expect_match(r, 'data-kind="records"', fixed = TRUE)
  expect_false(grepl("The template's row", r, fixed = TRUE))
})

test_that("a computed value in a field: its params, each an input, and what it is made from; keys with no field left out", {
  h <- dcard_html()
  r <- substring(h, regexpr('data-row="adtte_cmp"', h))
  # (where and param drawn as inputs in adtte_sub already: here read only)
  expect_match(r, "where:", fixed = TRUE)
  expect_match(r, "param:", fixed = TRUE)
  expect_match(r, 'value="OS"[^>]*readonly', perl = TRUE)
  expect_false(grepl('id="dcp_(where|param)"', r, perl = TRUE))
  expect_length(gregexpr('id="dcp_param"', h, fixed = TRUE)[[1L]], 1L)
  expect_false(grepl('id="dcp_rec_where"', r, fixed = TRUE))
  expect_match(r, "Made from the template's arguments: rec_where", fixed = TRUE)
  expect_false(grepl('data-field="when"', h, fixed = TRUE))
})

test_that("a computed value among fixed code: a chip, and only the params the text does not name on their own line", {
  h <- dcard_html()
  r <- substring(h, regexpr('data-row="adtte_cmp"', h))
  r <- substring(r, regexpr('data-field="then"', r))
  expect_match(r, 'rp-dc-comp">cmp_groups<', fixed = TRUE)
  expect_match(r, "ref_group:", fixed = TRUE)
  expect_false(grepl("by:", r, fixed = TRUE))
  expect_match(r, 'value="TRT01P"[^>]*readonly', perl = TRUE)
})

test_that("a template row's fixed field is an input like an own row's; a changed one shows the template's value", {
  h <- dcard_html()
  expect_match(h, 'id="dco_adtte_sub_subjects_in"[^>]*value="adsl_sub"', perl = TRUE)
  expect_false(grepl("The template's value", h, fixed = TRUE))
  h <- dcard_html(over = function(row, field) if (row == "adtte_sub" && field == "subjects_in") "adsl_saf")
  expect_match(h, 'id="dco_adtte_sub_subjects_in"[^>]*value="adsl_saf"', perl = TRUE)
  expect_match(h, "The template's value: adsl_sub", fixed = TRUE)
  # (written back as the template's: no longer shown changed)
  h <- dcard_html(over = function(row, field) if (field == "subjects_in") "adsl_sub")
  expect_false(grepl("The template's value", h, fixed = TRUE))
})

test_that("3-6-6: the data step's card is drawn from the template's own map (f_km)", {
  skip_if_not(exists("tfl_template_data_fields", envir = asNamespace("tflspec"), inherits = FALSE))
  m <- .tpl_data_map("tflspec_v1/f_km")
  skip_if(is.null(m))
  expect_true(all(c("adsl_sub", "adtte_sub") %in% m$row_id))
  h <- as.character(.dcard_ui(m, identity, value = function(n) "", step_of = function(n) "data",
                              input_id = function(n) paste0("p_", n),
                              own_id = function(r, f) paste0("o_", r, "_", f), fixed_ro = TRUE))
  # (each param's input once; a fixed field shown, read only until written over)
  ids <- regmatches(h, gregexpr('id="p_[A-Za-z0-9_.]+"', h))[[1L]]
  expect_false(anyDuplicated(ids) > 0L)
  expect_match(h, 'id="o_adtte_sub_subjects_in"[^>]*readonly|readonly[^>]*id="o_adtte_sub_subjects_in"', perl = TRUE)
  expect_false(grepl('data-field="when"', h, fixed = TRUE))
  expect_null(.tpl_data_map("not-a-series-name"))
})
