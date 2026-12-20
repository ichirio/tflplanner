# The data step of a template report (R/data_card.R, 3-6-6, canon 12-20):
# a card a data row, each field drawn from tflspec's definitions of a
# data: row's keys by its input form and tier; a template row's fields
# hint the template's values, the report writes only what differs.

dc_defs <- function() {
  d <- .dcard_defs()
  testthat::skip_if(is.null(d), "this tflspec has no tfl_arg_defs(fn = \"data\")")
  d
}

# a template's rows as its file writes them, and a report's data:
dc_tpl <- list(
  list(id = "adsl_sub", from = "{from}", population = "{population}", where = "{where}"),
  list(id = "adae_sub", from = "ADAE", subjects_in = "adsl_sub", add = list("{by}"),
       join = list(data = "adsl_sub", vars = list("AGE"))))

dc_html <- function(own = NULL, lang = "en") {
  rows <- .dcard_rows(dc_tpl, own)
  cols <- list(ADSL = c("USUBJID", "AGE", "SEX", "TRT01A"), ADAE = c("USUBJID", "AEDECOD", "AESEV"))
  as.character(.dcard_ui(rows, dc_defs(), function(i) {
    .dcard_sources(rows, i, datasets = c("ADSL", "ADAE"), populations = c("SAF", "ITT"),
                   cols = function(ds) cols[[toupper(ds)]],
                   fill = function(x) .tpl_fill_one(x, list(from = "ADSL")))
  }, lang = lang, template = "tflspec_v1/x"))
}

# a card's HTML alone: from its start to the next card's
dc_card <- function(h, cid) {
  r <- substring(h, regexpr(sprintf('id="%s"', cid), h, fixed = TRUE))
  nxt <- regexpr('class="rp-card[ "]', substring(r, 2L))
  if (nxt > 0L) substr(r, 1L, nxt) else r
}
dc_at <- function(r, cid, key) regexpr(sprintf('data-field="%s__%s"', cid, key), r, fixed = TRUE)

test_that("the rows drawn: the template's in their order, then the report's own; its entries over a template row are no row", {
  own <- list(list(id = "adsl_sub", where = "AGE >= 18"), list(id = "data1", from = "ADSL"),
              tflspec::tfl_unset())
  rows <- .dcard_rows(dc_tpl, own)
  expect_identical(vapply(rows, function(r) r$id, ""), c("adsl_sub", "adae_sub", "data1"))
  expect_identical(vapply(rows, function(r) r$cid, ""), c("tpl_dc1", "tpl_dc2", "tpl_dc3"))
  expect_identical(rows[[1L]]$over, own[[1L]])
  expect_null(rows[[2L]]$over)
  expect_null(rows[[3L]]$tpl)
  expect_identical(.dcard_value(rows[[1L]], "where"), "AGE >= 18")
  expect_identical(.dcard_value(rows[[1L]], "from"), "{from}")
  # (an entry that is no row: kept as written, not a card)
  expect_length(attr(rows, "kept"), 1L)
  # (a data: that is no rows -- a data map, the steps: none drawn from it)
  expect_false(.dcard_is_rows(list(population = "SAF")))
  expect_true(.dcard_is_rows(NULL))
})

test_that("a template report's data step: one card a template row, the template's values as hints", {
  h <- dc_html()
  expect_match(h, 'id="tpl_dc1"', fixed = TRUE)
  expect_match(h, 'id="tpl_dc2"', fixed = TRUE)
  expect_false(grepl('id="tpl_dc3"', h, fixed = TRUE))
  # (the card's label is the row's id; the template's mark)
  c1 <- dc_card(h, "tpl_dc1")
  expect_match(c1, "adsl_sub", fixed = TRUE)
  expect_match(c1, 'data-from="template:tflspec_v1/x"', fixed = TRUE)
  # (a "{param}" value shown as it is, as the hint; no value written)
  expect_match(c1, "{population}", fixed = TRUE)
  expect_match(c1, 'placeholder="{where}"', fixed = TRUE)
  expect_false(grepl('id="tpl_dc1__where"[^>]*value=', c1, perl = TRUE))
  # (a template row's id: read only, and looks it)
  expect_match(c1, '<input[^>]*id="tpl_dc1__id"[^>]*readonly|<input[^>]*readonly[^>]*id="tpl_dc1__id"', perl = TRUE)
  expect_match(c1, '<input[^>]*id="tpl_dc1__id"[^>]*disabled|<input[^>]*disabled[^>]*id="tpl_dc1__id"', perl = TRUE)
  # (a table the field cannot hint: the template's value under it)
  c2 <- dc_card(h, "tpl_dc2")
  expect_match(c2, "The template's value: {\"data\":\"adsl_sub\"", fixed = TRUE)
  # (each field's label: the definition's meaning and the key, "meaning
  # (name)", in the app's language)
  hj <- dc_html(lang = "ja")
  for (k in c("id", "from", "population", "where")) {
    d <- .arg_def(dc_defs(), k)
    expect_false(is.na(d$label_en %||% NA))
    expect_match(c1, sprintf('<span class="rp-meaning">\\Q%s\\E</span>\\s*<code class="rp-name">\\(%s\\)</code>',
                             d$label_en, k), perl = TRUE)
    expect_match(hj, sprintf('<span class="rp-meaning">%s</span>', d$label_ja), fixed = TRUE)
  }
})

test_that("shown or folded by tier: id and from above; code, join folded unless they have a value", {
  defs <- dc_defs()
  tier <- function(k) as.character(.arg_def(defs, k)$tier %||% NA)[1L]
  h <- dc_html()
  c1 <- dc_card(h, "tpl_dc1")
  more <- regexpr('class="rp-more"', c1, fixed = TRUE)
  expect_gt(more, 0L)
  for (k in c("id", "from", "population", "where")) {
    at <- dc_at(c1, "tpl_dc1", k)
    expect_true(at > 0L && at < more, info = k)
  }
  for (k in c("code", "join", "derive")) expect_true(dc_at(c1, "tpl_dc1", k) > more, info = k)
  # (subjects_by only with subjects_in: none here, so no field)
  expect_identical(as.integer(dc_at(c1, "tpl_dc1", "subjects_by")), -1L)
  c2 <- dc_card(h, "tpl_dc2")
  more <- regexpr('class="rp-more"', c2, fixed = TRUE)
  expect_true(dc_at(c2, "tpl_dc2", "join") > 0L && dc_at(c2, "tpl_dc2", "join") < more)
  expect_true(dc_at(c2, "tpl_dc2", "code") > more)
  # (subjects_by, with subjects_in: above when its tier is key, else folded)
  sb <- dc_at(c2, "tpl_dc2", "subjects_by")
  expect_gt(sb, 0L)
  expect_identical(sb < more, tier("subjects_by") %in% c("required", "key"))
  # (the fields in the definitions' order)
  up <- vapply(c("id", "from", "subjects_in", "add", "join"), function(k) as.integer(dc_at(c2, "tpl_dc2", k)), 0L)
  expect_identical(names(sort(up)), names(up)[order(match(names(up), defs$name))])
  # (the report's value over the template's moves a field up)
  c1 <- dc_card(dc_html(list(list(id = "adsl_sub", code = "x <- 1"))), "tpl_dc1")
  expect_true(dc_at(c1, "tpl_dc1", "code") < regexpr('class="rp-more"', c1, fixed = TRUE))
})

test_that("a pick offers its definition's values with its source words: subjects_in's none", {
  h <- dc_html()
  sel <- function(cid, key) {
    regmatches(h, regexpr(sprintf('(?s)<select[^>]*id="%s__%s".*?</select>', cid, key), h, perl = TRUE))
  }
  # (the first row: no row above it, none alone; the second: the row above and none)
  s1 <- sel("tpl_dc1", "subjects_in")
  expect_length(s1, 1L)
  expect_match(s1, 'value="none"', fixed = TRUE)
  s2 <- sel("tpl_dc2", "subjects_in")
  expect_length(s2, 1L)
  expect_match(s2, 'value="none"', fixed = TRUE)
  expect_match(s2, 'value="adsl_sub"', fixed = TRUE)
})

test_that("a template row's key written alone, {id, key}; the template's value again when cleared", {
  rows <- .dcard_rows(dc_tpl, NULL)
  r <- rows[[1L]]
  own <- .dcard_set(NULL, r, "where", tflspec::tfl_r("AGE >= 18"))
  expect_identical(own, list(list(id = "adsl_sub", where = tflspec::tfl_r("AGE >= 18"))))
  # (the same again: no change)
  r2 <- .dcard_rows(dc_tpl, own)[[1L]]
  expect_null(.dcard_set(own, r2, "where", tflspec::tfl_r("AGE >= 18")))
  # (cleared: the override goes, and with it the entry)
  expect_identical(.dcard_set(own, r2, "where", NULL), list())
  # (the template's own value typed: nothing written)
  expect_null(.dcard_set(NULL, r, "where", "{where}"))
  # (the id of a template row is the template's)
  expect_null(.dcard_set(NULL, r, "id", "other"))
  # ("(none)": !unset over the template's value; over nothing, no key)
  own <- .dcard_set(NULL, r, "population", tflspec::tfl_unset())
  expect_true(inherits(own[[1L]]$population, "tfl_unset"))
  expect_null(.dcard_set(NULL, r, "keep", tflspec::tfl_unset()))
  # (a second key of the same row: one entry)
  own <- .dcard_set(own, .dcard_rows(dc_tpl, own)[[1L]], "keep", c("USUBJID", "AGE"))
  expect_length(own, 1L)
  expect_setequal(names(own[[1L]]), c("id", "population", "keep"))
  # (a template row's new entry goes before the rows the report adds)
  own <- list(list(id = "data1", from = "ADSL"))
  got <- .dcard_set(own, .dcard_rows(dc_tpl, own)[[2L]], "where", tflspec::tfl_r("AESER == 'Y'"))
  expect_identical(vapply(got, function(e) e$id, ""), c("adae_sub", "data1"))
})

test_that("Add gives a new unique id; Remove takes an added row out; a template row has no remove", {
  own <- .dcard_add(NULL, .dcard_rows(dc_tpl, NULL))
  expect_identical(own, list(list(id = "data1")))
  own <- .dcard_add(own, .dcard_rows(dc_tpl, own))
  expect_identical(vapply(own, function(e) e$id, ""), c("data1", "data2"))
  h <- dc_html(own)
  expect_match(h, 'id="tpl_dc3__remove"', fixed = TRUE)
  expect_match(h, 'id="tpl_dc4__remove"', fixed = TRUE)
  expect_false(grepl('id="tpl_dc1__remove"', h, fixed = TRUE))
  expect_false(grepl('id="tpl_dc2__remove"', h, fixed = TRUE))
  # (an added row's id is an input; its own fields have no hint)
  c3 <- dc_card(h, "tpl_dc3")
  expect_false(grepl("readonly", c3, fixed = TRUE))
  expect_identical(.dcard_drop(own, "data1"), list(list(id = "data2")))
  expect_null(.dcard_drop(own, "nothing"))
  # (an added row's id: one name no other row has)
  expect_false(.dcard_id_ok("adsl_sub", c("adsl_sub", "adae_sub")))
  expect_false(.dcard_id_ok("", character()))
  expect_true(.dcard_id_ok("adcm_sub", c("adsl_sub")))
  expect_match(h, "+ Add a data row", fixed = TRUE)
})

test_that("the keys other fields read are the ones whose edit draws the cards again", {
  expect_true(all(c("from", "subjects_in") %in% .dcard_drives(dc_defs())))
  expect_false("where" %in% .dcard_drives(dc_defs()))
})

# a new t_summary report in a fresh sample study, on its data step
dc_server_report <- function(study_id, env = parent.frame()) {
  skip_if_quick()
  dc_defs()
  home <- local_home(env)
  suppressMessages(create_sample_study(run = FALSE, home = home, study_id = study_id))
  home
}
dc_open <- function(session, nm = "tflspec_v1/t_summary") {
  session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_id = "DC-1",
                    modal_desc = "", modal_tpl_table = nm)
  ins <- list("TRT01A", "SAF", "AGE")
  names(ins) <- paste0("mtpl_", .tpl_id_part(nm), "__", c("by", "population", "continuous"))
  do.call(session$setInputs, ins)
  session$setInputs(add_ok = 1)
  session$setInputs(target = "T-DC-1", nav = "make", step = "data")
  session$flushReact()
}
dc_draw <- function(session, output) {
  h <- paste(as.character(output$tpl_card_data$html), collapse = "")
  # (the cards' observers have their first run, as on the page)
  session$flushReact()
  h
}

test_that("in the app: a key typed on a template row writes {id, key}; cleared, the override goes; add and remove", {
  dc_server_report("TDC1")
  shiny::testServer(server_for("TDC1"), {
    rv <- session$userData$rv
    dc_open(session)
    id <- "T-DC-1"
    h <- dc_draw(session, output)
    expect_match(h, 'id="tpl_dc1"', fixed = TRUE)
    expect_match(h, "adsl_sub", fixed = TRUE)
    expect_length(.dcard_own(rv$p$spec$outputs[[id]]), 0L)
    session$setInputs(tpl_dc1__where = "AGE >= 18")
    d <- .dcard_own(rv$p$spec$outputs[[id]])
    expect_length(d, 1L)
    expect_identical(d[[1L]]$id, "adsl_sub")
    expect_identical(as.character(d[[1L]]$where), "AGE >= 18")
    expect_setequal(names(d[[1L]]), c("id", "where"))
    session$setInputs(tpl_dc1__where = "")
    expect_length(.dcard_own(rv$p$spec$outputs[[id]]), 0L)
    # add: a row of its own, a new id
    session$setInputs(tpl_dc_add = 1)
    d <- .dcard_own(rv$p$spec$outputs[[id]])
    expect_identical(vapply(d, function(e) as.character(e$id), ""), "data1")
    h <- dc_draw(session, output)
    expect_match(h, 'id="tpl_dc2__remove"', fixed = TRUE)
    expect_false(grepl('id="tpl_dc1__remove"', h, fixed = TRUE))
    session$setInputs(tpl_dc2__remove = 1)
    expect_length(.dcard_own(rv$p$spec$outputs[[id]]), 0L)
  })
})

test_that("a template that extends another: its rows are its parent's, as tflspec resolves them for the report", {
  # (the definition's rows, the chain folded: the text as written)
  raw <- .tpl_data_def_rows("tflspec_v1/t_dm_baseline")
  expect_identical(vapply(raw, .dcard_id, ""), "adsl_sub")
  expect_identical(raw[[1L]]$from, "{from}")
  dc_server_report("TDC3")
  shiny::testServer(server_for("TDC3"), {
    rv <- session$userData$rv
    dc_open(session, "tflspec_v1/t_dm_baseline")
    h <- dc_draw(session, output)
    expect_match(h, 'id="tpl_dc1"', fixed = TRUE)
    expect_match(h, "adsl_sub", fixed = TRUE)
    # (the hints: the values the template gives this report; a field the
    # resolution leaves empty, the template's text)
    o <- rv$p$spec$outputs[["T-DC-1"]]
    tpl <- .dcard_tpl(o, rv$p$spec$study, raw)
    expect_identical(vapply(tpl, .dcard_id, ""), "adsl_sub")
    expect_identical(as.character(tpl[[1L]]$from), "ADSL")
    expect_false(grepl("^[{]", as.character(tpl[[1L]]$population)))
    expect_identical(as.character(tpl[[1L]]$where), "{where}")
    expect_false(grepl("{from}", h, fixed = TRUE))
    expect_false(grepl("{population}", h, fixed = TRUE))
    # (the analysis data are the cards: no table of them above; the set's line stays)
    expect_false(grepl(tr("Analysis data (id)", "en"), h, fixed = TRUE))
    expect_match(h, tr("Analysis set (population)", "en"), fixed = TRUE)
  })
})

# Needs tflspec#1400 (#1379 part 1): a template report's own data: rows
# through the sheets (save_study() and the reading back).
test_that("round trip: an added row, a key over the template's and a key unset are saved and resolved", {
  dc_server_report("TDC2")
  shiny::testServer(server_for("TDC2"), {
    rv <- session$userData$rv
    dc_open(session)
    dc_draw(session, output)
    session$setInputs(tpl_dc_add = 1)
    dc_draw(session, output)
    session$setInputs(tpl_dc2__from = "ADSL")
    session$setInputs(tpl_dc1__keep = c("USUBJID", "AGE", "SEX", "TRT01A"))
    session$setInputs(tpl_dc1__where__none = TRUE)
    session$setInputs(save = 1L)
  })
  s <- open_study("TDC2")
  o <- s$planner$spec$outputs[["T-DC-1"]]
  ids <- vapply(.dcard_own(o), function(e) as.character(unlist(e$id))[1L], "")
  expect_identical(ids, c("adsl_sub", "data1"))
  r <- tflspec::tfl_resolve_output(o, s$planner$spec$study)
  rows <- .dcard_own(r)
  rows <- stats::setNames(rows, vapply(rows, function(e) as.character(unlist(e$id))[1L], ""))
  expect_identical(names(rows), c("adsl_sub", "data1"))
  expect_identical(as.character(unlist(rows$adsl_sub$keep)), c("USUBJID", "AGE", "SEX", "TRT01A"))
  expect_null(rows$adsl_sub$where)
  expect_identical(as.character(unlist(rows$data1$from)), "ADSL")
})
