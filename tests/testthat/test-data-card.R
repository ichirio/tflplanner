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

# ... as tflspec resolves them for a report (.dcard_tpl()): the values
# filled, an empty one the template's text, each row's text kept ("raw")
dc_res <- list(
  structure(list(id = "adsl_sub", from = "ADSL", population = "SAF", where = "{where}"), raw = dc_tpl[[1L]]),
  structure(list(id = "adae_sub", from = "ADAE", subjects_in = "adsl_sub", add = list("TRT01A"),
                 join = list(data = "adsl_sub", vars = list("AGE"))), raw = dc_tpl[[2L]]))

dc_html <- function(own = NULL, lang = "en", tpl = dc_tpl, drawn = character(), defs = dc_defs(),
                    fresh = list()) {
  rows <- .dcard_rows(tpl, own)
  cols <- list(ADSL = c("USUBJID", "AGE", "SEX", "TRT01A"), ADAE = c("USUBJID", "AEDECOD", "AESEV"))
  as.character(.dcard_ui(rows, defs, function(i) {
    .dcard_sources(rows, i, datasets = c("ADSL", "ADAE"), populations = c("SAF", "ITT"),
                   cols = function(ds) cols[[toupper(ds)]],
                   fill = function(x) .tpl_fill_one(x, list(from = "ADSL")))
  }, lang = lang, template = "tflspec_v1/x", drawn = drawn,
  kind_of = function(i) .dcard_kind(rows, i, defs, fresh = fresh[[rows[[i]]$id]])))
}

# the data row's definitions with each field's kind of row (tflspec's
# `rows` column, tflspec#1406), made here: subject, records, all (add too)
dc_defs_rows <- function() {
  d <- dc_defs()
  d$rows <- ifelse(d$name == "population", "subject",
                   ifelse(d$name %in% c("subjects_in", "subjects_by"), "records", "all"))
  d
}

# a field above the fold (TRUE), in it (FALSE), or not drawn (NA)
dc_up <- function(card, cid, key) {
  at <- dc_at(card, cid, key)
  if (at < 0L) return(NA)
  more <- regexpr('class="rp-more"', card, fixed = TRUE)
  more < 0L || at < more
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

test_that("a value that is a template argument's is said by the argument's name, a short value after it", {
  expect_identical(.dcard_param_say("{total}", TRUE), "= total (template argument): Yes")
  expect_identical(.dcard_param_say("{total}", FALSE, "en"), "= total (template argument): No")
  expect_identical(.dcard_param_say("{by}", c("TRT01A", "SEX")), "= by (template argument): TRT01A, SEX")
  # a table, a long value, one not known: the name only
  for (v in list(list(list(id = "A")), strrep("x", 60L), "{total}", NULL)) {
    expect_identical(.dcard_param_say("{total}", v), "= total (template argument)")
  }
  expect_null(.dcard_param_say("n", "n"))
  expect_null(.dcard_param_say(list(a = 1, b = 2), NULL))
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
  # (a template row's id: a field, the row's name in the report)
  expect_match(c1, '<input[^>]*id="tpl_dc1__id"[^>]*value="adsl_sub"', perl = TRUE)
  expect_false(grepl('<input[^>]*id="tpl_dc1__id"[^>]*(readonly|disabled)', c1, perl = TRUE))
  # (... another one given: the row's name, the template's said under it)
  cn <- dc_card(dc_html(list(list(id = "adsl_sub", new_id = "subj"))), "tpl_dc1")
  expect_match(cn, '<input[^>]*id="tpl_dc1__id"[^>]*value="subj"', perl = TRUE)
  expect_match(cn, "The template's value: adsl_sub", fixed = TRUE)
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

test_that("every row: the required and key fields above in the definitions' order, the rest folded, those set named; an argument put in elsewhere named (3-6-6-3)", {
  h <- dc_html(tpl = dc_res, drawn = c("from", "population", "where", "by"))
  c1 <- dc_card(h, "tpl_dc1")
  for (k in c("id", "from", "population", "where")) expect_true(dc_up(c1, "tpl_dc1", k), info = k)
  for (k in c("code", "join", "derive")) expect_false(dc_up(c1, "tpl_dc1", k), info = k)
  # (a subject-level row has no field of a record-level one: add is a records row's key, tflspec#1456)
  for (k in c("subjects_in", "subjects_by", "add")) expect_true(is.na(dc_up(c1, "tpl_dc1", k)), info = k)
  expect_match(c1, "= population (template argument): SAF", fixed = TRUE)
  expect_match(c1, "= where (template argument): (none)", fixed = TRUE)
  expect_match(c1, "= from (template argument): ADSL", fixed = TRUE)
  c2 <- dc_card(h, "tpl_dc2")
  up <- c("id", "from", "subjects_in", "where", "add")
  for (k in up) expect_true(dc_up(c2, "tpl_dc2", k), info = k)
  for (k in c("subjects_by", "join", "code")) expect_false(dc_up(c2, "tpl_dc2", k), info = k)
  for (k in c("population", "new_id")) expect_true(is.na(dc_up(c2, "tpl_dc2", k)), info = k)
  expect_match(c2, "= by (template argument): TRT01A", fixed = TRUE)
  # (the fold's fields with a value, named above it)
  expect_match(c2, "Set in More settings: join", fixed = TRUE)
  expect_false(grepl("Set in More settings", c1, fixed = TRUE))
  at <- vapply(up, function(k) as.integer(dc_at(c2, "tpl_dc2", k)), 0L)
  expect_false(is.unsorted(at))
  # (an argument not drawn on the cards: the template's value is the row's own)
  expect_false(grepl("(template argument)", dc_card(dc_html(tpl = dc_res), "tpl_dc1"), fixed = TRUE))
  # (the report's value of a folded field: named)
  c1 <- dc_card(dc_html(list(list(id = "adsl_sub", code = "x <- 1")), tpl = dc_res), "tpl_dc1")
  expect_false(dc_up(c1, "tpl_dc1", "code"))
  expect_match(c1, "Set in More settings: code", fixed = TRUE)
})

test_that("an argument is put in the field it is written in, once, its name shown; one in a longer text under it (3-6-6-1)", {
  raw <- list(
    structure(list(id = "adsl_sub", from = "{subject_from}", population = "{population}"), kind = "subject",
              params = list(id = character(), from = "subject_from", population = "population")),
    structure(list(id = "rec_sub", from = "{from}", where = "{rec_where}", then = "{x}"), kind = "records",
              params = list(id = character(), from = "from", where = c("param", "where"), then = c("param", "by"))))
  tpl <- lapply(raw, function(r) structure(unclass(r)[names(r)], raw = r))
  rows <- .dcard_rows(tpl, NULL)
  defs <- dc_defs()
  here <- c("from", "subject_from", "population", "param", "where")
  pl <- .dcard_places(rows, defs, here)
  # (`by`, another step's, is put in there; `param` once, in the first field that reads it)
  expect_identical(pl, list(tpl_dc1 = list(from = "subject_from", population = "population"),
                            tpl_dc2 = list(from = "from", where = c("param", "where"))))
  card <- function(rows) {
    as.character(.dcard_card(rows[[2L]], defs, .dcard_sources(rows, 2L), template = "tflspec_v1/x",
                             drawn = here, places = pl$tpl_dc2, param_ui = function(a, label) {
                               shiny::div(class = "p-ui", `data-put` = a, label %||% "own label")
                             }))
  }
  h <- card(rows)
  # (one "{param}": the argument's field alone, with the data field's label)
  expect_match(h, 'data-put="from"', fixed = TRUE)
  expect_false(grepl('data-field="tpl_dc2__from"', h, fixed = TRUE))
  expect_match(h, '<code class="rp-name">(from)</code>', fixed = TRUE)
  # (a longer text: its name and its arguments, no box for the text)
  expect_false(grepl('data-field="tpl_dc2__where"', h, fixed = TRUE))
  at <- vapply(c('data-made="tpl_dc2__where"', 'data-put="param"', 'data-put="where"'),
               function(x) as.integer(regexpr(x, h, fixed = TRUE)), 0L)
  expect_true(all(at > 0L))
  expect_false(is.unsorted(at))
  # (the report's own value over the field: the field, the argument still under it)
  h <- card(.dcard_rows(tpl, list(list(id = "rec_sub", from = "ADAE"))))
  expect_match(h, 'data-field="tpl_dc2__from"', fixed = TRUE)
  expect_match(h, 'data-put="from"', fixed = TRUE)
  # (... over the longer text: its box, the arguments still under it)
  h <- card(.dcard_rows(tpl, list(list(id = "rec_sub", where = "AVAL > 0"))))
  expect_match(h, 'data-field="tpl_dc2__where"', fixed = TRUE)
  expect_match(h, 'data-put="param"', fixed = TRUE)
})

test_that("a value on a key of the other kind of row is shown and can be cleared, not hidden", {
  defs <- dc_defs_rows()
  defs$rows[defs$name == "add"] <- "records"
  c1 <- function(own) dc_card(dc_html(own, tpl = dc_res, defs = defs), "tpl_dc1")
  expect_true(is.na(dc_up(c1(NULL), "tpl_dc1", "add")))
  own <- list(list(id = "adsl_sub", add = "AGE"))
  expect_true(dc_up(c1(own), "tpl_dc1", "add"))
  expect_length(.dcard_set(own, .dcard_rows(dc_res, own)[[1L]], "add", NULL), 0L)
})

test_that("a blank field the template writes is marked the template's; one it does not is not", {
  mark <- function(own) {
    h <- dc_card(dc_html(own, tpl = dc_res), "tpl_dc2")
    f <- function(k) {
      x <- substring(h, dc_at(h, "tpl_dc2", k))
      grepl('data-from="template"', substr(x, 1L, regexpr("rp-field-row", x, fixed = TRUE)), fixed = TRUE)
    }
    vapply(c("subjects_in", "add", "where"), f, NA, USE.NAMES = FALSE)
  }
  expect_identical(mark(NULL), c(TRUE, TRUE, FALSE))
  expect_identical(mark(list(list(id = "adae_sub", subjects_in = "none"))), c(FALSE, TRUE, FALSE))
})

test_that("a row the report added: the tier rule; with the definitions' kinds of row, the fields of its kind", {
  own <- list(list(id = "data1"))
  # (definitions without kinds of row)
  d0 <- dc_defs()
  d0 <- d0[, setdiff(names(d0), "rows"), drop = FALSE]
  c3 <- dc_card(dc_html(own, defs = d0), "tpl_dc3")
  tier <- function(k) as.character(.arg_def(dc_defs(), k)$tier %||% NA)[1L]
  for (k in c("id", "from", "population", "where")) {
    expect_identical(dc_up(c3, "tpl_dc3", k), tier(k) %in% c("required", "key"), info = k)
  }
  defs <- dc_defs_rows()
  expect_identical(.dcard_kinds(defs), c("subject", "records"))
  # (added as a subject-level row: no field of the records rows)
  c3 <- dc_card(dc_html(own, defs = defs, fresh = list(data1 = "subject")), "tpl_dc3")
  expect_true(dc_up(c3, "tpl_dc3", "population"))
  for (k in c("subjects_in", "subjects_by")) expect_true(is.na(dc_up(c3, "tpl_dc3", k)), info = k)
  for (k in c("from", "add")) expect_false(is.na(dc_up(c3, "tpl_dc3", k)), info = k)
  # (added as a records row: no population)
  c3 <- dc_card(dc_html(own, defs = defs, fresh = list(data1 = "records")), "tpl_dc3")
  expect_true(is.na(dc_up(c3, "tpl_dc3", "population")))
  expect_false(is.na(dc_up(c3, "tpl_dc3", "subjects_in")))
  # (its kind once the session is over: the fields it sets ...)
  rows <- .dcard_rows(dc_tpl, list(list(id = "d1", population = "SAF"), list(id = "d2", subjects_in = "d1"),
                                   list(id = "d3"), list(id = "d4", from = "ADSL"), list(id = "d5", subjects_in = "d4")))
  kind <- function(id) .dcard_kind(rows, match(id, vapply(rows, function(r) r$id, "")), defs)
  expect_identical(kind("d1"), "subject")
  expect_identical(kind("d2"), "records")
  # (... else named by another row's pick of a row: of the other kind ...)
  expect_identical(kind("d4"), "subject")
  # (... else the kind of the rows that name others)
  expect_identical(kind("d3"), "records")
  # (a field it has stays, whatever its kind: nothing dropped)
  c3 <- dc_card(dc_html(list(list(id = "data1", population = "SAF", subjects_in = "adsl_sub")), defs = defs),
                "tpl_dc3")
  expect_false(is.na(dc_up(c3, "tpl_dc3", "population")))
  expect_false(is.na(dc_up(c3, "tpl_dc3", "subjects_in")))
  # (the Add button: one a kind, its words translated; one without kinds)
  h <- dc_html(defs = defs)
  expect_match(h, 'id="tpl_dc_add__subject"', fixed = TRUE)
  expect_match(h, 'id="tpl_dc_add__records"', fixed = TRUE)
  expect_match(h, "+ Add a data row: Subject-level row", fixed = TRUE)
  expect_false(grepl('id="tpl_dc_add"', h, fixed = TRUE))
  expect_match(dc_html(defs = defs, lang = "ja"), "\u75c7\u4f8b\u30ec\u30d9\u30eb\u306e\u884c", fixed = TRUE)
  expect_match(dc_html(defs = d0), 'id="tpl_dc_add"', fixed = TRUE)
  expect_length(.dcard_kinds(d0), 0L)
})

test_that("a row the model keeps in two places is drawn once", {
  o <- list(data = list(list(id = "a", from = "ADSL"), list(id = "b")),
            ard = list(analysis_data = list(list(id = "a", from = "ADSL"), list(id = "b"))))
  expect_identical(vapply(.dcard_own(o), function(r) r$id, ""), c("a", "b"))
  rows <- .dcard_rows(c(dc_res, dc_res), NULL)
  expect_identical(vapply(rows, function(r) r$id, ""), c("adsl_sub", "adae_sub"))
  h <- dc_html(tpl = c(dc_res, dc_res))
  expect_false(grepl('id="tpl_dc3"', h, fixed = TRUE))
})

test_that("a pick offers its definition's values with its source words: subjects_in's none", {
  h <- dc_html()
  sel <- function(cid, key) {
    regmatches(h, regexpr(sprintf('(?s)<select[^>]*id="%s__%s".*?</select>', cid, key), h, perl = TRUE))
  }
  # (a subject-level row has none of it; a record-level one: the row above and none)
  expect_length(sel("tpl_dc1", "subjects_in"), 0L)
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
  # (another id typed on a template row: its new name, 3-6-6-2; the
  # template's again, or none: the entry goes)
  own <- .dcard_set(NULL, r, "id", "subj")
  # (the template's other rows, and the choices, say the new name)
  now <- .dcard_rows(dc_tpl, own)
  expect_identical(c(now[[2L]]$tpl$subjects_in, now[[2L]]$tpl$join$data), c("subj", "subj"))
  expect_identical(now[[1L]]$tpl$id, "adsl_sub")
  dr <- .tpl_data_rows("tflspec_v1/t_summary", own = own)
  expect_true("subj" %in% dr$name && "adsl_sub" %in% dr$id)
  cx <- .tpl_table_ctx(list(ADSL = data.frame(AGE = 1, SEX = "F")), rows = dr)
  expect_true("subj" %in% cx$objects$data && !"adsl_sub" %in% cx$objects$data)
  expect_identical(cx$vars("adsl_sub"), cx$vars("subj"))
  expect_identical(own, list(list(id = "adsl_sub", new_id = "subj")))
  r3 <- .dcard_rows(dc_tpl, own)
  expect_identical(vapply(r3, .dcard_name, ""), c("subj", "adae_sub"))
  expect_identical(.dcard_sources(r3, 2L)$objects$data, "subj")
  expect_identical(.dcard_set(own, r3[[1L]], "id", "adsl_sub"), list())
  expect_identical(.dcard_set(own, r3[[1L]], "id", ""), list())
  expect_null(.dcard_set(NULL, r, "id", "adsl_sub"))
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
dc_open <- function(session, output, nm = "tflspec_v1/t_summary") {
  session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_id = "DC-1",
                    modal_desc = "", modal_tpl_table = nm)
  suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
  # (its arguments put in the builder after Add, spec 2-4-1)
  tpl_fill(session, output, "T-DC-1", list(by = "TRT01A", population = "SAF", continuous = "AGE"))
  session$setInputs(target = "T-DC-1", nav = "make", step = "data")
  tpl_reopen(session, "T-DC-1")
}
# the Result tab's datasets, once they are made (or could not be)
dc_pane <- function(session, output) {
  pane <- function() paste(as.character(output$tpl_data_sets$html), collapse = "")
  for (i in 1:120) {
    if (!grepl("Making the datasets", pane(), fixed = TRUE)) break
    Sys.sleep(0.5)
    session$elapse(250)
  }
  pane()
}
# "+ Add a data row" pressed (a records row where the definitions say kinds)
dc_add <- function(session) {
  k <- .dcard_kinds(.dcard_defs())
  b <- if (length(k)) paste0("tpl_dc_add__", if ("records" %in% k) "records" else k[[1L]]) else "tpl_dc_add"
  do.call(session$setInputs, stats::setNames(list(1), b))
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
    dc_open(session, output)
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
    dc_add(session)
    d <- .dcard_own(rv$p$spec$outputs[[id]])
    expect_identical(vapply(d, function(e) as.character(e$id), ""), "data1")
    h <- dc_draw(session, output)
    expect_match(h, 'id="tpl_dc2__remove"', fixed = TRUE)
    expect_false(grepl('id="tpl_dc1__remove"', h, fixed = TRUE))
    session$setInputs(tpl_dc2__remove = 1)
    expect_length(.dcard_own(rv$p$spec$outputs[[id]]), 0L)
  })
})

test_that("in the app: a template row given another id: written as new_id, the row resolved under it; a name taken or no name refused (3-6-6-2)", {
  dc_server_report("TDC7")
  shiny::testServer(server_for("TDC7"), {
    rv <- session$userData$rv
    dc_open(session, output)
    own <- function() .dcard_own(rv$p$spec$outputs[["T-DC-1"]])
    dc_draw(session, output)
    session$setInputs(tpl_dc1__id = "My Data")
    expect_length(own(), 0L)
    dc_add(session)
    dc_draw(session, output)
    session$setInputs(tpl_dc1__id = "data1")
    expect_identical(vapply(own(), .dcard_id, ""), "data1")
    session$setInputs(tpl_dc1__id = "subj")
    expect_identical(own()[[1L]], list(id = "adsl_sub", new_id = "subj"))
    expect_match(dc_draw(session, output), 'id="tpl_dc1__id"[^>]*value="subj"', perl = TRUE)
    # (the template's analyses follow it: nothing stops the data rows)
    session$setInputs(table_right = "result")
    session$elapse(900)
    said <- dc_pane(session, output)
    expect_no_match(said, "The data rows could not be made here", fixed = TRUE)
    session$setInputs(save = 1L)
  })
  s <- open_study("TDC7")
  o <- s$planner$spec$outputs[["T-DC-1"]]
  r <- .dcard_own(tflspec::tfl_resolve_output(o, s$planner$spec$study))
  expect_identical(vapply(r, .dcard_id, ""), c("subj", "data1"))
})

test_that("in the app: the datasets are made in the background, then shown (8-7-7-1)", {
  dc_server_report("TDC5")
  made <- 0L
  fig_setup <- .fig_setup_code
  local_mocked_bindings(.fig_setup_code = function(...) {
    made <<- made + 1L
    fig_setup(...)
  })
  # (the R said to run on while `hold`: the test does not race it)
  hold <- TRUE
  going <- .rscript_going
  local_mocked_bindings(.rscript_going = function(w) hold || going(w))
  shiny::testServer(server_for("TDC5"), {
    dc_open(session, output)
    pane <- function() paste(as.character(output$tpl_data_sets$html), collapse = "")
    session$setInputs(table_right = "result")
    session$elapse(1000)
    expect_match(pane(), "Making the datasets", fixed = TRUE)
    hold <<- FALSE
    for (i in 1:120) {
      if (!grepl("Making the datasets", pane(), fixed = TRUE)) break
      Sys.sleep(0.5)
      session$elapse(250)
    }
    expect_false(grepl("Making the datasets", pane(), fixed = TRUE))
    expect_match(pane(), "adsl_sub", fixed = TRUE)
    # (the setup code is not written again for the same study)
    n <- made
    expect_gt(n, 0L)
    hold <<- TRUE
    session$setInputs(tpl_data_again = 1)
    session$elapse(1000)
    expect_match(pane(), "Making the datasets", fixed = TRUE)
    expect_identical(made, n)
  })
})

test_that("in the app: the step open is drawn first; another when it is opened, or in its turn (8-7-7-1)", {
  withr::local_options(tflplanner.steps_late = TRUE)
  dc_server_report("TDC6")
  shiny::testServer(server_for("TDC6"), {
    rv <- session$userData$rv
    dc_open(session, output)
    # (opened again, from another report, on the data step)
    other <- setdiff(rv$p$outputs$output_id, "T-DC-1")[[1L]]
    open_report(session, other, nav = "make", step = "data")
    open_report(session, "T-DC-1", nav = "make", step = "data")
    card <- function(o) paste(as.character(output[[o]]$html), collapse = "")
    waits <- function(o) grepl("Loading ...", card(o), fixed = TRUE)
    expect_match(card("tpl_card_data"), "adsl_sub", fixed = TRUE)
    expect_true(all(vapply(c("tpl_card", "tpl_card_ard", "tpl_card_page"), waits, NA)))
    # (an edit meanwhile: written, the others still to come)
    session$setInputs(tpl_dc1__where = "AGE >= 18")
    expect_identical(as.character(.dcard_own(rv$p$spec$outputs[["T-DC-1"]])[[1L]]$where), "AGE >= 18")
    expect_true(waits("tpl_card"))
    # a step opened before its turn: drawn at once
    session$setInputs(step = "content")
    expect_false(waits("tpl_card"))
    expect_match(card("tpl_card"), "tpl_tflspec_v1_t_summary__continuous|rp-tpl-arg-row")
    expect_true(waits("tpl_card_page"))
    # the rest one at a time, as the page asks; not for a report left since
    session$setInputs(tpl_step_next = list(id = "another", n = 0))
    expect_true(waits("tpl_card_ard"))
    session$setInputs(tpl_step_next = list(id = "T-DC-1", n = 1))
    expect_false(waits("tpl_card_ard"))
    expect_true(waits("tpl_card_page"))
    session$setInputs(tpl_step_next = list(id = "T-DC-1", n = 2))
    expect_false(waits("tpl_card_page"))
    expect_identical(as.character(.dcard_own(rv$p$spec$outputs[["T-DC-1"]])[[1L]]$where), "AGE >= 18")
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
    dc_open(session, output, "tflspec_v1/t_dm_baseline")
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
    # (the text "{param}" only as the mark of the argument a field is, 3-6-6-1)
    chip <- '<code class="rp-dc-arg"[^>]*>[{][^}]*[}]</code>'
    expect_match(h, chip)
    expect_false(grepl("[{](from|population)[}]", gsub(chip, "", h)))
    expect_match(h, 'id="tpl_tflspec_v1_t_dm_baseline__population"', fixed = TRUE)
    expect_false(grepl("Template arguments: data", h, fixed = TRUE))
    # (the analysis data are the cards: no table of them, no line of the set above)
    expect_false(grepl('class="table table-sm small mb-0"', h, fixed = TRUE))
    expect_false(grepl("set on the report list", h, fixed = TRUE))
  })
})

test_that("a figure template's rows (f_km) as resolved for a report: each once", {
  home <- dc_server_report("TDC4")
  s <- open_study("TDC4")
  o <- list(id = "F-DC-1", kind = "figure",
            template = list(name = "tflspec_v1/f_km", args = list(by = "TRT01A", population = "SAF")))
  tpl <- .dcard_tpl(o, s$planner$spec$study, .tpl_data_def_rows("tflspec_v1/f_km"))
  ids <- vapply(tpl, .dcard_id, "")
  expect_true(all(c("adsl_sub", "adtte_sub") %in% ids))
  expect_identical(anyDuplicated(ids), 0L)
  rows <- .dcard_rows(tpl, NULL)
  expect_identical(anyDuplicated(vapply(rows, function(r) r$id, "")), 0L)
})

# Needs tflspec#1400 (#1379 part 1): a template report's own data: rows
# through the sheets (save_study() and the reading back).
test_that("round trip: an added row, a key over the template's and a key unset are saved and resolved", {
  dc_server_report("TDC2")
  shiny::testServer(server_for("TDC2"), {
    rv <- session$userData$rv
    dc_open(session, output)
    dc_draw(session, output)
    dc_add(session)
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

test_that("a blank field of a row the report added says what blank is: its definition's default (tflspec#1411)", {
  defs <- dc_defs()
  # (each key whose definition gives a value as its default: that value,
  # where the field says a blank's value -- its placeholder)
  blank <- Filter(Negate(is.null), stats::setNames(lapply(defs$name, function(k) .def_blank(.arg_def(defs, k))),
                                                   defs$name))
  skip_if(!length(blank), "this tflspec's data definitions give no value default")
  own <- list(list(id = "adsl_sub", population = "SAF"), list(id = "data1", from = "ADAE"))
  h <- dc_html(own, tpl = list())
  card <- dc_card(h, "tpl_dc2")
  for (k in names(blank)) {
    at <- dc_at(card, "tpl_dc2", k)
    if (at < 0) next
    f <- substring(card, at)
    nxt <- regexpr("data-field=", substring(f, 2L), fixed = TRUE)
    if (nxt > 0L) f <- substr(f, 1L, nxt)
    # (a select's placeholder in its options, a box's in its attribute)
    rx <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", blank[[k]])
    expect_true(grepl(paste0("placeholder\\W{1,4}", rx, "\\W"), f), info = k)
  }
  # (a study key or a series value is no default the field can show)
  expect_null(.def_blank(list(default_kind = "study", default = list(key = "keys.id"))))
  expect_identical(.def_blank(list(default_kind = "value", default = list("adsl_sub"))), "adsl_sub")
  # (the template's value hint is only a template row's)
  expect_false(grepl("The template's value", card, fixed = TRUE))
})

test_that("an analysis that stops the ARD's program: the data step's result says it in the check's words (4-1-2-3)", {
  r <- data.frame(
    level = c("error", "error", "warning", "error"), area = c("ard", "ard", "ard", "table"),
    output_id = c("T-1", "T-2", "T-1", "T-1"), sheet = "analyses", row = c("AGE", "SEX", "RACE", "ALT"),
    field = "data", message = c("data adsl_x is not an analysis data of T-1", "b", "c", "d"))
  said <- .review_ard_errors(r, "T-1", identity)
  expect_length(said, 1L)
  expect_match(said, "AGE", fixed = TRUE)
  expect_match(said, "adsl_x is not an analysis data", fixed = TRUE)
  expect_identical(.review_ard_errors(r, "T-3", identity), character())
  expect_identical(.review_ard_errors(NULL, "T-1", identity), character())
  # one reason in the line, several as a list
  pane <- function(e) as.character(.tpl_data_sets_ui(list(error = e), identity, key = "data"))
  expect_match(pane(said), "The data rows could not be made here", fixed = TRUE)
  expect_match(pane(said), "adsl_x", fixed = TRUE)
  expect_match(pane(c(said, "two")), "<li>two</li>", fixed = TRUE)
})

# ... a template row removed (`!unset {id}`) and back
test_that("a template row removed: `!unset {id}` in, the report's keys of the id out; restored, the entries of before", {
  rows <- .dcard_rows(dc_tpl, NULL)
  got <- .dcard_remove(NULL, rows[[2L]])
  expect_length(got, 1L)
  expect_identical(.dcard_unset_id(got[[1L]]), "adae_sub")
  expect_null(.dcard_restore(NULL, "adae_sub"))
  expect_length(.dcard_restore(got, "adae_sub"), 0L)
  # (the report's other keys of the id go; its added rows stay, after it)
  own <- list(list(id = "adae_sub", where = tflspec::tfl_r("AGE >= 18")), list(id = "data1", from = "ADSL"))
  got <- .dcard_remove(own, .dcard_rows(dc_tpl, own)[[2L]])
  expect_identical(vapply(got, function(e) if (.dcard_is_row(e)) e$id else .dcard_unset_id(e), ""),
                   c("adae_sub", "data1"))
  expect_false(.dcard_is_row(got[[1L]]))
  now <- .dcard_rows(dc_tpl, got)
  expect_identical(vapply(now, function(r) isTRUE(r$removed), NA), c(FALSE, TRUE, FALSE))
  expect_length(attr(now, "kept"), 0L)
  expect_false("adae_sub" %in% .dcard_sources(now, 3L)$objects$data)
  # (two rows removed are two entries; an unset of no template row is kept)
  both <- .dcard_remove(got, now[[1L]])
  expect_identical(.dcard_gone_ids(.dcard_once(both)), c("adae_sub", "adsl_sub"))
  odd <- list(structure(tflspec::tfl_unset(), id = "nothing"))
  expect_length(attr(.dcard_rows(dc_tpl, odd), "kept"), 1L)
  # (a row the report added has no removing of this kind)
  expect_null(.dcard_remove(own, .dcard_rows(dc_tpl, own)[[3L]]))
})

test_that("a removed row's line: closed, grey, its sentence and Restore", {
  own <- list(structure(tflspec::tfl_unset(), id = "adae_sub"))
  h <- dc_html(own)
  g <- dc_card(h, "tpl_dc1")
  expect_false(grepl("rp-card-gone", g, fixed = TRUE))
  g <- substring(h, regexpr('class="rp-card rp-card-gone" id="tpl_dc2"', h, fixed = TRUE))
  expect_match(g, "removed in this report", fixed = TRUE)
  expect_match(g, 'id="tpl_dc2__restore"', fixed = TRUE)
  expect_false(grepl("tpl_dc2__", sub("tpl_dc2__restore", "", g, fixed = TRUE), fixed = TRUE))
  expect_match(h, 'id="tpl_dc1__drop"', fixed = TRUE)
  expect_null(.dcard_users_text(list(data = character(), analysis = character(), content = FALSE)))
})

test_that("what the report loses without a removed row: a whole sentence a case, labels first", {
  named <- list(analysis = c(EVT = "Subjects meeting each condition", BIGN = NA))
  u <- function(...) .dcard_users_text(list(...), named = named)
  expect_identical(u(analysis = "EVT"),
                   "The analysis that uses it, Subjects meeting each condition (EVT), cannot be made either.")
  expect_identical(u(data = "rec_sub", analysis = c("BIGN", "EVT"), content = TRUE),
                   c("The data row that uses it, rec_sub, cannot be made either.",
                     paste("The analyses that use it, BIGN, Subjects meeting each condition (EVT),",
                           "cannot be made either."),
                     "The report's content that uses it cannot be made either."))
  expect_identical(u(header = TRUE), "The column header's N cannot be printed.")
  ja <- .dcard_users_text(list(analysis = "EVT"), "ja", named)
  expect_match(ja, "\u300cSubjects meeting each condition\u300d(EVT)", fixed = TRUE)
  # (rows named by their label, else their method's word)
  rows <- .dcard_rows(list(list(id = "A", label = "Named"), list(id = "B", method = "m")), NULL, "an")
  expect_identical(.dcard_names(rows, function(m) paste("Method", m))[c("A", "B")],
                   c(A = "Named", B = "Method m"))
})

test_that("a badge says the file the value is written in, by tflspec's record; never an absolute path", {
  dc_server_report("TDC11")
  s <- open_study("TDC11")
  study <- s$planner$spec$study
  w <- .written_in(study, "tflspec_v1/sample_dm_rows")
  testthat::skip_if(is.null(w$row("data", "adsl_sub")), "this tflspec keeps no record of a definition's files")
  # (the row the parent writes and the row the definition itself writes)
  expect_match(w$row("data", "adsl_sub"), "t_summary([.]yml)?$")
  expect_match(w$row("analysis", "DM"), "sample_dm_rows([.]yml)?$")
  # (a report of the study, by its own file)
  own <- tools::file_path_sans_ext(list.files(file.path(study$dir, "spec", "outputs"), "[.]yml$"))[1L]
  files <- c(w$row("data", "adsl_sub"), w$row("analysis", "BIGN"), w$report(own))
  expect_false(any(grepl("^(/|[A-Za-z]:)", files)))
  expect_identical(w$report(own), paste0("spec/outputs/", own, ".yml"))
  expect_null(w$row("data", "nothing"))
  expect_null(w$report("no-such-report"))
  # (the card's badges carry it, only while the card is drawn)
  tip <- c(template = .written_say("x/y.yml"))
  b <- .with_badge_files(tip, as.character(from_badge("template:tflspec_v1/x")))
  expect_match(b, 'title="Written in x/y.yml"', fixed = TRUE)
  expect_false(grepl("Written in", as.character(from_badge("template:tflspec_v1/x")), fixed = TRUE))
})

# the users of the rows a report on t_event removes
test_that("who reads a removed row: the data rows and analyses, as tflspec's Check finds them", {
  dc_server_report("TDC8")
  s <- open_study("TDC8")
  study <- s$planner$spec$study
  study$dir <- NULL
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  users <- function(gone, part = "data") {
    writeLines(c("id: T-EV", "kind: table", "label: x", "template:", "  name: tflspec_v1/t_event",
                 "  from: ADAE", "  by: TRT01A", "  total: true",
                 "  events:", "    - {id: ANY, label: Any TEAE}",
                 if (identical(part, "data")) "data:" else "analysis:",
                 sprintf("  - !unset {id: %s}", gone)), f)
    .dcard_users(tflspec::tfl_read_output(f), study, "tflspec_v1/t_event", gone, part)[[gone]]
  }
  u <- users("rec_sub")
  expect_identical(u$analysis, "EVT")
  expect_length(u$data, 0L)
  u <- users("adsl_sub")
  expect_identical(u$data, "rec_sub")
  expect_true(all(c("BIGN", "EVT") %in% u$analysis))
})

test_that("in the app: a template's row removed and restored; the report's YAML as before", {
  dc_server_report("TDC9")
  shiny::testServer(server_for("TDC9"), {
    rv <- session$userData$rv
    dc_open(session, output)
    id <- "T-DC-1"
    yaml <- function() .yaml_of_output(rv$p$spec$outputs[[id]])
    dc_draw(session, output)
    before <- yaml()
    session$setInputs(tpl_dc1__drop = 1)
    expect_match(yaml(), "data:\\s*\\n\\s*- !unset\\s*\\{?\\s*\"?id\"?: adsl_sub")
    # (tflspec reads it back: the row is not the report's any more)
    f <- tempfile(fileext = ".yml")
    writeLines(yaml(), f)
    r <- tflspec::tfl_resolve_output(tflspec::tfl_read_output(f), rv$p$spec$study)
    unlink(f)
    expect_false("adsl_sub" %in% vapply(Filter(.dcard_is_row, .dcard_own(r) %||% list()), .dcard_id, ""))
    h <- dc_draw(session, output)
    expect_match(h, "rp-card-gone", fixed = TRUE)
    expect_match(h, "The analys(is|es) that uses? it, [^<]*\\(BIGN\\)[^<]*cannot be made either")
    expect_false(grepl("Written in [A-Za-z]:|Written in /", h))
    session$setInputs(tpl_dc1__restore = 1)
    expect_identical(yaml(), before)
    expect_false(grepl("rp-card-gone", dc_draw(session, output), fixed = TRUE))
  })
})

# The analysis step's rows of a template report, read only (3-1-5)
an_html <- function(own, lang = "en", written = an_tpl) {
  defs <- .arg_defs(fn = "analysis")
  testthat::skip_if(is.null(defs), "this tflspec has no tfl_arg_defs(fn = \"analysis\")")
  rows <- .dcard_rows(written, own, prefix = "an")
  drows <- .dcard_rows(dc_tpl, NULL)
  as.character(.dcard_ui(rows, defs, function(i) {
    .dcard_sources(rows, i, datasets = "ADSL", cols = function(ds) c("USUBJID", "TRT01A", "SEX"),
                   data = drows)
  }, lang = lang, template = "tflspec_v1/x", drawn = c("by", "total"), ro = TRUE,
  name_of = function(m) paste("Method", m)))
}
an_row <- function(x, raw = x) structure(x, raw = raw)
an_tpl <- list(
  an_row(list(id = "BIGN", label = "Subjects per group", method = "categorical", data = "adsl_sub",
              variables = "TRT01A"),
         list(id = "BIGN", label = "Subjects per group", method = "categorical", data = "adsl_sub",
              variables = "{by}")),
  an_row(list(id = "EVT", method = "subjects", data = "adae_sub", by = "TRT01A", overall = TRUE),
         list(id = "EVT", method = "subjects", data = "adae_sub", by = "{by}", overall = "{total}")),
  an_row(list(id = "OLD", method = "categorical", data = "adsl_sub")))
# one row's card: its opening tag and what follows up to the next card
an_card <- function(h, i) {
  at <- regexpr(sprintf('<div class="rp-card[^"]*" id="an%d"', i), h)
  expect_gt(at, 0L)
  r <- substring(h, at)
  nxt <- regexpr('<div class="rp-card[ "]', substring(r, 2L))
  if (nxt > 0L) substr(r, 1L, nxt) else r
}
an_open <- function(card) grepl("rp-card-open", sub('" id=.*$', "", card), fixed = TRUE)

test_that("analysis rows a report does not change: short closed lines, what each does and its id", {
  h <- an_html(NULL)
  for (i in 1:3) expect_false(an_open(an_card(h, i)))
  c1 <- an_card(h, 1L)
  expect_match(c1, "Subjects per group", fixed = TRUE)
  expect_match(c1, "(BIGN)", fixed = TRUE)
  # (no label: the method's word)
  expect_match(an_card(h, 2L), "Method subjects", fixed = TRUE)
  expect_match(c1, "rp-badge-template", fixed = TRUE)
  expect_false(grepl("rp-badge-own", h, fixed = TRUE))
  expect_false(grepl("Add a data row|__drop|__remove|__revert|__restore", h))
  # (an argument's value, said as the data cards say it)
  expect_match(an_card(h, 2L), "= by (template argument): TRT01A", fixed = TRUE)
  # (read only)
  expect_match(c1, 'class="rp-ro" inert', fixed = TRUE)
  # (a key nobody writes is not drawn; no fold, no "Set in More settings")
  expect_false(grepl('data-field="an1__(where|denominator|post)"', c1))
  expect_false(grepl("rp-more|Set in More settings", h))
  expect_match(.builder_cards_css, ".rp-ro .rp-field-switches { display: none; }", fixed = TRUE)
  # (a table the template writes: its text, not an empty table)
  expect_match(an_card(an_html(NULL, written = list(an_row(list(id = "T", method = "subjects", conditions = "{event_conditions}")))), 1L),
               "= event_conditions (template argument)<", fixed = TRUE)
})

test_that("an analysis row changed, a key unset, a row added and one removed: each with its marks", {
  own <- list(list(id = "EVT", overall = tflspec::tfl_unset(), conf.level = 0.9),
              structure(tflspec::tfl_unset(), id = "OLD"),
              list(id = "NEW", method = "categorical", data = "adsl_sub", variables = "SEX"))
  h <- an_html(own)
  expect_false(an_open(an_card(h, 1L)))
  c2 <- an_card(h, 2L)
  expect_true(an_open(c2))
  expect_match(c2, "rp-badge-template", fixed = TRUE)
  expect_match(c2, "This table", fixed = TRUE)
  expect_match(c2, 'data-field="an2__overall"', fixed = TRUE)
  expect_match(c2, "The template's value: total (template argument)", fixed = TRUE)
  # (a method's own argument, as written)
  expect_match(c2, "conf.level: 0.9", fixed = TRUE)
  g <- an_card(h, 3L)
  expect_match(g, "rp-card-gone", fixed = TRUE)
  expect_match(g, "removed in this report", fixed = TRUE)
  expect_false(grepl("__restore", g, fixed = TRUE))
  n <- an_card(h, 4L)
  expect_true(an_open(n))
  expect_match(n, "added", fixed = TRUE)
  expect_match(n, "(NEW)", fixed = TRUE)
})

test_that("a value as one line of text: R texts and `!unset` inside a map", {
  v <- list(a = tflspec::tfl_r("x > 1"), b = tflspec::tfl_unset())
  expect_identical(.dcard_text(v), '{"a":"x > 1","b":"!unset"}')
})

test_that("in the app: the analysis rows shown, looked at and saved: nothing written; as written lists the report's", {
  home <- dc_server_report("TDC10")
  path <- NULL
  shiny::testServer(server_for("TDC10"), {
    rv <- session$userData$rv
    dc_open(session, output)
    id <- "T-DC-1"
    o <- rv$p$spec$outputs[[id]]
    o$ard$analyses <- list(list(id = "CAT", statistics = c("n", "p")))
    rv$p <- .write_report_population(rv$p, id, output = .dcard_put(o, .dcard_own(o)))
    session$setInputs(save = 1L)
    path <<- file.path(rv$study$path, "spec", "outputs", paste0(id, ".yml"))
    bytes <- readBin(path, "raw", file.size(path))
    session$setInputs(step = "ard")
    tpl_reopen(session, id)
    h <- paste(as.character(output$tpl_card_ard$html), collapse = "")
    session$flushReact()
    expect_match(h, "rp-an", fixed = TRUE)
    expect_match(h, "(BIGN)", fixed = TRUE)
    expect_match(h, "(CAT)", fixed = TRUE)
    expect_match(h, "This table", fixed = TRUE)
    part <- .tpl_step_spec(rv$p$spec$outputs[[id]], NULL, "ard")
    expect_match(.yaml_of_output(part$written), "analysis:\\s*\\n\\s*- id: CAT")
    session$setInputs(save = 2L)
    expect_identical(readBin(path, "raw", file.size(path)), bytes)
  })
})
