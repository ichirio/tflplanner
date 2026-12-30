# The analyses a report adds to its template's, on the analysis step of a
# report made from a layout or report template (R/analysis_card.R,
# R/srv_analysis_card.R): a card each, from tflspec's definitions of an item's
# keys; written into the report's SPEC once it is whole and right.
skip_if(is.null(.acard_defs()), "this tflspec has no tfl_arg_defs(fn = \"analysis\")")

# the step's part as drawn, its cards' ids by the analysis they show
ac_html <- function(session, output) {
  session$flushReact()
  ap_html(output$tpl_card_ard)
}
ac_cards <- function(h) {
  ids <- sub('^id="(.*)__id"$', "\\1", unique(regmatches(h, gregexpr('id="tpl_an[0-9]+__id"', h))[[1L]]))
  stats::setNames(ids, vapply(ids, function(i) shown_value(h, paste0(i, "__id")) %||% "", ""))
}
ac_report <- function(session) shiny::isolate(session$userData$rv$p$spec$outputs[[session$userData$current()]])
# an analysis typed in a new card, key by key as a person goes; its card's id
ac_add <- function(session, output, a) {
  was <- ac_cards(ac_html(session, output))
  ap_set(session, "tpl_an_add", stats::runif(1L))
  now <- ac_cards(ac_html(session, output))
  cid <- unname(now[!now %in% was])
  expect_length(shiny::isolate(session$userData$leaving_loses()), 0L)
  for (k in names(a)) ap_set(session, paste0(cid, "__", k), ap_text(a[[k]]))
  cid
}
ac_said <- function(output, cid, k = NULL) ap_html(output[[paste0(cid, if (is.null(k)) "__state" else paste0("__say__", k))]])

# a report's data rows and analyses, whatever the order of an item's keys
ac_keys <- function(o) {
  w <- ap_parts(o)
  lapply(w[c("data", "analyses")], function(items) lapply(items, function(e) value_key(e[sort(names(e))])))
}

ac_study <- function(id = "R1", more = character(), args = "  categorical: [SEX]") {
  z <- ap_app_study()
  for (r in c(id, "R2")) {
    z$s$planner <- .spec_add_output(z$s$planner, ap_output(list(id = paste0("T-", r), report = c(
      "template:", "  name: tflspec_v1/t_summary", "  population: SAF", "  by: TRT01A", args, if (r == id) more))),
      label = "Summary", population = "SAF")
  }
  suppressMessages(save_study(z$s))
}
ac_file <- function(s, id = "T-R1") readLines(file.path(s$path, "spec", "outputs", paste0(id, ".yml")))

test_that("the fields are the definitions' keys the form can say; an item with more stays in the file", {
  defs <- .acard_defs()
  expect_true(all(c("id", "method", "data", "by", "variables", "statistics", "denominator") %in% defs$name))
  expect_false(any(c("code", "post", "conditions") %in% defs$name))
  h <- as.character(.acard_ui(list(list(cid = "tpl_an1", k = 1L, item = list(id = "A1", method = "continuous", data = "adsl_sub"))),
                              defs, function(item) .acard_sources(item, "adsl_sub", function(id) c("AGE", "SEX")), lang = "ja"))
  for (k in defs$name) expect_match(h, sprintf('data-field="tpl_an1__%s"', k), fixed = TRUE)
  why <- function(...) .acard_written(list(...), defs, "BIGN")
  expect_null(why(id = "A1", method = "continuous", data = "x", by = "TRT01A"))
  expect_identical(why(id = "A1", method = "continuous", data = "x", post = "f()"), "post")
  expect_match(why(id = "BIGN", statistics = "n"), "template")
  expect_match(why(id = "A1", method = "custom"), "custom")
  expect_match(why(id = "A1", method = "stack"), "stack")
})

test_that("what keeps an analysis out: a key not filled in, an id taken, no such data row or column", {
  defs <- .acard_defs()
  is <- function(...) .acard_problems(list(...), defs, ids = c("BIGN", "SEX"), data = c("adsl_sub", "made"),
                                      cols = function(id) if (id == "adsl_sub") c("TRT01A", "AGE"))
  expect_identical(is(id = "A1")$missing, c("method", "data"))
  expect_identical(is(id = "A1", method = "continuous", data = "adsl_sub")$missing, "variables")
  expect_length(is(id = "A1", method = "subjects", data = "adsl_sub")$missing, 0L)
  expect_length(is(id = "A1", method = "continuous", data = "adsl_sub", by = "TRT01A", variables = "AGE")$wrong, 0L)
  expect_named(is(id = "SEX", method = "continuous", data = "adsl_sub")$wrong, "id")
  expect_named(is(id = "a b", method = "nothing", data = "x", denominator = "y")$wrong, c("id", "method", "data", "denominator"))
  expect_match(is(id = "A1", method = "continuous", data = "adsl_sub", variables = c("AGE", "AGEE"))$wrong$variables, ": AGEE$")
  # (a count of subjects names its row; a row R code makes has columns nobody knows)
  expect_length(is(id = "A1", method = "subjects", data = "adsl_sub", variables = "Any")$wrong, 0L)
  expect_length(is(id = "A1", method = "continuous", data = "made", variables = "NEW")$wrong, 0L)
  expect_named(is(id = "A1", method = "continuous", data = "adsl_sub", where = tflspec::tfl_r("AGE >"))$wrong, "where")
})

test_that("the names the template's analyses have in the ARD are taken: a variable's, a condition's, a level's", {
  expect_identical(.acard_ids(list(id = "HIER", analysis_per = "level:ANY,L1,L2")), c("HIER", "ANY", "L1", "L2"))
  expect_identical(.acard_ids(list(id = "EVT", conditions = list(list(analysis_id = "SER", where = "x")))), c("EVT", "SER"))
  expect_identical(.acard_ids(list(id = "CONT", analysis_ids = list(AGE = "AGE1"))), c("CONT", "AGE1"))
})

test_that("where the result goes is said by the report's own table plan", {
  plan <- function(...) list(list(fn = "table_plan", args = list(...)))
  expect_match(.acard_prints(plan(cols = "TRT01A", rows = list(group = "variable"))), "last rows of the table")
  expect_match(.acard_prints(plan(cols = c("TRT01A", "variable"), rows = list(p = "PARAMCD"))), "columns of its own")
  expect_match(.acard_prints(plan(cols = "TRT01A", rows = list(g = "AEBODSYS"), label = list(label = "AEDECOD"))),
               "by AEBODSYS, AEDECOD")
  expect_match(.acard_prints(plan(cols = "ATPT", rows = list(s = "x"), value = "AVAL")), "made of records")
  expect_match(.acard_prints(NULL, "figure"), "figure does not draw it")
})

test_that("added on the screen, saved, opened again: the programs have the numbers of plain R", {
  skip_on_cran()
  skip_if_quick()
  f <- system.file("validation", "added-processing", "cases.yml", package = "tflspec")
  skip_if(!nzchar(f), "this tflspec has no cases of added processing")
  cases <- yaml::read_yaml(f)$cases
  names(cases) <- vapply(cases, `[[`, "", "id")
  cases <- cases[c("T2-row", "T2-stat", "T2-denom", "T2-hier-item", "T3-dm-item", "T3-ae-item")]
  local_home()
  z <- ap_app_study()
  s <- z$s
  outs <- lapply(cases, ap_output)
  for (id in names(cases)) s$planner <- .spec_add_output(s$planner, ap_base(outs[[id]]), label = id, population = "SAF")
  s <- suppressMessages(save_study(s))
  # (a session a report, as its inputs are the page's: a data card's are named by its place; its
  # cards drawn whole before each row)
  for (id in names(cases)) shiny::testServer(server_for(s$meta$study_id), {
    open_report(session, id, nav = "make", step = "data")
    w <- ap_parts(outs[[id]])
    for (r in w$data) {
      tpl_reopen(session, id)
      ap_card_row(session, output, r)
    }
    session$setInputs(step = "ard")
    tpl_reopen(session, id)
    for (a in w$analyses) {
      cid <- ac_add(session, output, a)
      expect_identical(ac_said(output, cid), "", info = id)
    }
    expect_identical(ac_keys(ac_report(session)), ac_keys(outs[[id]]), info = id)
    session$setInputs(save = 1L)
  })
  got <- ap_run(open_study(s$meta$study_id), names(cases))
  for (id in names(cases)) {
    is <- ap_read(cases[[id]], got[[id]])
    want <- ap_plain(cases[[id]], z$adam)
    expect(ap_same(is, want), sprintf("%s: %s\nplain R: %s", id, ap_say(is), ap_say(want)))
  }
})

test_that("not written before it is whole and right: said at the field, what is typed stays, and leaving is asked about", {
  skip_on_cran()
  skip_if_quick()
  local_home()
  s <- ac_study()
  file <- ac_file(s)
  shiny::testServer(server_for(s$meta$study_id), {
    open_report(session, "T-R1", nav = "make", step = "ard")
    tpl_reopen(session, "T-R1")
    was <- ac_report(session)
    cid <- ac_add(session, output, list(id = "SEX", method = "continuous"))
    # (the template has an analysis SEX; no variable is chosen.  The card began with the template's
    # first data row and its groups)
    expect_match(ac_said(output, cid, "id"), "The report has an analysis SEX already", fixed = TRUE)
    expect_match(ac_said(output, cid), "Not in the report yet. Still to fill in: Analysis variables.", fixed = TRUE)
    expect_identical(ac_report(session), was)
    expect_match(shiny::isolate(session$userData$leaving_loses()), "The analysis SEX is not in the report yet.", fixed = TRUE)
    # (a save goes on without it, and says so; the card keeps what was typed)
    session$setInputs(save = 1L)
    expect_identical(ac_file(s), file)
    expect_match(shiny::isolate(session$userData$leaving_loses()), "The analysis SEX is not in the report yet.", fixed = TRUE)
    ap_set(session, paste0(cid, "__method"), "missing")
    h <- ac_html(session, output)
    expect_identical(ac_cards(h)[["SEX"]], cid)
    expect_identical(shown_value(h, paste0(cid, "__method")), "missing")
    ap_set(session, paste0(cid, "__method"), "continuous")
    # (whole and right: written at once, nothing more is said)
    ap_set(session, paste0(cid, "__variables"), "AGE")
    ap_set(session, paste0(cid, "__id"), "AGE1")
    expect_identical(ac_said(output, cid), "")
    expect_length(shiny::isolate(session$userData$leaving_loses()), 0L)
    expect_identical(ac_report(session)$ard$analyses,
                     list(list(id = "AGE1", method = "continuous", data = "adsl_sub", by = "TRT01A", variables = "AGE")))
    # (a written one changed to what cannot be: the report keeps it as it was)
    ap_set(session, paste0(cid, "__variables"), c("AGE", "NOPE"))
    expect_match(ac_said(output, cid, "variables"), "NOPE", fixed = TRUE)
    expect_match(ac_said(output, cid), "the report keeps the analysis as it was", fixed = TRUE)
    expect_identical(ac_report(session)$ard$analyses[[1L]]$variables, "AGE")
    # (another report asked for: Cancel keeps what is typed; going on lets it go)
    session$setInputs(target = "T-R2")
    expect_identical(shiny::isolate(session$userData$current()), "T-R1")
    session$setInputs(switch_cancel = 1L, target = "T-R1")
    expect_match(ac_said(output, cid, "variables"), "NOPE", fixed = TRUE)
    session$setInputs(target = "T-R2")
    session$setInputs(switch_save = 1L)
    expect_identical(shiny::isolate(session$userData$current()), "T-R2")
    expect_length(shiny::isolate(session$userData$leaving_loses()), 0L)
    expect_length(ac_cards(ac_html(session, output)), 0L)
  })
  a <- open_study(s$meta$study_id)$planner$spec$outputs[["T-R1"]]$ard$analyses[[1L]]
  expect_identical(c(a$id, a$variables), c("AGE1", "AGE"))
  expect_false(any(grepl("NOPE", unlist(lapply(c("T-R1", "T-R2"), function(id) ac_file(s, id))))))
})

test_that("an edit and a remove leave the other analyses and the template's as they are, byte for byte", {
  skip_on_cran()
  skip_if_quick()
  local_home()
  s <- ac_study(more = c(
    "analysis:",
    "  - {id: OLD1, method: continuous, data: adsl_sub, by: TRT01A, variables: AGE, post: !r 'dplyr::filter(stat_name == \"mean\")'}",
    "  - {id: ADDED, method: categorical, data: adsl_sub, by: TRT01A, variables: RACE, where: {AGE: '>= 65'}}",
    "  - {id: BIGN, label: Subjects}"))
  file <- ac_file(s)
  # (an analysis's lines: from its id to the next item, or the next key)
  part <- function(x, id) {
    k <- match(paste0("  - id: ", id), x)
    x[k:(k + match(FALSE, startsWith(x[-seq_len(k)], "    "), nomatch = length(x) - k + 1L) - 1L)]
  }
  shiny::testServer(server_for(s$meta$study_id), {
    open_report(session, "T-R1", nav = "make", step = "ard")
    tpl_reopen(session, "T-R1")
    h <- ac_html(session, output)
    expect_identical(names(ac_cards(h)), "ADDED")
    expect_length(gregexpr("rp-an-file", h, fixed = TRUE)[[1L]], 2L)
    cid <- ac_cards(h)[["ADDED"]]
    # (the template's own analyses are not listed)
    expect_false(grepl(">CAT<|>SEX</code>", sub("^.*rp-an-head", "", h)))
    # (the page says what was drawn back: no edit)
    do.call(session$setInputs, sent_inputs(h))
    expect_false(shiny::isolate(session$userData$dirty()))
    ap_set(session, paste0(cid, "__statistics"), c("n", "p"))
    session$setInputs(save = 1L)
    now <- ac_file(s)
    for (id in c("OLD1", "BIGN")) expect_identical(part(now, id), part(file, id))
    expect_identical(setdiff(now, file), c("    statistics:", "      - 'n'", "      - p"))
    expect_true(all(file %in% now))
    ap_set(session, paste0(cid, "__remove"), 1L)
    expect_identical(vapply(ac_report(session)$ard$analyses, .item_id, ""), c("OLD1", "BIGN"))
    expect_length(ac_cards(ac_html(session, output)), 0L)
    session$setInputs(save = 2L)
    for (id in c("OLD1", "BIGN")) expect_identical(part(ac_file(s), id), part(file, id))
  })
})

test_that("saved and opened again it is the same report; drawn and sent back, nothing is written", {
  skip_on_cran()
  skip_if_quick()
  local_home()
  s <- ac_study()
  made <- NULL
  shiny::testServer(server_for(s$meta$study_id), {
    open_report(session, "T-R1", nav = "make", step = "ard")
    tpl_reopen(session, "T-R1")
    ac_add(session, output, list(id = "ADDED", method = "categorical", variables = "RACE",
                                 where = tflspec::tfl_r("AGE >= 65")))
    session$setInputs(save = 1L)
    made <<- ac_report(session)
  })
  expect_identical(vapply(made$ard$analyses, .item_id, ""), "ADDED")
  expect_identical(open_study(s$meta$study_id)$planner$spec$outputs[["T-R1"]], made)
  file <- ac_file(s)
  shiny::testServer(server_for(s$meta$study_id), {
    open_report(session, "T-R1", nav = "make", step = "ard")
    tpl_reopen(session, "T-R1")
    do.call(session$setInputs, sent_inputs(ac_html(session, output)))
    expect_false(shiny::isolate(session$userData$dirty()))
    expect_identical(ac_report(session), made)
    session$setInputs(save = 1L)
  })
  expect_identical(ac_file(s), file)
})

test_that("an edit in a card works out its own report alone, no more than an argument's edit does", {
  skip_on_cran()
  skip_if_quick()
  local_home()
  s <- ac_study()
  asked <- character()
  resolve <- tflspec::tfl_resolve_output
  local_mocked_bindings(tfl_resolve_output = function(output, study, ...) {
    asked <<- c(asked, output$id)
    resolve(output, study, ...)
  }, .package = "tflspec")
  shiny::testServer(server_for(s$meta$study_id), {
    open_report(session, "T-R1", nav = "make", step = "ard")
    tpl_reopen(session, "T-R1")
    cid <- ac_add(session, output, list(id = "ADDED", method = "categorical", variables = "RACE"))
    # (the reports resolved by one action)
    work <- function(action) {
      was <- length(asked)
      force(action)
      ac_html(session, output)
      asked[-seq_len(was)]
    }
    card <- work(ap_set(session, paste0(cid, "__variables"), "SEX"))
    # (a value sent again is no edit)
    expect_length(work(ap_set(session, paste0(cid, "__variables"), "SEX")), 0L)
    arg <- work({
      rv <- session$userData$rv
      o <- shiny::isolate(rv$p)$spec$outputs[["T-R1"]]
      o$template$args$continuous <- "AGE"
      rv$p <- .spec_set_output(shiny::isolate(rv$p), "T-R1", o)
      rv$bver <- shiny::isolate(rv$bver) + 1L
    })
    expect_identical(unique(card), "T-R1")
    expect_lte(length(card), length(arg))
  })
})
