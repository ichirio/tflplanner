# The template cards' table fields (gui-checks-1, table screens): a field's
# column choices are its data row's dataset's, the card is not drawn again
# while a table is typed in, "(none)" on picks and tables, the report's data
# rows as objects(data), and a !series default shown light as candidates.

skip_on_cran()

tff_has_series <- function() {
  "tfl_arg_defs" %in% getNamespaceExports("tflspec") &&
    tryCatch(is.data.frame(tflspec::tfl_arg_defs(template = "tflspec_v1/t_summary")), error = function(e) FALSE)
}

# a study with tflspec's fictional ADaM data and a series template report
tff_study <- function(home, id, args, template = "tflspec_v1/t_summary") {
  skip_if_not_installed("cards")
  skip_if_not(tff_has_series(), "this tflspec has no series templates")
  d <- file.path(studies_root(home), id)
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae", "adtte")) {
    saveRDS(getExportedValue("tflspec", x), file.path(d, "adam", paste0(x, ".rds")))
  }
  invisible(tfl_ai_study_init(d, adam = "adam", study_id = id))
  invisible(tfl_copy_templates(d, series = test_series))
  s <- suppressMessages(open_study(d, home = home))
  o <- tflspec::tfl_output("T-TF-1", "table", template = list(name = template, args = args))
  s$planner <- suppressWarnings(.spec_add_output(s$planner, o))
  suppressMessages(save_study(s))
  id
}

# a table field's state as its input sends it
tff_state <- function(rows, kinds = c("pick", "text")) {
  as.character(jsonlite::toJSON(list(shape = "map", cols = c("key", "value"), kinds = kinds, rows = rows),
                                auto_unbox = TRUE))
}

# the HTML of one field of the card, from its id to the next field's "Add a row"
tff_field <- function(html, fid) {
  at <- regexpr(paste0("id=\"", fid, "\""), html, fixed = TRUE)
  if (at < 0) return("")
  rest <- substring(html, at)
  end <- regexpr("rp-tbl-addrow", rest, fixed = TRUE)
  if (end < 0) rest else substring(rest, 1L, end)
}

test_that("a template's data rows: their ids and datasets, a {param} filled, the report's own after", {
  skip_if_not(tff_has_series(), "this tflspec has no series templates")
  # (with the template's params, as the app calls it: a dataset left at its default)
  r <- .tpl_data_rows("tflspec_v1/t_summary", params = .tpl_params("tflspec_v1/t_summary"))
  expect_identical(r$id, "adsl_sub")
  expect_identical(r$from, "ADSL")
  r <- .tpl_data_rows("tflspec_v1/t_hierarchy", args = list(from = "ADAE"),
                      params = .tpl_params("tflspec_v1/t_hierarchy"))
  expect_identical(r$id, c("adsl_sub", "rec_sub"))
  expect_identical(r$from, c("ADSL", "ADAE"))
  # (from: "{from}" -- the report's argument, else the param's default, else NA)
  r <- .tpl_data_rows("tflspec_v1/t_hierarchy", args = list(from = "ADAE"))
  expect_identical(r$from[r$id == "rec_sub"], "ADAE")
  r <- .tpl_data_rows("tflspec_v1/t_hierarchy", params = list(from = list(default = "ADCM")))
  expect_identical(r$from[r$id == "rec_sub"], "ADCM")
  expect_true(is.na(.tpl_data_rows("tflspec_v1/t_hierarchy", params = list())$from[2L]))
  # (the report's own rows after the template's; a row of the same id once)
  own <- list(list(id = "adsl_itt", from = "ADSL"), list(id = "adsl_sub", from = "ADSL"))
  expect_identical(.tpl_data_rows("tflspec_v1/t_summary", own = own)$id, c("adsl_sub", "adsl_itt"))
  # (old data steps, a map: not rows)
  expect_identical(.tpl_data_rows("tflspec_v1/t_summary", own = list())$id, "adsl_sub")
  # (a template of no series: none)
  expect_identical(nrow(.tpl_data_rows("demog")), 0L)
  expect_null(.tpl_series_file("no_such/x"))
})

test_that("a table field's columns are its data row's dataset's, the report's data its row ids", {
  data <- list(ADSL = data.frame(USUBJID = 1, TRT01A = "A", AGE = 1),
               ADAE = data.frame(USUBJID = 1, AEDECOD = "x"))
  rows <- data.frame(id = c("adsl_sub", "rec_sub"), from = c("ADSL", "ADAE"), stringsAsFactors = FALSE)
  ctx <- .tpl_table_ctx(data, NULL, rows = rows)
  expect_identical(.choice_values("vars(adsl_sub)", ctx), c(USUBJID = "USUBJID", TRT01A = "TRT01A", AGE = "AGE"))
  expect_identical(unname(.choice_values("vars(rec_sub)", ctx)), c("USUBJID", "AEDECOD"))
  # (objects(data): the data rows' ids, not the datasets' names)
  expect_identical(unname(.choice_values("objects(data)", ctx)), c("adsl_sub", "rec_sub"))
  expect_identical(unname(.choice_values("study_data", ctx)), c("ADSL", "ADAE"))
  # (no rows: the dataset the id begins with, as #717's fix; a dataset's name itself)
  ctx0 <- .tpl_table_ctx(data, NULL)
  expect_identical(unname(.choice_values("vars(adsl_sub)", ctx0)), c("USUBJID", "TRT01A", "AGE"))
  expect_identical(unname(.choice_values("vars(ADAE)", ctx0)), c("USUBJID", "AEDECOD"))
  # (nothing it can name: every column, as before)
  expect_setequal(unname(.choice_values("vars(zz_sub)", ctx0)), c("USUBJID", "TRT01A", "AGE", "AEDECOD"))
  skip_if_not(tff_has_series(), "this tflspec has no series templates")
  prm <- .tpl_params("tflspec_v1/t_summary")
  ctx <- .tpl_table_ctx(data, NULL, rows = .tpl_data_rows("tflspec_v1/t_summary"), params = prm)
  spec <- .tpl_table_spec(prm$labels, ctx)
  expect_identical(unname(.choice_vec(spec$choices[[1L]])), c("USUBJID", "TRT01A", "AGE"))
  expect_identical(unname(.choice_values(prm$denominator$sources, ctx)), "adsl_sub")
})

test_that("a !series default's value is the study's copy's, else the source's", {
  skip_if_not(tff_has_series(), "this tflspec has no series templates")
  prm <- .tpl_params("tflspec_v1/t_summary")
  expect_identical(prm$formats$series, "formats")
  expect_null(prm$labels$series)
  sv <- .tpl_series_value(list(study = list()), "tflspec_v1/t_summary", prm$formats)
  expect_identical(sv, tflspec::tfl_series_read("tflspec_v1")$values$formats)
  # a study with no copy of the series: the source's
  dir <- withr::local_tempdir()
  expect_identical(.tpl_series_value(list(study = list(), dir = dir), "tflspec_v1/t_summary", prm$formats), sv)
  # its copy, changed: the copy's
  invisible(tfl_copy_templates(dir, "tflspec_v1/t_summary"))
  tfl_series_values_set(dir, "tflspec_v1", list(formats = list(mean = 3L)))
  own <- list(study = list(), dir = dir)
  expect_identical(.tpl_series_value(own, "tflspec_v1/t_summary", prm$formats), list(mean = 3L))
  # (no series default, no series template: none)
  expect_null(.tpl_series_value(list(), "tflspec_v1/t_summary", prm$labels))
  expect_null(.tpl_series_value(list(), "demog", prm$formats))
})

test_that("a map's candidates are light rows: only the values typed over are read back", {
  spec <- .tbl_spec("map<string,number|string>", def = list(free = TRUE))
  cand <- list(N = 0, mean = 2, sd = 3)
  html <- as.character(.field_table("f", spec, NULL, candidates = cand))
  expect_match(html, "rp-tbl-cand", fixed = TRUE)
  expect_match(html, "placeholder=\"2\"", fixed = TRUE)
  expect_match(html, "value=\"mean\"", fixed = TRUE)
  # (the value's entry in its candidate's place, the candidate behind it; its own row after)
  b <- .tbl_cand_rows(spec, .tbl_rows(spec, list(xx = 4, mean = 1)), cand)
  expect_identical(lapply(b, `[[`, "cells"), list(c("N", ""), c("mean", "1"), c("sd", ""), c("xx", "4")))
  expect_identical(vapply(b, `[[`, NA, "cand"), c(TRUE, FALSE, TRUE, FALSE))
  expect_identical(b[[2L]]$ph, c("", "2"))
  expect_null(b[[4L]]$ph)
  # (what the field sends: the blank candidates are no entries)
  st <- list(shape = "map", cols = c("key", "value"), kinds = spec$kinds,
             rows = lapply(b, `[[`, "cells"))
  expect_identical(.tbl_read(st), list(mean = 1, xx = 4))
  st$rows <- list(c("N", ""), c("mean", ""), c("sd", ""))
  expect_null(.tbl_read(st))
  # (no candidates, or a table that is no map: the value's rows alone)
  expect_identical(length(.tbl_cand_rows(spec, list(c("a", "1")))), 1L)
  rs <- .tbl_spec("rows<a, b>")
  expect_identical(length(.tbl_cand_rows(rs, list(), cand)), 0L)
})

test_that("pick, picks and table fields offer \"(none)\"; a table drawn for it is no edit", {
  pick <- shiny::selectizeInput("p", "P", c("", "adsl_sub"))
  html <- as.character(.tpl_none_wrap(pick, "p", "pick", list(name = "p"), FALSE))
  # (the button, as every field has it; no item while it has a value)
  expect_match(html, "tplNone(&#39;p&#39;, this)", fixed = TRUE)
  expect_false(grepl("value=\"(none)\"", html, fixed = TRUE))
  picks <- shiny::selectizeInput("q", "Q", c("a", "b"), multiple = TRUE)
  expect_match(as.character(.tpl_none_wrap(picks, "q", "picks", list(name = "q"), TRUE)),
               "value=\"(none)\" selected", fixed = TRUE)
  tbl <- shiny::div(class = "form-group shiny-input-container", shiny::div(class = "rp-tbl", id = "tb"))
  html <- as.character(.tpl_none_wrap(tbl, "tb", "table", list(name = "tb"), TRUE))
  expect_match(html, "tplNone(&#39;tb&#39;, this)", fixed = TRUE)
  expect_match(html, "tpl-tbl-field", fixed = TRUE)
  expect_match(html, "none-note none-on", fixed = TRUE)
  # (not on a required one)
  expect_identical(as.character(.tpl_none_wrap(tbl, "tb", "table", list(required = TRUE), FALSE)),
                   as.character(tbl))
  expect_true(.tpl_table_none_drawn("table", NULL, tflspec::tfl_unset()))
  expect_false(.tpl_table_none_drawn("table", list(a = 1), tflspec::tfl_unset()))
  expect_false(.tpl_table_none_drawn("table", NULL, list(a = 1)))
  expect_true(.is_unset(.tpl_value("(none)", "table", list(name = "x"))))
  expect_true(.is_unset(.tpl_value("(none)", "pick", list(name = "x"))))
})

test_that("a summary card (demog's arguments): its columns ADSL's, its denominator a data row, formats light, (none), typing not cut", {
  home <- local_home()
  id <- tff_study(home, "GTF1", list(by = "TRT01A", continuous = "AGE", population = "SAF"))
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(target = "T-TF-1", nav = "make", step = "content", content_nav = "content")
    card <- function() tpl_cards_html(output)
    html <- card()
    # (1) the labels' columns: ADSL's only
    lab <- tff_field(html, "tpl_tflspec_v1_t_summary__labels")
    expect_match(lab, "value=\"AGE\"", fixed = TRUE)
    expect_false(grepl("AEDECOD", lab, fixed = TRUE))
    expect_false(grepl("PARAMCD", lab, fixed = TRUE))
    # (4) the denominator: the data row adsl_sub, not a dataset's name
    expect_match(html, "<option value=\"adsl_sub\"", fixed = TRUE)
    # (8) formats: the series' values light
    fm <- tff_field(html, "tpl_tflspec_v1_t_summary__formats")
    expect_match(fm, "rp-tbl-cand", fixed = TRUE)
    expect_match(fm, "placeholder=\"2\"", fixed = TRUE)
    # (3) "(none)" on the table and on the pick
    expect_match(html, "tplNone(&#39;tpl_tflspec_v1_t_summary__labels&#39;, this)", fixed = TRUE)

    # (2) the first value typed: written, the card not drawn again until the table is left
    session$setInputs(`tpl_tflspec_v1_t_summary__labels` = tff_state(list(c("AGE", "Age (y"))))
    expect_identical(.tpl_of(rv$p, "T-TF-1")$args$labels, list(AGE = "Age (y"))
    expect_false(grepl("Age (y", card(), fixed = TRUE))
    session$setInputs(`tpl_tflspec_v1_t_summary__labels` = tff_state(list(c("AGE", "Age (years)"))))
    expect_identical(.tpl_of(rv$p, "T-TF-1")$args$labels, list(AGE = "Age (years)"))
    expect_false(grepl("Age (years)", card(), fixed = TRUE))
    session$setInputs(tpl_tbl_left = "tpl_tflspec_v1_t_summary__labels")
    expect_match(card(), "value=\"Age (years)\"", fixed = TRUE)

    # (8) an entry typed over is the report's; the others stay the series'; cleared, it goes back
    fstate <- function(mean) tff_state(list(c("N", ""), c("mean", mean), c("sd", "")), c("text", "number_text"))
    session$setInputs(`tpl_tflspec_v1_t_summary__formats` = fstate("1"))
    expect_identical(.tpl_of(rv$p, "T-TF-1")$args$formats, list(mean = 1))
    session$setInputs(`tpl_tflspec_v1_t_summary__formats` = fstate(""))
    expect_false("formats" %in% names(.tpl_of(rv$p, "T-TF-1")$args))

    # (3) "(none)" on a table: !unset; the empty table it is drawn as is no edit
    session$setInputs(`tpl_tflspec_v1_t_summary__labels__none` = TRUE)
    expect_true(.is_unset(.tpl_of(rv$p, "T-TF-1")$args$labels))
    session$setInputs(`tpl_tflspec_v1_t_summary__labels` = tff_state(list()))
    expect_true(.is_unset(.tpl_of(rv$p, "T-TF-1")$args$labels))
    # (and on the denominator's pick)
    session$setInputs(`tpl_tflspec_v1_t_summary__denominator` = "(none)")
    expect_true(.is_unset(.tpl_of(rv$p, "T-TF-1")$args$denominator))
  })
})

test_that("a table field whose default is written out says the report's own value once the table is left", {
  home <- local_home()
  id <- tff_study(home, "GTF4", list(population = "SAF", by = "TRT01A", hierarchy = c("AEBODSYS", "AEDECOD"),
                                     sort_by = "frequency"), "tflspec_v1/t_hierarchy")
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(target = "T-TF-1", nav = "make", step = "content", content_nav = "content")
    fid <- "tpl_tflspec_v1_t_hierarchy__sort_by"
    # (the badge stands on the label's line, before the field)
    badge <- function() {
      x <- strsplit(tpl_cards_html(output), paste0("id=\"", fid, "\""), fixed = TRUE)[[1L]][1L]
      at <- gregexpr("rp-tpl-badge-[a-z]+", x)
      utils::tail(regmatches(x, at)[[1L]], 1L)
    }
    set <- function(...) do.call(session$setInputs, stats::setNames(list(
      tff_state(list(...), c("pick", "pick"))), fid))
    expect_identical(badge(), "rp-tpl-badge-default")
    set(c("AEBODSYS", "levels"), c("AEDECOD", "frequency"))
    expect_identical(unlist(.tpl_of(rv$p, "T-TF-1")$args$sort_by), c(AEBODSYS = "levels", AEDECOD = "frequency"))
    session$setInputs(tpl_tbl_left = fid)
    expect_identical(badge(), "rp-tpl-badge-own")
    set(c("", "frequency"))
    session$setInputs(tpl_tbl_left = paste0(fid, " "))
    expect_identical(badge(), "rp-tpl-badge-default")
  })
})

test_that("a map takes an edit as the page sends it: the session lives, a renamed row is kept", {
  home <- local_home()
  id <- tff_study(home, "GTF2", list(by = "TRT01A", continuous = "AGE"), template = "tflspec_v1/t_dm_baseline")
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(target = "T-TF-1", nav = "make", step = "content", content_nav = "content")
    tpl_cards_html(output)
    args <- function() .tpl_of(rv$p, "T-TF-1")$args
    # (the field as it is drawn, one text of it changed by hand)
    state <- function(a, from, to) {
      x <- .tpl_params("tflspec_v1/t_dm_baseline")[[a]]
      st <- as.character(jsonlite::toJSON(.tpl_table_state(.tpl_drawn_value(rv$p, "T-TF-1", args(), x), x),
                                          auto_unbox = TRUE))
      expect_match(st, paste0("\"", from, "\""), fixed = TRUE)
      sub(paste0("\"", from, "\""), paste0("\"", to, "\""), st, fixed = TRUE)
    }
    # (an error in an observer ends the app's session; here it is no more than
    # a warning, so none may come)
    # map<...>, its default shown: only a name changed
    st <- state("cells", "Mean (SD)", "Mean (Std Dev)")
    expect_no_warning(session$setInputs(`tpl_tflspec_v1_t_dm_baseline__cells` = st))
    expect_identical(names(args()$cells), c("n", "Mean (Std Dev)", "Median", "Min, Max"))
    # (taken back: the default again, nothing written)
    session$setInputs(`tpl_tflspec_v1_t_dm_baseline__cells` = state("cells", "Mean (Std Dev)", "Mean (SD)"))
    expect_null(args()$cells)
  })
})

test_that("a map argument with a name changed is not its default", {
  x <- list(name = "cells", default = list(n = "{N}", "Mean (SD)" = "{mean} ({sd})"))
  renamed <- list(n = "{N}", "Mean (Std Dev)" = "{mean} ({sd})")
  expect_identical(.tpl_set_arg(list(), x, renamed), list(cells = renamed))
  expect_length(.tpl_set_arg(list(cells = renamed), x, x$default), 0L)
  # (values with no names, as a field reads them back: the default still)
  y <- list(name = "breaks", default = c("a", "b"))
  expect_length(.tpl_set_arg(list(), y, c("a", "b")), 0L)
  # (the comparison of a table's rows: its names are among what it says)
  cells <- .tpl_params("tflspec_v1/t_summary")$cells
  d <- cells$default
  expect_identical(.tpl_table_key(d, cells), .tpl_table_key(cells$default, cells))
  names(d)[[2L]] <- "Mean (Std Dev)"
  expect_false(identical(.tpl_table_key(d, cells), .tpl_table_key(cells$default, cells)))
})

test_that("a table whose default entries are R shows their code, and an edit of one row leaves the others as they were", {
  skip_if_not(tff_has_series(), "this tflspec has no series templates")
  json <- function(st) as.character(jsonlite::toJSON(st, auto_unbox = TRUE))
  # (value labels of the demographics: SEX: !r study$codelists$SEX, ...)
  x <- .tpl_params("tflspec_v1/t_dm_baseline")$value_labels
  st <- .tpl_table_state(x$default, x)
  expect_identical(st$rows[[1L]], c("SEX", "study$codelists$SEX"))
  st$rows[[2L]][[1L]] <- "AGEGR2"
  v <- .tpl_set_arg(list(), x, .tpl_field_arg(json(st), "table", x, x$default, echo = FALSE))$value_labels
  expect_identical(names(v)[1:3], c("SEX", "AGEGR2", "RACE"))
  expect_identical(v$SEX, tflspec::tfl_r("study$codelists$SEX"))
  expect_match(.tpl_yaml_block(list(value_labels = v)), "SEX: !r study$codelists$SEX", fixed = TRUE)
  # no template's table shows R's own text of a tagged value (found by the
  # series: a new template too)
  for (t in unlist(lapply(c("table", "listing", "figure"), function(k) .tpl_list(k)$name))) {
    for (p in .tpl_params(t)) {
      if (!identical(.tpl_type(p), "table") || is.null(p$default)) next
      expect_no_match(json(.tpl_table_state(p$default, p)), "list(value =", fixed = TRUE,
                      info = paste(t, p$name))
    }
  }
})

# A cell's text as the page has it: a one-line field drops line breaks, and
# so sends another text than the one it was given
cell_sent <- function(kind, text) {
  h <- as.character(.tbl_cell(kind, text))
  if (startsWith(h, "<textarea")) {
    x <- sub("</textarea>$", "", sub("^<textarea[^>]*>", "", h))
    return(htmltools_unescape(sub("^\n", "", x)))
  }
  gsub("\n", "", htmltools_unescape(sub("^.* value=\"([^\"]*)\".*$", "\\1", h)))
}
htmltools_unescape <- function(x) {
  for (e in list(c("&#10;", "\n"), c("&quot;", "\""), c("&lt;", "<"), c("&gt;", ">"), c("&amp;", "&"))) {
    x <- gsub(e[1L], e[2L], x, fixed = TRUE)
  }
  x
}

test_that("a table's cell of several lines comes back as it was: a report only opened is not edited", {
  for (kind in c("string", "r")) {
    for (text in c("{col}", "{col}\n(N={n})\nn (%)", "\nn (%)", "a < b & \"c\"\nd", "last\n")) {
      expect_identical(cell_sent(kind, text), text, label = paste(kind, encodeString(text)))
    }
  }
  # (one line: a one-line field, its suggestions with it)
  expect_match(as.character(.tbl_cell("string", "{col}")), "<input", fixed = TRUE)
  h <- as.character(.tbl_cell("string", "a\nb\nc"))
  expect_match(h, "rp-tbl-cell", fixed = TRUE)
  expect_match(h, "rows=\"3\"", fixed = TRUE)
})

test_that("a printed text's indent is kept, a name's spaces are not", {
  st <- list(shape = "rows", cols = c("line", "cols", "text"), kinds = c("text", "text", "text"),
             rows = list(c("2", " row_label ", "  Preferred Term "), c("3", "x", "  ")))
  expect_identical(.tbl_read(st), list(list(line = "2", cols = "row_label", text = "  Preferred Term"),
                                       list(line = "3", cols = "x")))
})

test_that("a pick of several shows the values chosen first, in the report's order", {
  options_of <- function(choices, chosen) {
    h <- as.character(shiny::selectizeInput("p", "P", .chosen_first(choices, chosen), selected = chosen, multiple = TRUE))
    m <- regmatches(h, gregexpr("<option value=\"[^\"]*\" selected", h))[[1L]]
    list(sent = gsub("^<option value=\"|\" selected$", "", m),
         all = lengths(regmatches(h, gregexpr("<option ", h))))
  }
  # (the data's order is a, b, c; the report's is c, a)
  expect_identical(options_of(c("a", "b", "c"), c("c", "a")), list(sent = c("c", "a"), all = 3L))
  expect_identical(options_of(c(A = "a", B = "b", C = "c"), c("c", "a")), list(sent = c("c", "a"), all = 3L))
  expect_identical(names(.chosen_first(c(A = "a", B = "b", C = "c"), c("c", "a"))), c("C", "A", "B"))
  # (groups; a value the choices do not have; nothing chosen; all chosen)
  expect_identical(options_of(list(G = c("a", "b"), H = c("c", "d")), c("d", "a")), list(sent = c("d", "a"), all = 4L))
  expect_identical(options_of(c("a", "b"), c("z", "b")), list(sent = c("z", "b"), all = 3L))
  expect_identical(.chosen_first(c("a", "b"), character()), c("a", "b"))
  expect_identical(options_of(c("a", "b"), c("b", "a")), list(sent = c("b", "a"), all = 2L))
})

test_that("SR1461 t_hierarchy's sort_by, one word or a map, is as it was after the card is opened and the study saved", {
  skip_if_not(tff_has_series(), "this tflspec has no series templates")
  home <- local_home()
  fid <- "tpl_tflspec_v1_t_hierarchy__sort_by"
  base <- list(from = "ADAE", population = "SAF", by = "TRT01A", hierarchy = c("AEBODSYS", "AEDECOD"))
  # what is written, and the rows its table shows (nothing written: the default;
  # one word for every variable: a row with no variable)
  cases <- list(none = list(NULL, list(c("", "frequency"))),
                word = list("levels", list(c("", "levels"))),
                map = list(list(AEDECOD = "levels"), list(c("AEDECOD", "levels"))),
                all = list(list(AEBODSYS = "frequency", AEDECOD = "levels"),
                           list(c("AEBODSYS", "frequency"), c("AEDECOD", "levels"))))
  for (k in names(cases)) {
    id <- tff_study(home, paste0("GTF-SB-", k), c(base, list(sort_by = cases[[k]][[1L]])[!is.null(cases[[k]][[1L]])]),
                    template = "tflspec_v1/t_hierarchy")
    f <- list.files(file.path(studies_root(home), id), "^T-TF-1[.]yml$", recursive = TRUE, full.names = TRUE)
    expect_length(f, 1L)
    before <- readLines(f)
    expect_identical(any(grepl("sort_by:", before, fixed = TRUE)), k != "none", info = k)
    shiny::testServer(server_for(id), {
      rv <- session$userData$rv
      session$setInputs(target = "T-TF-1", nav = "make", step = "content", content_nav = "content")
      html <- tpl_cards_html(output)
      args <- function() .tpl_of(rv$p, "T-TF-1")$args
      was <- args()
      # (the state the page's table holds as drawn, sent as the page sends it)
      st <- sub(paste0("^.* id=\"", fid, "\"[^>]* data-state=\"([^\"]*)\".*$"), "\\1", gsub("\n", " ", html))
      st <- gsub("&quot;", "\"", st, fixed = TRUE)
      expect_identical(lapply(jsonlite::fromJSON(st, simplifyVector = FALSE)$rows, unlist), cases[[k]][[2L]], info = k)
      do.call(session$setInputs, stats::setNames(list(st), fid))
      expect_identical(args(), was, info = k)
      session$setInputs(save = 1)
      expect_identical(readLines(f), before, info = k)
      # (another argument edited: the file is written, sort_by in it as it was)
      session$setInputs(tpl_tflspec_v1_t_hierarchy__any_row_label = "Any event")
      session$setInputs(save = 2)
      after <- readLines(f)
      expect_true(any(grepl("Any event", after, fixed = TRUE)), info = k)
      expect_identical(after[!grepl("Any event", after, fixed = TRUE)], before, info = k)
    })
  }
})

test_that("a map entry of several parts (a guard and its fallback) is kept when the field only echoes it", {
  g <- list(tflspec::tfl_r('N < 3 ~ "{mean} (-)"'), "{mean} ({sd})")
  shown <- list(n = "{N}", `Mean (SD)` = g, Median = "{median}")
  prm <- list(name = "cells", type = "map<string,string>", input = "table", default = shown)
  spec <- .tbl_spec("map<string,string>", def = prm)
  st <- function(rows) list(shape = "map", cols = spec$cols, kinds = spec$kinds, rows = rows)
  rows <- .tbl_rows(spec, shown)
  # (shown = written: the field's own rows say the value back, the guard kept)
  expect_identical(.tpl_field_arg(st(rows), "table", prm, shown, echo = FALSE), shown)
  # (another row typed over: that row new, the guarded one as it was)
  r2 <- rows
  r2[[3L]][2L] <- "{median:.1f}"
  v <- .tpl_field_arg(st(r2), "table", prm, shown, echo = FALSE)
  expect_identical(v[["Mean (SD)"]], g)
  expect_identical(v[["Median"]], "{median:.1f}")
  # (the guarded row typed over: what is typed)
  r3 <- rows
  r3[[2L]][2L] <- "{mean}"
  expect_identical(.tpl_field_arg(st(r3), "table", prm, shown, echo = FALSE)[["Mean (SD)"]], "{mean}")
  # (the field draws the guarded row's text read only, the others as they are)
  html <- as.character(.field_table("f", spec, shown))
  expect_equal(lengths(regmatches(html, gregexpr("rp-tbl-locked", html, fixed = TRUE))), 1L)
  expect_match(html, "readonly", fixed = TRUE)
  expect_true(.tbl_row_locked(spec, shown, c("Mean (SD)", "x")))
  expect_false(.tbl_row_locked(spec, shown, c("Median", "x")))
  # (a row taken away is not in the value; none of them is brought back)
  v4 <- .tpl_field_arg(st(rows[-1L]), "table", prm, shown, echo = FALSE)
  expect_identical(names(v4), c("Mean (SD)", "Median"))
  expect_identical(v4[["Mean (SD)"]], g)
})

test_that("every map argument of the shipped templates: shown = written, an entry typed over is the only change", {
  skip_if_not(tff_has_series(), "this tflspec has no series templates")
  n <- 0L
  for (nm in .tpl_series_templates()$name) {
    for (prm in .tpl_params(nm)) {
      d <- prm$default
      if (!identical(.tpl_type(prm), "table") || !is.list(d) || is.null(names(d)) || is.object(d)) next
      spec <- .tpl_table_spec(prm, value = d)
      if (is.null(spec) || !identical(spec$shape, "map")) next
      lab <- paste(nm, prm$name)
      st <- function(rows) list(shape = "map", cols = spec$cols, kinds = spec$kinds, rows = rows)
      rows <- .tbl_rows(spec, d)
      n <- n + 1L
      # (the default as the field draws it, sent back: nothing new)
      back <- .tpl_field_arg(st(rows), "table", prm, d, echo = FALSE)
      expect_identical(names(back), names(d), info = lab)
      expect_identical(.tpl_table_key(back, prm), .tpl_table_key(d, prm), info = lab)
      # (each row's text typed over: that entry is written as typed, the others as they were)
      for (i in seq_along(rows)) {
        r2 <- rows
        r2[[i]][2L] <- paste0(r2[[i]][2L], "x")
        v <- .tpl_field_arg(st(r2), "table", prm, d, echo = FALSE)
        expect_identical(names(v), names(d), info = lab)
        keep <- setdiff(seq_along(d), i)
        expect_equal(unname(v[keep]), unname(d[keep]), info = paste(lab, "row", i))
        expect_false(identical(v[[i]], d[[i]]), info = paste(lab, "row", i))
      }
    }
  }
  expect_gt(n, 3L)
})
