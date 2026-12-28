# The data step's cards over what the model holds: a listing's data rows live
# in its ARD (its `data:` is the map of the row it prints), and a `derive:`
# (or `levels:`) is ONE text of the model where its table draws a map.  Each
# case: open, change one field, save, open again; the SPEC written is read
# back, and the parts nobody touched are the same lines.
skip_if_quick()

dd_out <- function(id, kind, body) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("spec_version: 3", paste("id:", id), paste("kind:", kind), paste("label:", id), body), f)
  tflspec::tfl_read_output(f)
}
dd_listing <- function(rows) {
  dd_out("L-1", "listing", c("template:", "  name: tflspec_v1/l_records", "  population: SAF", "  from: ADAE",
                             "  sort: [USUBJID, AESEQ]", "  columns:", "    - {vars: USUBJID, label: Subject, width: 30}",
                             "data:", rows))
}
dd_table <- function(rows) {
  dd_out("T-1", "table", c("template:", "  name: tflspec_v1/t_summary", "  population: SAF", "  by: TRT01A",
                           "  continuous: [AGE]", "data:", rows))
}
dd_figure <- function(rows) {
  dd_out("F-1", "figure", c("template:", "  name: tflspec_v1/f_km", "  population: SAF", "  param: OS",
                            "  by: TRT01A", "data:", rows))
}
# a fresh sample study holding report `o`
dd_study <- function(sid, o, env = parent.frame()) {
  home <- local_home(env)
  suppressMessages(create_sample_study(run = FALSE, home = home, study_id = sid))
  s <- open_study(sid)
  s$planner <- .spec_add_output(s$planner, o, label = o$id, population = "SAF")
  invisible(suppressMessages(save_study(s)))
}
# the report's SPEC as the study's file holds it (bytes, by lines)
dd_file <- function(sid, id) {
  s <- open_study(sid)
  f <- list.files(s$path, paste0("^", id, "[.]yml$"), recursive = TRUE, full.names = TRUE)
  f <- f[grepl("outputs", f)]
  readLines(f[[1L]], warn = FALSE)
}
# the report as the model holds it after the study is opened again
dd_model <- function(sid, id) open_study(sid)$planner$spec$outputs[[id]]

# open the report on its data step, run `edit(session, output)`, save
dd_session <- function(sid, id, edit = function(session, output) NULL, save = TRUE) {
  shiny::testServer(server_for(sid), {
    open_report(session, id, nav = "make", step = "data")
    tpl_reopen(session, id)
    session$flushReact()
    edit(session, output)
    if (save) session$setInputs(save = 1L)
  })
}
dd_draw <- function(session, output) {
  h <- paste(as.character(output$tpl_card_data$html), collapse = "")
  session$flushReact()
  h
}
# a table field's rows as drawn
dd_rows <- function(h, fid) {
  st <- sent_value(h, fid)
  if (is.null(st)) return(NULL)
  lapply(jsonlite::fromJSON(st, simplifyVector = FALSE)$rows, function(r) as.character(unlist(r)))
}
# a table field set to `rows` (a list of c(name, value)), as the page sends it
dd_send <- function(session, h, fid, rows) {
  st <- jsonlite::fromJSON(sent_value(h, fid), simplifyVector = FALSE)
  st$rows <- rows
  do.call(session$setInputs, stats::setNames(list(as.character(jsonlite::toJSON(st, auto_unbox = TRUE))), fid))
}
# the lines of `x` apart from those that start a key in `keys`'s block
dd_without <- function(x, keys) {
  out <- character()
  skip <- FALSE
  for (l in x) {
    if (grepl("^ {0,4}(- )?[a-z_]+:", l)) skip <- any(vapply(keys, function(k) grepl(paste0("^ {0,4}(- )?", k, ":"), l), NA))
    if (!skip) out <- c(out, l)
  }
  out
}

AGEG <- 'AGEG = ifelse(AGE >= 70, "70 or more", "under 70")'

test_that("a listing on l_records: the data step's cards stay after an edit, a second and a third, and after opening again", {
  dd_study("DM1", dd_listing("  - {id: lst_sub, where: !r 'AESEV == \"SEVERE\"'}"))
  before <- dd_file("DM1", "L-1")
  dd_session("DM1", "L-1", function(session, output) {
    h <- dd_draw(session, output)
    expect_match(h, "tpl_dc1__where", fixed = TRUE)
    session$setInputs(tpl_dc1__where = "AESEV == \"MILD\"")
    h <- dd_draw(session, output)
    expect_match(h, "tpl_dc1__derive", fixed = TRUE)
    dd_send(session, h, "tpl_dc1__derive", list(c("DAYS", "as.numeric(AENDT - ASTDT) + 1")))
    h <- dd_draw(session, output)
    expect_match(h, "tpl_dc1__derive", fixed = TRUE)
    session$setInputs(tpl_dc1__keep = c("USUBJID", "DAYS"))
  })
  after <- dd_file("DM1", "L-1")
  expect_true(any(grepl("MILD", after, fixed = TRUE)))
  expect_true(any(grepl("DAYS = as.numeric(AENDT - ASTDT) + 1", after, fixed = TRUE)))
  expect_identical(dd_without(after, c("data")), dd_without(before, c("data")))
  m <- dd_model("DM1", "L-1")
  expect_identical(m$ard$analysis_data[[1L]]$id, "lst_sub")
  expect_identical(m$data$source, "dataset")
  # (opened again: the cards are there and a further change works)
  dd_session("DM1", "L-1", function(session, output) {
    h <- dd_draw(session, output)
    expect_match(h, "tpl_dc1__derive", fixed = TRUE)
    expect_identical(dd_rows(h, "tpl_dc1__derive"), list(c("DAYS", "as.numeric(AENDT - ASTDT) + 1")))
    session$setInputs(tpl_dc1__where = "AESEV == \"MODERATE\"")
    expect_match(dd_draw(session, output), "tpl_dc1__derive", fixed = TRUE)
  })
  last <- dd_file("DM1", "L-1")
  expect_true(any(grepl("MODERATE", last, fixed = TRUE)))
  expect_true(any(grepl("DAYS = as.numeric(AENDT - ASTDT) + 1", last, fixed = TRUE)))
})

test_that("a listing with no data row of its own: the first row typed is kept, the report still opens", {
  dd_study("DM2", dd_out("L-1", "listing", c("template:", "  name: tflspec_v1/l_records", "  population: SAF",
                                              "  from: ADAE")))
  dd_session("DM2", "L-1", function(session, output) {
    h <- dd_draw(session, output)
    session$setInputs(tpl_dc1__where = "AESEV == \"SEVERE\"")
    expect_match(dd_draw(session, output), "tpl_dc1__derive", fixed = TRUE)
  })
  after <- dd_file("DM2", "L-1")
  expect_true(any(grepl("SEVERE", after, fixed = TRUE)))
  dd_session("DM2", "L-1", function(session, output) {
    expect_match(dd_draw(session, output), "tpl_dc1__derive", fixed = TRUE)
  }, save = FALSE)
})

test_that("a saved derive: is drawn by name and value, not as one blank-name row", {
  dd_study("DM3", dd_table(c("  - {id: adsl_sub, derive: {AGEG: !r 'ifelse(AGE >= 70, \"70 or more\", \"under 70\")'}}")))
  dd_session("DM3", "T-1", function(session, output) {
    h <- dd_draw(session, output)
    expect_identical(dd_rows(h, "tpl_dc1__derive"),
                     list(c("AGEG", 'ifelse(AGE >= 70, "70 or more", "under 70")')))
  }, save = FALSE)
})

test_that("opened and saved with no change: the report's file is the same, byte for byte", {
  dd_study("DM4", dd_table(c("  - {id: adsl_sub, derive: {AGEG: !r 'ifelse(AGE >= 70, \"70 or more\", \"under 70\")'}}")))
  before <- dd_file("DM4", "T-1")
  dd_session("DM4", "T-1", function(session, output) dd_draw(session, output))
  expect_identical(dd_file("DM4", "T-1"), before)
  dd_study("DM4b", dd_listing("  - {id: lst_sub, where: !r 'AESEV == \"SEVERE\"', derive: {DAYS: !r 'as.numeric(AENDT - ASTDT) + 1'}}"))
  before <- dd_file("DM4b", "L-1")
  dd_session("DM4b", "L-1", function(session, output) dd_draw(session, output))
  expect_identical(dd_file("DM4b", "L-1"), before)
})

test_that("two derived columns, one changed: the other and every name are as they were", {
  dd_study("DM5", dd_table(c("  - id: adsl_sub",
                            "    derive: {AGEG: !r 'ifelse(AGE >= 70, \"70 or more\", \"under 70\")', `my col`: !r 'AGE * 2', 年齢群: !r 'AGE > 65'}")))
  before <- dd_file("DM5", "T-1")
  dd_session("DM5", "T-1", function(session, output) {
    h <- dd_draw(session, output)
    rows <- dd_rows(h, "tpl_dc1__derive")
    expect_identical(vapply(rows, `[`, "", 1L), c("AGEG", "my col", "年齢群"))
    rows[[2L]][2L] <- "AGE * 3"
    dd_send(session, h, "tpl_dc1__derive", rows)
  })
  after <- dd_file("DM5", "T-1")
  expect_identical(sub("AGE \\* 3", "AGE * 2", after), before)
  expect_true(any(grepl("`my col` = AGE * 3", after, fixed = TRUE)))
  expect_true(any(grepl("年齢群 = AGE > 65", after, fixed = TRUE)))
  expect_true(any(grepl('AGEG = ifelse(AGE >= 70, "70 or more", "under 70")', after, fixed = TRUE)))
})

test_that("a figure's data row: one field changed, the rest of the file is the same", {
  dd_study("DM6", dd_figure(c("  - {id: adsl_sub, where: !r 'AGE >= 65', derive: {AGEG: !r 'AGE >= 70'}}")))
  before <- dd_file("DM6", "F-1")
  dd_session("DM6", "F-1", function(session, output) {
    h <- dd_draw(session, output)
    expect_identical(dd_rows(h, "tpl_dc1__derive"), list(c("AGEG", "AGE >= 70")))
    session$setInputs(tpl_dc1__where = "AGE >= 60")
  })
  after <- dd_file("DM6", "F-1")
  expect_identical(sub("AGE >= 60", "AGE >= 65", after, fixed = TRUE), before)
})

test_that("levels: is drawn by variable and values; one text that is no list of values is shown whole and never changed", {
  dd_study("DM7", dd_table(c("  - id: adsl_sub", "    levels: {SEX: [M, F]}")))
  before <- dd_file("DM7", "T-1")
  dd_session("DM7", "T-1", function(session, output) {
    h <- dd_draw(session, output)
    expect_identical(dd_rows(h, "tpl_dc1__levels"), list(c("SEX", "M\nF")))
  })
  expect_identical(dd_file("DM7", "T-1"), before)
})

test_that("a text that does not read as R is shown whole and an open and save leaves it", {
  o <- dd_table(c("  - {id: adsl_sub}"))
  o$ard$analysis_data[[1L]]$derive <- "AGEG = ifelse(AGE >= 70, "
  dd_study("DM8", o)
  before <- dd_file("DM8", "T-1")
  dd_session("DM8", "T-1", function(session, output) {
    h <- dd_draw(session, output)
    expect_identical(dd_rows(h, "tpl_dc1__derive"), list(c("", "AGEG = ifelse(AGE >= 70, ")))
  })
  expect_identical(dd_file("DM8", "T-1"), before)
})

test_that("a derive text is split by R's reader: names, calls with commas, strings with =, | in a condition, odd names", {
  one <- function(x) .dcard_shown("derive", x)
  s <- one('A = 1 | B = ifelse(X > 1 | Y == "a=b", "p, q", c(1, 2)) | `x y` = f(a = 1, b = 2)')
  expect_identical(names(s), c("A", "B", "x y"))
  expect_identical(as.character(unlist(s)), c("1", 'ifelse(X > 1 | Y == "a=b", "p, q", c(1, 2))', "f(a = 1, b = 2)"))
  expect_s3_class(s[[1L]], "tfl_r")
  j <- one("年齢群 = ifelse(AGE >= 65, \"高齢\", \"非高齢\")")
  expect_identical(names(j), "年齢群")
  expect_identical(as.character(unlist(j)), "ifelse(AGE >= 65, \"高齢\", \"非高齢\")")
  # (what is not read as R, a name twice, a piece with no name: as it is)
  for (bad in c("A = (", "A = 1 | A = 2", "1 + 2", "A = 1 | B", "")) expect_identical(one(bad), bad)
  # (and back: the names quoted when R needs it, in the order)
  expect_identical(.dcard_text_of("derive", s),
                   'A = 1 | B = ifelse(X > 1 | Y == "a=b", "p, q", c(1, 2)) | `x y` = f(a = 1, b = 2)')
  # (a key that is no map is as it is)
  expect_identical(.dcard_shown("where", "A = 1"), "A = 1")
})
