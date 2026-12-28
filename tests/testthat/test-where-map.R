# A condition written as a map ({AESER: Y}): its R for the field, and the form it is
# written back in (SR1535, tflplanner 3-6-3-3).

test_that("a condition's value is R text: a map by tflspec, a list of conditions joined", {
  expect_identical(.where_value_r(list(AESER = "Y")), 'AESER == "Y"')
  expect_identical(.where_value_r(list(AESEV = c("MODERATE", "SEVERE"), TRTEMFL = "Y")),
                   'AESEV %in% c("MODERATE", "SEVERE") & TRTEMFL == "Y"')
  expect_identical(.where_value_r(list(AESER = list("Y", NULL))), 'AESER %in% c("Y", NA, "")')
  expect_identical(.where_value_r(tflspec::tfl_r("AGE >= 65")), "AGE >= 65")
  expect_identical(.where_value_r(list(list(AESER = "Y"), tflspec::tfl_r("AESTDY > 1"))),
                   '(AESER == "Y") & (AESTDY > 1)')
  expect_null(.where_value_r(NULL))
  expect_identical(.filter_where_text(list(variable = "AGE", stat_name = c("mean", "sd"))),
                   'variable == "AGE" & stat_name %in% c("mean", "sd")')
})

test_that("a map is one only where the reader gave one", {
  expect_true(.is_where_map(list(AESER = "Y")))
  expect_false(.is_where_map(tflspec::tfl_r("AESER == 'Y'")))
  expect_false(.is_where_map(list(list(AESER = "Y"))))
  expect_false(.is_where_map("AESER"))
  expect_false(.is_where_map(list()))
})

test_that("what is written back: a map stays a map while the rows fit, a new condition is a map, !r stays !r", {
  w <- .where_value_write
  # was a map, still fits (the same variable's values changed): a map
  expect_identical(w('AESER == "Y" & TRTEMFL == "Y"', list(AESER = "Y")), list(AESER = "Y", TRTEMFL = "Y"))
  # was a map, no longer fits (a range, not, "or" of variables): !r
  expect_s3_class(w("AGE >= 65", list(AESER = "Y")), "tfl_r")
  expect_s3_class(w('AESER != "Y"', list(AESER = "Y")), "tfl_r")
  expect_s3_class(w('AESER == "Y" | TRTEMFL == "Y"', list(AESER = "Y")), "tfl_r")
  # none before: a map where the rows fit, else !r
  expect_identical(w('AESER == "Y"', NULL), list(AESER = "Y"))
  expect_s3_class(w("AGE >= 65", NULL), "tfl_r")
  # was !r / text / a list of conditions: it stays !r, even where it would fit a map
  expect_s3_class(w('AESER == "Y"', tflspec::tfl_r('AESER == "Y"')), "tfl_r")
  expect_s3_class(w('AESER == "Y"', 'AESER == "Y"'), "tfl_r")
  expect_s3_class(w('AESER == "Y"', list(tflspec::tfl_r("A"), tflspec::tfl_r("B"))), "tfl_r")
  # nothing: no condition
  expect_null(w(NA_character_, list(AESER = "Y")))
  expect_null(w("  ", NULL))
  # zero-padded codes stay text
  expect_identical(w('SITEID == "007"', NULL), list(SITEID = "007"))
})

test_that("two conditions are the same by the records they keep: names, blanks, not the text", {
  r <- tflspec::tfl_r
  same <- .cond_same
  # a map and its R; the order of the terms and of the values keeps the same records
  expect_true(same(list(AESER = "Y", AESEV = list("MILD", "MODERATE")), 'AESER == "Y" & AESEV %in% c("MILD", "MODERATE")'))
  expect_true(same('AESEV %in% c("B", "A") & AESER == "Y"', 'AESER == "Y" & AESEV %in% c("A", "B")'))
  # another variable with the same value is another condition (a map's values without its names are no key)
  expect_false(same(list(TRTEMFL = "Y"), r('AESER == "Y"')))
  expect_false(same(list(TRTEMFL = "Y"), list(AESER = "Y")))
  expect_false(same(list(AESER = "Y"), list(AESER = "N")))
  # what keeps other records is never the same: blanks
  expect_false(same('AESER != "Y"', '!(AESER %in% "Y")'))
  expect_false(same('AESER == ""', 'is.na(AESER) | AESER == ""'))
  expect_false(same('AESER %in% c("Y", NA)', 'AESER %in% c("Y", NA, "")'))
  expect_true(same('AESER %in% c("Y", NA, "")', list(AESER = list("Y", NULL))))
  expect_false(same('AESER %in% c("Y", NA, "")', list(AESER = "Y")))
  expect_true(same(NULL, NA_character_))
  expect_false(same(NULL, 'AESER == "Y"'))
  # a form that keeps other records than the one written is not kept
  map <- list(AESER = "Y")
  expect_identical(.where_keep_form(r('AESER != "Y"'), r('AESER == "Y"')), r('AESER != "Y"'))
  expect_identical(.where_keep_form(r('!(AESER %in% "Y")'), r('AESER != "Y"')), r('!(AESER %in% "Y")'))
  expect_identical(.where_keep_form(r('AESER %in% c("Y", NA, "")'), r('AESER %in% c("Y", NA)')), r('AESER %in% c("Y", NA, "")'))
  expect_identical(.where_keep_form(r('AESER == "Y"'), list(TRTEMFL = "Y")), map)
  expect_identical(.where_keep_form(r('TRTEMFL == "Y"'), list(TRTEMFL = "Y")), list(TRTEMFL = "Y"))
})

test_that("a rows table of conditions: a map is shown as the field shows it, a row nobody changed is written back as it stood", {
  r <- tflspec::tfl_r
  spec <- list(shape = "rows", cols = c("label", "where"), kinds = c("text", "r"))
  m <- list(AESER = "Y", AESEV = list("MILD", "MODERATE"))
  value <- list(list(label = "Mild or moderate", where = m), list(label = "Any", where = r("!is.na(AEDECOD)")))
  rows <- .tbl_rows(spec, value)
  expect_identical(rows[[1L]][[2L]], 'AESER == "Y" & AESEV %in% c("MILD", "MODERATE")')
  expect_identical(rows[[2L]][[2L]], "!is.na(AEDECOD)")
  # the field sends the cells back; another row's label changed
  typed <- list(list(label = "Mild or moderate", where = r(rows[[1L]][[2L]])), list(label = "All", where = r("!is.na(AEDECOD)")))
  got <- .tbl_keep_entries(typed, value)
  expect_identical(got[[1L]]$where, m)
  expect_identical(got[[2L]]$label, "All")
  expect_true(inherits(got[[2L]]$where, "tfl_r"))
  # the condition of a row changed: its form by the rule of one condition
  typed[[1L]]$where <- r('AESER == "N"')
  expect_identical(.tbl_keep_entries(typed, value)[[1L]]$where, list(AESER = "N"))
  typed[[1L]]$where <- r("AGE > 65")
  expect_identical(.tbl_keep_entries(typed, value)[[1L]]$where, r("AGE > 65"))
})

test_that("a condition field's value: the old value where the R says the same, a map while it fits, !r stays !r", {
  r <- tflspec::tfl_r
  map <- list(AESER = "Y")
  keep <- .where_keep_form
  # the same R: the old value itself (a map, an !r, a list of conditions)
  expect_identical(keep(r('AESER == "Y"'), map), map)
  expect_identical(keep(r('AESER == "Y"'), r('AESER == "Y"')), r('AESER == "Y"'))
  expect_identical(keep(r('SAFFL %in% c("N", NA, "")'), list(SAFFL = list("N", NULL))), list(SAFFL = list("N", NULL)))
  # changed: a map that still fits stays a map, one that does not becomes !r
  expect_identical(keep(r('AESER == "N"'), map), list(AESER = "N"))
  expect_identical(keep(r("AGE >= 65"), map), r("AGE >= 65"))
  # an !r that would fit stays !r; a new condition is a map where it fits
  expect_identical(keep(r('AESER == "N"'), r('AESER == "Y"')), r('AESER == "N"'))
  expect_identical(keep(r('AESER == "N"'), NULL), list(AESER = "N"))
})

test_that("a changed cell of a row: the form the item had, a data row's map with its R beside it", {
  r <- tflspec::tfl_r
  # a data row read from a file with a map: the map beside the R
  row <- tflspec::.where_in(list(AESER = "Y"))
  expect_s3_class(row, "tfl_r")
  was <- list(data_id = "a", where = 'AESER == "Y"')
  now <- list(data_id = "a", where = 'AESER == "N"')
  made <- list(id = "a", where = r('AESER == "N"'))
  got <- .cells_onto(list(id = "a", where = row), was, now, made, data_row = TRUE)$where
  expect_identical(attr(got, "tfl_where_form")$form, list(AESER = "N"))
  expect_identical(as.character(unclass(got)), 'AESER == "N"')
  # a range is !r; an old !r stays !r; a cell that did not change is not touched
  expect_identical(.cells_onto(list(id = "a", where = row), was, list(data_id = "a", where = "AGE > 65"),
                               list(id = "a", where = r("AGE > 65")), data_row = TRUE)$where, r("AGE > 65"))
  expect_identical(.cells_onto(list(id = "a", where = r('AESER == "Y"')), was, now, made, data_row = TRUE)$where, r('AESER == "N"'))
  expect_identical(.cells_onto(list(id = "a", where = row), was, was, list(id = "a", where = r('AESER == "Y"')), data_row = TRUE)$where, row)
  # an analysis item (no data row): a map stays a plain map
  expect_identical(.cells_onto(list(id = "A", where = list(AESER = "Y")), was, now, made)$where, list(AESER = "N"))
})

test_that("a map is shown to the fields as its R, and an untouched field sends no change", {
  expect_identical(.tpl_r_text(list(AESER = "Y")), 'AESER == "Y"')
  expect_identical(.cond_field_text(list(AESER = "Y")), 'AESER == "Y"')
  expect_identical(.cond_field_text(tflspec::tfl_r("AGE >= 65")), "AGE >= 65")
  expect_identical(.only_r_value(list(AESER = "Y"), cond = TRUE), list(AESER = "Y"))
  expect_s3_class(.only_r_value("AESER"), "tfl_r")
  prm <- list(def = list(input = "condition"))
  shown <- list(AESER = "Y", TRTEMFL = "Y")
  # the field as drawn, untouched: not written
  expect_null(.tpl_field_arg('AESER == "Y" & TRTEMFL == "Y"', "r", prm, shown))
  # edited to another value of the same variables: a map
  expect_identical(.tpl_field_arg('AESER == "N" & TRTEMFL == "Y"', "r", prm, shown), list(AESER = "N", TRTEMFL = "Y"))
  # edited to a range: !r
  expect_identical(.tpl_field_arg("AESTDY > 1", "r", prm, shown), tflspec::tfl_r("AESTDY > 1"))
  # an argument that is no condition keeps its R
  expect_identical(.tpl_field_arg("x > 1", "r", list(def = list(input = "pick")), NULL), tflspec::tfl_r("x > 1"))
})

where_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))
}

test_that("plan_filter's where: a map is read as R, written back a map while it fits, kept through a save", {
  skip_on_cran()
  s <- where_sample()
  home <- getOption("tflplanner.home")
  id <- "T-14-1-1"
  rel <- "spec/outputs/T-14-1-1.yml"
  # a person builds a condition in the field where there was none: R the rows fit a map -> written as a map
  p <- .builder_item_write(s$planner, id, "plan_filter", list(where = tflspec::tfl_r('variable == "AGE"')))
  w <- .builder_args(builder_items(p, id), "plan_filter")$where
  expect_true(.is_where_map(w))
  expect_identical(w, list(variable = "AGE"))
  expect_true(any(grepl("variable: AGE", p$spec$text[[rel]], fixed = TRUE)))
  expect_identical(.filter_where_text(w), 'variable == "AGE"')
  # the same R again (the field read back): no change of the file
  p2 <- .builder_item_write(p, id, "plan_filter", list(where = tflspec::tfl_r('variable == "AGE"')))
  expect_identical(p2$spec$text[[rel]], p$spec$text[[rel]])
  # a range does not fit a map: !r; and back to a map-fitting R an !r stays !r
  p3 <- .builder_item_write(p, id, "plan_filter", list(where = tflspec::tfl_r("n > 0")))
  expect_s3_class(.builder_args(builder_items(p3, id), "plan_filter")$where, "tfl_r")
  p4 <- .builder_item_write(p3, id, "plan_filter", list(where = tflspec::tfl_r('variable == "AGE"')))
  expect_s3_class(.builder_args(builder_items(p4, id), "plan_filter")$where, "tfl_r")
  # saved and opened again: still the map
  s$planner <- p
  s <- suppressMessages(save_study(s, home = home))
  s2 <- suppressMessages(open_study("SAMPLE-01", home = home))
  expect_identical(.builder_args(builder_items(s2$planner, id), "plan_filter")$where, list(variable = "AGE"))
})

test_that("data.yml written anew: of three maps, one population changed, the other two stay maps (SR1535)", {
  skip_on_cran()
  s <- where_sample()
  d <- s$planner$spec$dir %||% s$path
  f <- file.path(s$path, "spec", "data.yml")
  skip_if_not(file.exists(f))
  txt <- readLines(f, warn = FALSE, encoding = "UTF-8")
  i <- grep("^populations:", txt)
  skip_if(!length(i))
  pops <- c("populations:", "  - id: P1", "    dataset: ADSL", "    where: {SAFFL: Y}", "    label: One",
            "  - id: P2", "    dataset: ADSL", "    where: {FASFL: Y}", "    label: Two",
            "  - id: P3", "    dataset: ADSL", "    where: {ENRLFL: Y}", "    label: Three")
  j <- c(grep("^[A-Za-z_]+:", txt), length(txt) + 1L)
  j <- j[j > i][1L]
  old <- c(txt[seq_len(i - 1L)], pops, if (j <= length(txt)) txt[j:length(txt)])
  writeLines(old, f)
  was <- tflspec::tfl_read_study_spec(s$path)
  # the study as the sheets give it back: every condition R text; one population changed
  rtxt <- c('SAFFL == "Y"', 'FASFL == "N"', 'ENRLFL == "Y"')
  st <- was
  for (k in 1:3) st$data$populations[[k]]$where <- tflspec::tfl_r(rtxt[k])
  st$data <- .where_part_rule(st$data, was$data)
  new <- .study_part_lines(st, "data")
  one <- paste(new, collapse = "\n")
  # (the two unchanged and the one changed that still fits: all maps, none `!r`)
  expect_match(one, "SAFFL: 'Y'", fixed = TRUE)
  expect_match(one, "ENRLFL: 'Y'", fixed = TRUE)
  expect_match(one, "FASFL: 'N'", fixed = TRUE)
  expect_false(grepl("!r", one, fixed = TRUE))
  # a changed one that no longer fits a map is `!r`; an old `!r` stays `!r`
  old2 <- sub("where: {ENRLFL: Y}", 'where: !r ENRLFL == "Y"', old, fixed = TRUE)
  writeLines(old2, f)
  was2 <- tflspec::tfl_read_study_spec(s$path)
  st2 <- was2
  for (k in 1:3) st2$data$populations[[k]]$where <- tflspec::tfl_r(c('SAFFL == "Y"', 'FASFL == "Y" & AGE >= 18', 'ENRLFL == "Y"')[k])
  st2$data <- .where_part_rule(st2$data, was2$data)
  new2 <- .study_part_lines(st2, "data")
  expect_true(any(grepl('where: !r ENRLFL == "Y"', new2, fixed = TRUE)))
  expect_true(any(grepl('where: !r FASFL == "Y" & AGE >= 18', new2, fixed = TRUE)))
  expect_match(paste(new2, collapse = "\n"), "SAFFL: 'Y'", fixed = TRUE)
})

test_that("a map with no value ({SEX: }) is a reading problem like the others", {
  skip_on_cran()
  s <- where_sample()
  f <- file.path(s$path, "spec", "data.yml")
  l <- readLines(f, warn = FALSE, encoding = "UTF-8")
  i <- grep("^populations:", l)
  skip_if(!length(i))
  writeLines(append(l, c("  - id: BAD", "    dataset: ADSL", "    where: {SEX: }", "    label: Bad"), after = i), f)
  s2 <- suppressMessages(open_study("SAMPLE-01", home = getOption("tflplanner.home")))
  pr <- s2$spec$problems
  expect_true(any(grepl("`SEX` has no value. Write `~` for a blank, or a value.", pr$message, fixed = TRUE)))
})

where_report_text <- function(s, id) readLines(file.path(s$path, "spec", "outputs", paste0(id, ".yml")), encoding = "UTF-8", warn = FALSE)

test_that("a report's data rows through the app's save: the other map stands, a changed one is a map, a range is !r, a new one a map", {
  skip_on_cran()
  s <- where_sample()
  home <- getOption("tflplanner.home")
  f <- file.path(s$path, "spec", "outputs", "T-14-2-2.yml")
  l <- readLines(f, encoding = "UTF-8", warn = FALSE)
  i <- grep("^data:", l)
  j <- grep("^analysis:", l)
  skip_if(!length(i) || !length(j))
  writeLines(c(l[seq_len(i)], "  # the safety set, by hand", "  - id: adsl_saf", "    from: ADSL", "    where: {SAFFL: Y}",
               "  - id: adtte_saf_ttskin", "    from: ADTTE", "    subjects_in: adsl_saf", "    where: {PARAMCD: TTSKIN}",
               l[j:length(l)]), f)
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  save_p <- function(p) { s$planner <<- p; s <<- suppressMessages(save_study(s, home = home)); s$planner }
  set_where <- function(p, w, id = "adtte_saf_ttskin", old = id, from = "ADTTE", subj = "adsl_saf")
    set_analysis_data(p, "T-14-2-2", id, from = from, subjects_in = subj, where = w, old = old)
  p <- save_p(set_where(s$planner, 'PARAMCD == "TTDEATH"'))
  x <- paste(where_report_text(s, "T-14-2-2"), collapse = "\n")
  expect_match(x, "SAFFL: '?Y'?")          # the other row: still its map
  expect_match(x, "PARAMCD: '?TTDEATH'?")  # the changed one: a map
  expect_false(grepl("!r", sub("^.*?data:", "", sub("analysis:.*$", "", x)), fixed = TRUE))
  p <- save_p(set_where(p, "AVAL > 30"))
  x <- paste(where_report_text(s, "T-14-2-2"), collapse = "\n")
  expect_match(x, "where: !r AVAL > 30", fixed = TRUE)
  expect_match(x, "SAFFL: '?Y'?")
  p <- save_p(set_analysis_data(p, "T-14-2-2", "adnew", from = "ADTTE", subjects_in = "adsl_saf", where = 'PARAMCD == "TTX"'))
  expect_match(paste(where_report_text(s, "T-14-2-2"), collapse = "\n"), "PARAMCD: '?TTX'?")
})

test_that("a data id renamed: the row's map stands, the file differs only in the id", {
  skip_on_cran()
  s <- where_sample()
  home <- getOption("tflplanner.home")
  f <- file.path(s$path, "spec", "outputs", "T-14-2-2.yml")
  l <- readLines(f, encoding = "UTF-8", warn = FALSE)
  i <- grep("^data:", l)
  j <- grep("^analysis:", l)
  skip_if(!length(i) || !length(j))
  writeLines(c(l[seq_len(i)], "  # the safety set, by hand", "  - id: adsl_saf", "    from: ADSL", "    where: {SAFFL: Y}",
               "  - id: adtte_saf_ttskin", "    from: ADTTE", "    subjects_in: adsl_saf", "    where: {PARAMCD: TTSKIN}",
               l[j:length(l)]), f)
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  save_p <- function(p) { s$planner <<- p; s <<- suppressMessages(save_study(s, home = home)); s$planner }
  orig <- readLines(f, encoding = "UTF-8", warn = FALSE)
  p0 <- save_p(s$planner)
  expect_identical(where_report_text(s, "T-14-2-2"), orig)
  p <- save_p(set_analysis_data(p0, "T-14-2-2", "adsl_safety", from = "ADSL", where = 'SAFFL == "Y"', old = "adsl_saf"))
  x <- paste(where_report_text(s, "T-14-2-2"), collapse = "\n")
  expect_match(x, "id: adsl_safety", fixed = TRUE)
  expect_match(x, "SAFFL: '?Y'?")
  expect_false(grepl("!r SAFFL", x, fixed = TRUE))
})

test_that("Undo of a data row's condition: the report's file is byte for byte as before the edit", {
  skip_on_cran()
  s <- where_sample()
  home <- getOption("tflplanner.home")
  f <- file.path(s$path, "spec", "outputs", "T-14-2-2.yml")
  l <- readLines(f, encoding = "UTF-8", warn = FALSE)
  i <- grep("^data:", l)
  j <- grep("^analysis:", l)
  skip_if(!length(i) || !length(j))
  writeLines(c(l[seq_len(i)], "  - id: adsl_saf", "    from: ADSL", "    where: {SAFFL: Y}",
               "  - id: adtte_saf_ttskin", "    from: ADTTE", "    subjects_in: adsl_saf", "    where: {PARAMCD: TTSKIN}",
               l[j:length(l)]), f)
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  p <- s$planner
  id <- "T-14-2-2"
  q <- set_analysis_data(p, id, "adtte_saf_ttskin", from = "ADTTE", subjects_in = "adsl_saf",
                         where = 'PARAMCD == "TTDEATH"', old = "adtte_saf_ttskin")
  back <- .form_restore(q, p, q)
  expect_identical(back$spec$outputs[[id]], p$spec$outputs[[id]])
  expect_identical(back$spec$text[[paste0("spec/outputs/", id, ".yml")]], p$spec$text[[paste0("spec/outputs/", id, ".yml")]])
})

test_that("Undo of a map in a card's argument and in data.yml: the files' text byte for byte as before, also after a save in between", {
  skip_on_cran()
  s <- where_sample()
  home <- getOption("tflplanner.home")
  id <- "T-14-1-1"
  fd <- file.path(s$path, "spec", "data.yml")
  skip_if_not(file.exists(fd))
  save_p <- function(p) { s$planner <<- p; s <<- suppressMessages(save_study(s, home = home)); s$planner }
  # a population whose condition is written as a map (a new one that fits is a map)
  pr0 <- ard_rows(s$planner, "populations")
  skip_if(!NROW(pr0) || !"where" %in% names(pr0))
  pr0 <- rbind(pr0, pr0[1L, , drop = FALSE])
  pr0[[names(pr0)[1L]]][NROW(pr0)] <- "SAFX"
  pr0$where[NROW(pr0)] <- 'SAFFL == "Y"'
  s$planner <- set_ard_rows(s$planner, "populations", "", pr0)
  # a card's argument that is a map
  p0 <- save_p(.builder_item_write(s$planner, id, "plan_filter", list(where = tflspec::tfl_r('variable == "AGE"'))))
  files <- function() list(rep = where_report_text(s, id), dat = readLines(fd, warn = FALSE, encoding = "UTF-8"))
  before <- files()
  expect_true(any(grepl("variable: AGE", before$rep, fixed = TRUE)))
  expect_true(any(grepl("SAFFL: '?Y'?", before$dat)))
  expect_true(any(grepl("SAFFL: '?Y'?", before$dat)))
  # edit both (a card's map changed, a population changed), without a save: Undo, then save
  q <- .builder_item_write(p0, id, "plan_filter", list(where = tflspec::tfl_r('variable == "SEX"')))
  pr <- ard_rows(q, "populations")
  pr$where[NROW(pr)] <- 'SAFFL == "N"'
  q <- set_ard_rows(q, "populations", "", pr)
  expect_false(identical(q$spec$outputs[[id]], p0$spec$outputs[[id]]))
  save_p(.form_restore(q, p0, q))
  expect_identical(files(), before)
  # Undo after a save in between: the edit saved, then taken back
  saved <- save_p(q)
  expect_false(identical(files(), before))
  save_p(.form_restore(saved, p0, q))
  expect_identical(files(), before)
})

test_that("a copy copies: a data row copied within a report, imported into another, a whole report copied keep each condition as it was written", {
  skip_on_cran()
  s <- where_sample()
  home <- getOption("tflplanner.home")
  f <- file.path(s$path, "spec", "outputs", "T-14-2-2.yml")
  l <- readLines(f, encoding = "UTF-8", warn = FALSE)
  i <- grep("^data:", l)
  j <- grep("^analysis:", l)
  skip_if(!length(i) || !length(j))
  writeLines(c(l[seq_len(i)], "  # the safety set, by hand", "  - id: adsl_saf", "    from: ADSL", "    where: {SAFFL: Y}",
               "  - id: adtte_saf_ttskin", "    from: ADTTE", "    subjects_in: adsl_saf", '    where: !r PARAMCD == "TTSKIN"',
               "  - id: adtte_b", "    from: ADTTE", "    subjects_in: adsl_saf", "    where: {PARAMCD: TTSKIN, AVISIT: Week 1}",
               l[j:length(l)]), f)
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  save_p <- function(p) { s$planner <<- p; s <<- suppressMessages(save_study(s, home = home)); s$planner }
  wh <- function(id) { x <- where_report_text(s, id); i <- grep("^data:", x); j <- grep("^analysis:", x); x[(i + 1L):(j - 1L)] }
  p <- save_p(s$planner)
  before <- wh("T-14-2-2")
  # a row copied within the report
  p <- save_p(copy_analysis_data(p, "T-14-2-2", "adtte_saf_ttskin"))
  p <- save_p(copy_analysis_data(p, "T-14-2-2", "adtte_b"))
  now <- wh("T-14-2-2")
  expect_identical(sum(now == '    where: !r PARAMCD == "TTSKIN"'), 2L)
  expect_identical(sum(grepl("AVISIT: '?Week 1'?", now)), 2L)
  expect_identical(sum(grepl("SAFFL: '?Y'?", now)), 1L)
  # imported into another report
  other <- setdiff(output_ids(p), "T-14-2-2")[1L]
  p <- save_p(import_analysis_data(p, "T-14-2-2", other, c("adtte_saf_ttskin", "adtte_b")))
  got <- where_report_text(s, other)
  expect_true(any(grepl('where: !r PARAMCD == "TTSKIN"', got, fixed = TRUE)))
  expect_true(any(grepl("AVISIT: '?Week 1'?", got)))
  # a whole report copied
  p <- save_p(copy_output(p, "T-14-2-2", "T-14-2-9"))
  expect_identical(sub("T-14-2-9", "T-14-2-2", wh("T-14-2-9")), wh("T-14-2-2"))
})

test_that("Undo after another edit: a data row's map of two variables comes back as it was", {
  skip_on_cran()
  s <- where_sample()
  home <- getOption("tflplanner.home")
  f <- file.path(s$path, "spec", "outputs", "T-14-2-2.yml")
  l <- readLines(f, encoding = "UTF-8", warn = FALSE)
  i <- grep("^data:", l)
  j <- grep("^analysis:", l)
  skip_if(!length(i) || !length(j))
  writeLines(c(l[seq_len(i)], "  # the safety set, by hand", "  - id: adsl_saf", "    from: ADSL", "    where: {SAFFL: Y, ITTFL: Y}",
               "  - id: adtte_saf_ttskin", "    from: ADTTE", "    subjects_in: adsl_saf", "    where: {PARAMCD: TTSKIN}",
               l[j:length(l)]), f)
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  p <- s$planner
  id <- "T-14-2-2"
  first <- set_analysis_data(p, id, "adtte_saf_ttskin", from = "ADTTE", subjects_in = "adsl_saf", where = 'PARAMCD == "TTDEATH"', old = "adtte_saf_ttskin")
  second <- set_analysis_data(first, id, "adsl_saf", from = "ADSL", where = 'SAFFL == "N" & ITTFL == "Y"', old = "adsl_saf")
  # the second edit taken back, the first stays; then the first taken back: the file text is as it was
  back <- .form_restore(second, first, second)
  rows <- function(x) lapply(.o_data_items(x$spec$outputs[[id]]), `[[`, "where")
  expect_identical(rows(back)[[1L]], rows(p)[[1L]])
  expect_identical(rows(back)[[2L]], rows(first)[[2L]])
  both <- .form_restore(back, p, first)
  rel <- paste0("spec/outputs/", id, ".yml")
  expect_identical(both$spec$text[[rel]], p$spec$text[[rel]])
})

test_that("conditions in the other places: records, groups and populations of data.yml, `blq`, a card other than plan_filter keep their form", {
  r <- tflspec::tfl_r
  map2 <- list(SAFFL = "Y", ITTFL = "Y")
  old <- list(populations = list(list(id = "A", where = map2), list(id = "B", where = r('AGE > 1')), list(id = "C", where = list(AGE = -1L))),
              records = list(list(record_id = "R1", where = list(AESER = "Y"))),
              groups = list(list(group_id = "G1", where = map2)))
  new <- old
  for (k in names(new)) for (i in seq_along(new[[k]])) new[[k]][[i]]$where <- r(.where_value_r(old[[k]][[i]]$where))
  got <- .where_part_rule(new, old)
  expect_identical(got$populations[[1L]]$where, map2)
  expect_identical(got$populations[[2L]]$where, r("AGE > 1"))
  expect_identical(got$records[[1L]]$where, list(AESER = "Y"))
  expect_identical(got$groups[[1L]]$where, map2)
  # one population changed: only it is written new, the others are as they were
  new$populations[[1L]]$where <- r('SAFFL == "N" & ITTFL == "Y"')
  got <- .where_part_rule(new, old)
  expect_identical(got$populations[[1L]]$where, list(SAFFL = "N", ITTFL = "Y"))
  expect_identical(got$populations[[2L]]$where, r("AGE > 1"))
  # a renamed one: the row in its place keeps what it kept
  new2 <- old
  new2$populations[[1L]]$id <- "A2"
  new2$populations[[1L]]$where <- r(.where_value_r(map2))
  expect_identical(.where_part_rule(new2, old)$populations[[1L]]$where, map2)
  # `blq` and `subject_where` of a card's item, a card other than plan_filter
  args <- list(blq = r('BLQFL == "Y"'), subject_where = r('SAFFL == "Y"'), where = r("AGE > 1"), by = "TRT01A")
  was <- list(blq = list(BLQFL = "Y"), subject_where = r('SAFFL == "Y"'), where = r("AGE > 1"))
  w <- .where_args_written(args, was)
  expect_identical(w$blq, list(BLQFL = "Y"))
  expect_identical(w$subject_where, r('SAFFL == "Y"'))
  expect_identical(w$by, "TRT01A")
  # the cells of a grid row: `subject_where` and `blq` go the same way as `where`
  expect_identical(.cell_where(list(BLQFL = "Y"), r('BLQFL == "N"')), list(BLQFL = "N"))
  expect_identical(.cell_where(list(BLQFL = "Y"), r('BLQFL != "N"')), r('BLQFL != "N"'))
})

test_that("a listing's condition: saved without a change the file is as it was; a changed one is a map; a copy and an undo keep the maps", {
  skip_on_cran()
  s <- where_sample()
  home <- getOption("tflplanner.home")
  f <- file.path(s$path, "spec", "outputs", "L-16-2-7.yml")
  l <- readLines(f, encoding = "UTF-8", warn = FALSE)
  l <- sub('    where: !r AESEV == "SEVERE" & TRTEMFL == "Y"', "    where: {AESEV: SEVERE, TRTEMFL: Y}", l, fixed = TRUE)
  l <- append(l, "  # the severe ones only, by hand", after = grep("^data:", l))
  writeLines(l, f)
  orig <- readLines(f, encoding = "UTF-8", warn = FALSE)
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  save_p <- function(p) { s$planner <<- p; s <<- suppressMessages(save_study(s, home = home)); s$planner }
  p0 <- save_p(s$planner)
  expect_identical(where_report_text(s, "L-16-2-7"), orig)
  row <- lf_rows(p0, "listings", "L-16-2-7")
  row$where <- 'AESEV == "MODERATE" & TRTEMFL == "Y"'
  p1 <- save_p(set_lf_rows(p0, "listings", "L-16-2-7", row[setdiff(names(row), "output_id")]))
  x <- paste(where_report_text(s, "L-16-2-7"), collapse = "\n")
  expect_match(x, "AESEV: '?MODERATE'?")
  expect_match(x, "TRTEMFL: '?Y'?")
  # a copy: its condition is the map, not !r
  p2 <- save_p(copy_output(p1, "L-16-2-7", "L-16-2-8"))
  y <- paste(where_report_text(s, "L-16-2-8"), collapse = "\n")
  expect_match(y, "AESEV: '?MODERATE'?")
  expect_false(grepl("!r AESEV", y, fixed = TRUE))
  # an undo: the planner as it was before the edit is the one saved again
  p3 <- save_p(p0)
  expect_match(paste(where_report_text(s, "L-16-2-7"), collapse = "\n"), "AESEV: '?SEVERE'?")
})

test_that("l_records with a map in its own where: another argument changed, the map stands; the field's R is a map while it fits, a range is !r", {
  skip_on_cran()
  s <- where_sample()
  home <- getOption("tflplanner.home")
  f <- file.path(s$path, "spec", "outputs", "L-T-1.yml")
  writeLines(c("spec_version: 3", "id: L-T-1", "kind: listing", "label: Serious events", "template:",
               "  name: tflspec_v1/l_records", "  from: ADAE", "  population: SAF", "  where: {AESER: Y}",
               "  columns:", "    - vars: [USUBJID]", "      label: Subject"), f)
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  save_p <- function(p) { s$planner <<- p; s <<- suppressMessages(save_study(s, home = home)); s$planner }
  txt <- function() paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  a <- .tpl_args_of(s$planner$spec$outputs[["L-T-1"]]$template)
  prm <- .tpl_params("tflspec_v1/l_records")
  expect_true(.is_where_map(a$where))
  a$max_rows <- 30L
  p <- save_p(.spec_set_output(s$planner, "L-T-1", .tpl_output(s$planner, "L-T-1", a)))
  expect_match(txt(), "AESER: 'Y'", fixed = TRUE)
  expect_match(txt(), "max_rows: 30", fixed = TRUE)
  a$where <- .tpl_field_arg('AESER == "N" & AESEV == "SEVERE"', "r", prm$where, shown = a$where)
  p <- save_p(.spec_set_output(p, "L-T-1", .tpl_output(p, "L-T-1", a)))
  expect_match(txt(), "AESEV: SEVERE", fixed = TRUE)
  expect_false(grepl("!r AESER", txt(), fixed = TRUE))
  a$where <- .tpl_field_arg("AGE > 65", "r", prm$where, shown = a$where)
  p <- save_p(.spec_set_output(p, "L-T-1", .tpl_output(p, "L-T-1", a)))
  expect_match(txt(), "where: !r AGE > 65", fixed = TRUE)
})

test_that("a copy edited afterwards: one condition changed and saved, the other map stands (read from the copy's own text)", {
  skip_on_cran()
  s <- where_sample()
  home <- getOption("tflplanner.home")
  f <- file.path(s$path, "spec", "outputs", "T-14-2-2.yml")
  l <- readLines(f, encoding = "UTF-8", warn = FALSE)
  i <- grep("^data:", l)
  j <- grep("^analysis:", l)
  skip_if(!length(i) || !length(j))
  writeLines(c(l[seq_len(i)], "  - id: adsl_saf", "    from: ADSL", "    where: {SAFFL: Y}",
               "  - id: adtte_saf_ttskin", "    from: ADTTE", "    subjects_in: adsl_saf", "    where: {PARAMCD: TTSKIN}",
               l[j:length(l)]), f)
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  save_p <- function(p) { s$planner <<- p; s <<- suppressMessages(save_study(s, home = home)); s$planner }
  p <- save_p(copy_output(s$planner, "T-14-2-2", "T-14-2-9"))
  txt <- function() paste(readLines(file.path(s$path, "spec", "outputs", "T-14-2-9.yml"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_match(txt(), "SAFFL: '?Y'?")
  p <- save_p(set_analysis_data(p, "T-14-2-9", "adtte_saf_ttskin", from = "ADTTE", subjects_in = "adsl_saf",
                                where = 'PARAMCD == "TTDEATH"', old = "adtte_saf_ttskin"))
  expect_match(txt(), "SAFFL: '?Y'?")
  expect_match(txt(), "PARAMCD: '?TTDEATH'?")
  expect_false(grepl("!r SAFFL|!r PARAMCD", txt()))
  # the original's file is as it was
  expect_match(paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n"), "PARAMCD: '?TTSKIN'?")
})

test_that("save, change, save in one session: a map written by the first save is the old form of the second (data row, one value to two)", {
  skip_on_cran()
  s <- where_sample()
  home <- getOption("tflplanner.home")
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  save_p <- function(p) { s$planner <<- p; s <<- suppressMessages(save_study(s, home = home)); s$planner }
  txt <- function() paste(where_report_text(s, "T-14-3-1"), collapse = "\n")
  p <- save_p(set_analysis_data(s$planner, "T-14-3-1", "adae_z", from = "ADAE", subjects_in = "adsl_saf", where = 'AESEV == "MILD"'))
  expect_match(txt(), "AESEV: '?MILD'?")
  p <- save_p(set_analysis_data(p, "T-14-3-1", "adae_z", from = "ADAE", subjects_in = "adsl_saf", where = 'AESEV %in% c("MILD", "MODERATE")', old = "adae_z"))
  expect_match(txt(), "AESEV:\\s*\\n\\s*- '?MILD")
  expect_false(grepl("!r AESEV", txt(), fixed = TRUE))
  # a range after it is R; back to one value, the old R stays
  p <- save_p(set_analysis_data(p, "T-14-3-1", "adae_z", from = "ADAE", subjects_in = "adsl_saf", where = 'AVAL > 3', old = "adae_z"))
  expect_match(txt(), "where: !r AVAL > 3", fixed = TRUE)
})

test_that("save, change, save where the second edit goes on the planner as it was before the first save (the page keeps its own)", {
  skip_on_cran()
  s <- where_sample()
  home <- getOption("tflplanner.home")
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  save_p <- function(p) { s$planner <<- p; s <<- suppressMessages(save_study(s, home = home)); s$planner }
  txt <- function() paste(where_report_text(s, "T-14-3-1"), collapse = "\n")
  set <- function(p, w, ...)
    set_analysis_data(p, "T-14-3-1", "adae_z", from = "ADAE", subjects_in = "adsl_saf", where = w, ...)
  p1 <- set(s$planner, 'AESEV == "MILD"')
  save_p(p1)
  expect_match(txt(), "AESEV: '?MILD'?")
  p2 <- set(p1, 'AESEV %in% c("MILD", "MODERATE")', old = "adae_z")
  save_p(p2)
  expect_false(grepl("!r AESEV", txt(), fixed = TRUE))
  expect_match(txt(), "AESEV:\\s*\\n\\s*- '?MILD")
})

test_that("save, change, save as the page saves (the base is what the session saved last): the map stands for one value to two", {
  skip_on_cran()
  s <- where_sample()
  home <- getOption("tflplanner.home")
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  saved <- s$planner
  base_study <- s
  save_page <- function(p) {
    cur <- s
    cur$planner <- p
    base <- s
    base$planner <- saved
    s <<- suppressMessages(.save_study(cur, home, base, fill_widths = TRUE))
    saved <<- s$planner
    p <- s$planner
    p
  }
  txt <- function() paste(where_report_text(s, "T-14-3-1"), collapse = "\n")
  set <- function(p, w, ...)
    set_analysis_data(p, "T-14-3-1", "adae_z", from = "ADAE", subjects_in = "adsl_saf", where = w, ...)
  p <- save_page(set(s$planner, 'AESEV == "MILD"'))
  expect_match(txt(), "AESEV: '?MILD'?")
  p <- save_page(set(p, 'AESEV %in% c("MILD", "MODERATE")', old = "adae_z"))
  expect_false(grepl("!r AESEV", txt(), fixed = TRUE))
  expect_match(txt(), "AESEV:\\s*\\n\\s*- '?MILD")
})

test_that("save, then the same condition applied again, then only the value, with the spec synced in between: the map stands", {
  skip_on_cran()
  s <- where_sample()
  home <- getOption("tflplanner.home")
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  save_p <- function(p) { s$planner <<- p; s <<- suppressMessages(save_study(s, home = home)); s$planner }
  sync <- function(p) suppressMessages(.spec_sync(p, p$spec$meta))
  txt <- function() paste(where_report_text(s, "T-14-3-1"), collapse = "\n")
  set <- function(p, w, ...)
    set_analysis_data(p, "T-14-3-1", "adae_z", from = "ADAE", subjects_in = "adsl_saf", where = w, ...)
  p <- save_p(set(s$planner, 'AESEV == "MILD"'))
  p <- sync(set(p, 'AESEV == "MILD"', old = "adae_z"))
  p <- sync(set(p, 'AESEV %in% c("MILD", "MODERATE")', old = "adae_z"))
  p <- sync(set(p, 'AESEV %in% c("MILD", "MODERATE")', old = "adae_z"))
  save_p(p)
  expect_false(grepl("!r AESEV", txt(), fixed = TRUE))
  expect_match(txt(), "AESEV:\\s*\\n\\s*- '?MILD")
})

# The page's own save: the study as saved last is the base, the report's widths filled (the files read back)
where_page_save <- function(env) {
  env$saved <- env$s$planner
  function(p) {
    cur <- env$s
    cur$planner <- p
    base <- env$s
    base$planner <- env$saved
    env$s <- suppressMessages(.save_study(cur, getOption("tflplanner.home"), base, fill_widths = TRUE))
    env$saved <- env$s$planner
    env$s$planner
  }
}

test_that("page save twice in a session: plan_filter's list of values and a template argument's keep their maps", {
  skip_on_cran()
  s <- where_sample()
  home <- getOption("tflplanner.home")
  f <- file.path(s$path, "spec", "outputs", "L-T-1.yml")
  writeLines(c("spec_version: 3", "id: L-T-1", "kind: listing", "label: Serious events", "template:",
               "  name: tflspec_v1/l_records", "  from: ADAE", "  population: SAF", "  where: {AESER: 'Y'}",
               "  columns:", "    - vars: [USUBJID]", "      label: Subject"), f)
  env <- new.env()
  env$s <- suppressMessages(open_study("SAMPLE-01", home = home))
  save_page <- where_page_save(env)
  txt <- function(file = "L-T-1") paste(readLines(file.path(env$s$path, "spec", "outputs", paste0(file, ".yml")),
                                                  encoding = "UTF-8", warn = FALSE), collapse = "\n")
  # a template argument: another argument first, then only the value of the condition (one value to two)
  a <- .tpl_args_of(env$s$planner$spec$outputs[["L-T-1"]]$template)
  prm <- .tpl_params("tflspec_v1/l_records")
  a$max_rows <- 30L
  p <- save_page(.spec_set_output(env$s$planner, "L-T-1", .tpl_output(env$s$planner, "L-T-1", a)))
  expect_match(txt(), "AESER: 'Y'", fixed = TRUE)
  a$where <- .tpl_field_arg('AESER %in% c("Y", "N")', "r", prm$where, shown = a$where)
  p <- save_page(.spec_set_output(p, "L-T-1", .tpl_output(p, "L-T-1", a)))
  expect_false(grepl("!r AESER", txt(), fixed = TRUE))
  expect_match(txt(), "AESER:\\s*\\n\\s*- '?Y'?\\s*\\n\\s*- '?N'?|AESER: \\[Y, N\\]")
  # plan_filter: one value, saved, then two values
  id <- "T-14-1-1"
  p <- save_page(.builder_item_write(p, id, "plan_filter", list(where = tflspec::tfl_r('variable == "AGE"'))))
  expect_match(txt(id), "variable: AGE", fixed = TRUE)
  p <- save_page(.builder_item_write(p, id, "plan_filter", list(where = tflspec::tfl_r('variable %in% c("AGE", "SEX")'))))
  expect_false(grepl("!r variable", txt(id), fixed = TRUE))
  expect_match(txt(id), "variable:\\s*\\n\\s*- '?AGE'?\\s*\\n\\s*- '?SEX'?|variable: \\[AGE, SEX\\]")
})
