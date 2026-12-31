# (slow: its tests write study folders or start the app -- run on CI
# and locally with NOT_CRAN=true, not in CRAN's check)
skip_on_cran()

toc_file <- function(rows) {
  f <- tempfile(fileext = ".csv")
  writeLines(c("No.,Kind,Title,Population,Footnotes", rows), f)
  f
}
toc_map <- c(output_id = "No.", type = "Kind", title = "Title",
             population = "Population", footnote = "Footnotes")

# A study whose header says no report's own tokens ({OUTPUT_LABEL},
# {OUTPUT_TITLE}, <{OUTPUT_POPULATION}>), so a TOC's titles stay title
# lines.  A study's header is its copy of its series' standard page
# (tflspec#1078); the test series' says them: its lines that do are taken
# out of the copy.
toc_study <- function(study_id, titles = NULL) {
  s <- new_study(study_id, planner = new_planner())
  pg <- .style_page_get(s$path, test_series, "page_standard")
  own <- function(l) any(grepl("{OUTPUT_", unlist(l), fixed = TRUE))
  pg$header$first <- Filter(Negate(own), pg$header$first)
  if (length(titles)) pg$titles <- list(first = lapply(titles, function(x) list(center = x)))
  .style_page_set(s$path, test_series, "page_standard", pg)
  invisible(s)
}

# ... and such a study's planner (`titles`: the title lines every report prints)
toc_planner <- function(titles = NULL) {
  id <- basename(tempfile("TOC"))
  toc_study(id, titles)
  open_study(id)$planner
}

test_that("a TOC taken in the first time adds its reports, after the study's title lines", {
  x <- toc_planner(c("Sponsor", "Protocol"))
  expect_identical(toc_title_offset(x), 2L)
  sp <- tflspec::tfl_read_toc(toc_file(c(
    "T-14-1-1,Table,Demographics,Safety Population,N: subjects",
    "F-14-2-1,,Mean SBP by visit,Safety Population,")), map = toc_map)
  ch <- toc_changes(x, sp)
  expect_identical(ch$reports$status, c("new", "new"))
  expect_identical(ch$reports$guessed, c(FALSE, TRUE))
  y <- toc_apply(x, sp, ch)
  expect_identical(y$outputs$output_id, c("T-14-1-1", "F-14-2-1"))
  expect_identical(report_info(y, "F-14-2-1")$type, "figure")
  t1 <- sheet_rows(y, "titles", "T-14-1-1")
  expect_identical(t1$line, c("3", "4"))
  expect_identical(t1$center, c("Demographics", "Safety Population"))
  expect_identical(sheet_rows(y, "footnotes", "T-14-1-1")$left, "N: subjects")
  # a guessed type corrected before taking it in
  y2 <- toc_apply(x, sp, ch, types = c("F-14-2-1" = "listing"))
  expect_identical(report_info(y2, "F-14-2-1")$type, "listing")
})

test_that("taken in again: the TOC's lines updated, lines edited here asked about, a dropped report marked", {
  x <- toc_planner()
  sp1 <- tflspec::tfl_read_toc(toc_file(c(
    "T-1,Table,Demographics,Safety Population,Note A | Note B",
    "T-2,Table,Disposition,All Subjects,",
    "T-3,Table,Vital signs,Safety Population,")), map = toc_map)
  x <- toc_apply(x, sp1, toc_changes(x, sp1))
  last <- toc_snapshot(sp1, toc_title_offset(x))
  # here: T-2's first title edited by hand, a table built for T-1 (a row of
  # its own the TOC does not hold)
  t2 <- sheet_rows(x, "titles", "T-2")
  t2$center[1] <- "Subject disposition (edited)"
  t2$output_id <- NULL
  x <- .toc_put_lines(x, "T-2", list(titles = t2))
  x <- .pgs_set_token(x, "T-1", "ANALYSIS_TYPE", "Interim")
  # the new TOC: T-1's title changed and a footnote dropped, T-2's title
  # changed, T-3 gone, T-4 new
  sp2 <- tflspec::tfl_read_toc(toc_file(c(
    "T-1,Table,Demographic characteristics,Safety Population,Note A",
    "T-2,Table,Disposition of subjects,All Subjects,",
    "T-4,Listing,Adverse events,Safety Population,")), map = toc_map)
  ch <- toc_changes(x, sp2, last)
  st <- stats::setNames(ch$reports$status, ch$reports$output_id)
  expect_identical(st[["T-1"]], "changed")
  expect_identical(st[["T-2"]], "changed")
  expect_identical(st[["T-3"]], "missing")
  expect_identical(st[["T-4"]], "new")
  l <- ch$lines
  expect_identical(l$action[l$output_id == "T-1" & l$sheet == "titles"], "update")
  expect_identical(l$action[l$output_id == "T-1" & l$sheet == "footnotes"], "remove")
  expect_identical(l$action[l$output_id == "T-2"], "ask")
  # by default the edited line is kept
  y <- toc_apply(x, sp2, ch)
  expect_identical(sheet_rows(y, "titles", "T-1")$center[1], "Demographic characteristics")
  expect_identical(sheet_rows(y, "footnotes", "T-1")$left, "Note A")
  expect_identical(sheet_rows(y, "titles", "T-2")$center[1], "Subject disposition (edited)")
  # what tflplanner added stays; the dropped report stays
  expect_identical(sheet_rows(y, "tokens", "T-1")$value[sheet_rows(y, "tokens", "T-1")$name == "ANALYSIS_TYPE"], "Interim")
  expect_true("T-3" %in% y$outputs$output_id)
  expect_identical(report_info(y, "T-4")$type, "listing")
  # taken from the TOC when asked
  y2 <- toc_apply(x, sp2, ch, use_toc = "T-2|titles|1")
  expect_identical(sheet_rows(y2, "titles", "T-2")$center[1], "Disposition of subjects")
  # the same TOC again: nothing to do
  last2 <- toc_snapshot(sp2, toc_title_offset(y2))
  ch2 <- toc_changes(y2, sp2, last2)
  expect_identical(ch2$reports$status[ch2$reports$output_id != "T-3"],
                   c("same", "same", "same"))
  expect_identical(nrow(ch2$lines), 0L)
})

test_that("a report's type is not changed by a TOC taken in again", {
  x <- add_output(new_planner(), "F-1", type = "figure")
  x <- set_step_code(x, "F-1", "content", "content <- 1")
  x <- add_output(x, "T-2", type = "listing")
  x <- add_output(x, "L-3", type = "table")
  sp <- tflspec::tfl_read_toc(toc_file(c(
    "F-1,Figure,KM plot,Safety Population,",
    "T-2,,Demographics,Safety Population,",
    "L-3,Listing,Deaths,Safety Population,")), map = toc_map)
  y <- toc_apply(x, sp, toc_changes(x, sp))
  # taken in again: a figure of one's own code is a figure; a type the
  # TOC only guessed is no change; a type the TOC's column says otherwise
  # is
  ch <- toc_changes(y, sp, toc_snapshot(sp, 0L))
  st <- stats::setNames(ch$reports$status, ch$reports$output_id)
  expect_identical(unname(st[c("F-1", "T-2", "L-3")]), c("same", "same", "changed"))
  expect_identical(ch$reports$type_toc[1], "figure")
  y <- toc_apply(y, sp, ch)
  expect_identical(report_info(y, "F-1")$type, "figure")
  expect_identical(report_info(y, "L-3")$type, "table")
  expect_identical(report_info(y, "T-2")$type, "listing")
})

test_that("the example TOCs: the sample's reports, and the same with two rows changed", {
  f <- system.file("extdata", c("SAMPLE-01_TOC.xlsx", "SAMPLE-01_TOC_changed.xlsx"),
                   package = "tflplanner")
  expect_true(all(file.exists(f)))
  r <- toc_import_read(f[1], toc_rules(home = tempfile()))
  expect_identical(r$id_rule, "column")
  expect_identical(nrow(r$reports), 17L)
  expect_true(all(!is.na(r$reports$shell_sheet)))
  expect_identical(r$batches$output_id, c("T-14-1-1", "T-14-2-1", "T-14-3-1"))
  r2 <- toc_import_read(f[2], toc_rules(home = tempfile()))
  d <- merge(r$reports[c("output_id", "label")], r2$reports[c("output_id", "label")],
             by = "output_id")
  expect_identical(d$label.x, d$label.y)
})

test_that("a study copied takes how it reads its TOC, not the TOCs it took in", {
  home <- withr_tempdir()
  old <- options(tflplanner.home = home)
  on.exit(options(old), add = TRUE)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "ws")))
  a <- new_study("CP-A", planner = add_output(new_planner(), "T-1"))
  expect_false(toc_copy_profile(a, a))
  d <- file.path(a$path, "input", "toc")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  yaml::write_yaml(list(rule_set = "two-phase", id_rule = "column"), file.path(d, "profile.yml"))
  writeLines("{}", file.path(d, "last.json"))
  b <- new_study("CP-B", planner = a$planner)
  expect_true(toc_copy_profile(a, b))
  expect_identical(toc_profile(b)$id_rule, "column")
  expect_false(file.exists(file.path(b$path, "input", "toc", "last.json")))
})

test_that("a TOC's columns are mapped from the company's toc_map, and a mapping can be remembered", {
  std <- .builtin_standards()$toc_map
  m <- toc_map_for(c("No.", "Kind", "Title 1", "Title 2", "Population",
                     "Footnote 1", "Footnote 2", "Remark"), std)
  expect_identical(m$output_id, "No.")
  expect_identical(m$type, "Kind")
  expect_identical(m$title, c("Title 1", "Title 2"))
  expect_identical(m$footnote, c("Footnote 1", "Footnote 2"))
  expect_null(m$note)
  # what tfl_read_toc() takes
  f <- tempfile(fileext = ".csv")
  writeLines(c("No.,Kind,Title 1,Title 2,Population,Footnote 1,Footnote 2,Remark",
               "T-1,Table,Demog,Age,Safety Population,N,,x"), f)
  sp <- tflspec::tfl_read_toc(f, map = m)
  expect_identical(sp$report$output_id, "T-1")
  # remembered: "Remark" becomes a note's candidate
  l <- .toc_map_learn(std, list(note = "Remark", output_id = "No."))
  expect_identical(toc_map_for("Remark", l)$note, "Remark")
  expect_identical(sum(grepl("No.", strsplit(l$columns[l$item == "output_id"], " | ",
                                               fixed = TRUE)[[1]], fixed = TRUE)), 2L)
  home <- tempfile(); dir.create(home)
  remember_toc_map(list(note = "Remark"), home = home)
  expect_identical(toc_map_for("Remark", company_standards(home)$toc_map)$note, "Remark")
})

test_that("a TOC taken in is kept in input/toc with its record and what it said", {
  study <- list(path = tempfile())
  dir.create(study$path)
  expect_identical(nrow(toc_imports(study)), 0L)
  expect_null(toc_last(study))
  f <- toc_file(c("T-1,Table,Demographics,Safety Population,Note A | Note B"))
  x <- new_planner()
  sp <- tflspec::tfl_read_toc(f, map = toc_map)
  ch <- toc_changes(x, sp)
  .toc_record(study, f, "My TOC.csv", ch, toc_snapshot(sp, 0L))
  log <- toc_imports(study)
  expect_identical(log$import_id, "TOC001")
  expect_identical(log$new, "1")
  expect_true(file.exists(file.path(study$path, "input", "toc", log$file)))
  last <- toc_last(study)
  expect_identical(last, toc_snapshot(sp, 0L))
  # the next time, nothing changed
  y <- toc_apply(x, sp, ch)
  expect_identical(nrow(toc_changes(y, sp, last)$lines), 0L)
})

test_that("the app takes a TOC in: mapped, previewed, taken in, saved at once; again with an edited line", {
  local_home()
  toc_study("TC")
  f1 <- file.path(tempdir(), "My TOC.csv")
  writeLines(c("No.,Kind,Title,Population,Footnotes",
               "T-1,Table,Demographics,Safety Population,N: subjects",
               "F-1,,Mean SBP,Safety Population,"), f1)
  f2 <- file.path(tempdir(), "My TOC v2.csv")
  writeLines(c("No.,Kind,Title,Population,Footnotes",
               "T-1,Table,Demographic characteristics,Safety Population,N: subjects"), f2)
  up <- function(f) data.frame(name = basename(f), datapath = f, stringsAsFactors = FALSE)
  shiny::testServer(server_for("TC"), {
    rv <- session$userData$rv
    session$setInputs(toc_new = 1)
    session$setInputs(toc1_file = up(f1), toc1_skip = 0)
    # the company's toc_map put on the header
    expect_match(output$toc1_map$html, "Which column is what", fixed = TRUE)
    session$setInputs(toc1_map_output_id = "No.", toc1_map_type = "Kind",
                      toc1_map_title = "Title", toc1_map_population = "Population",
                      toc1_map_footnote = "Footnotes", toc1_map_program = "",
                      toc1_map_file = "", toc1_map_note = "")
    h <- output$toc1_changes$html
    expect_match(h, "New 2, changed 0", fixed = TRUE)
    expect_match(h, "toc1_type_2", fixed = TRUE)
    # the guessed figure taken in as a listing
    session$setInputs(toc1_type_1 = "table", toc1_type_2 = "listing", toc1_remember = TRUE)
    session$setInputs(toc1_do = 1)
    expect_identical(rv$p$outputs$output_id, c("T-1", "F-1"))
    expect_identical(report_info(rv$p, "F-1")$type, "listing")
    expect_match(output$toc1_result$html, "TOC001", fixed = TRUE)
    expect_null(output$toc1_do_btn$html)
    expect_null(output$toc1_changes$html)
    # saved at once, with the record
    expect_identical(open_study(rv$study$path)$planner$outputs$output_id, c("T-1", "F-1"))
    expect_identical(toc_imports(rv$study)$original, "My TOC.csv")
    # the mapping remembered in the home's company standards
    expect_true(file.exists(.standards_file()))
    # T-1's title edited here, then the TOC changed it too: asked
    t1 <- sheet_rows(rv$p, "titles", "T-1")
    t1$center[1] <- "Demography (edited)"
    t1$output_id <- NULL
    rv$p <- .toc_put_lines(rv$p, "T-1", list(titles = t1))
    session$setInputs(toc_new = 2)
    session$setInputs(toc2_file = up(f2), toc2_skip = 0)
    session$setInputs(toc2_map_output_id = "No.", toc2_map_type = "Kind",
                      toc2_map_title = "Title", toc2_map_population = "Population",
                      toc2_map_footnote = "Footnotes")
    h <- output$toc2_changes$html
    expect_match(h, "Not in the TOC", fixed = TRUE)
    expect_match(h, "edited here", fixed = TRUE)
    k <- regmatches(h, regexpr("toc2_ask_[0-9]+", h))
    do.call(session$setInputs, stats::setNames(list(TRUE), k))
    session$setInputs(toc2_do = 1)
    expect_identical(sheet_rows(rv$p, "titles", "T-1")$center[1], "Demographic characteristics")
    # F-1 not in the TOC: kept
    expect_true("F-1" %in% rv$p$outputs$output_id)
    expect_identical(nrow(toc_imports(rv$study)), 2L)
  })
})

test_that("lines added here stay, after the TOC's lines, when the TOC gets more lines (S1's review of #104)", {
  x <- toc_planner()
  sp1 <- tflspec::tfl_read_toc(toc_file(
    "T-1,Table,Demographics,Safety Population,Note A"), map = toc_map)
  ch1 <- toc_changes(x, sp1)
  x <- toc_apply(x, sp1, ch1)
  last <- toc_snapshot(sp1, toc_title_offset(x))
  # here: title 1 edited, a third title line and a second footnote added
  ti <- sheet_rows(x, "titles", "T-1")
  ti$output_id <- NULL
  ti$center[1] <- "Demographics (edited)"
  ti[3, ] <- NA
  ti$line[3] <- "3"
  ti$center[3] <- "Our own third line"
  x <- .toc_put_lines(x, "T-1", list(titles = ti))
  fo <- sheet_rows(x, "footnotes", "T-1")
  fo$output_id <- NULL
  fo[2, ] <- NA
  fo$line[2] <- "2"
  fo$left[2] <- "Our own footnote"
  x <- .toc_put_lines(x, "T-1", list(footnotes = fo))
  # the TOC adds a second title and a second footnote
  f <- tempfile(fileext = ".csv")
  writeLines(c("No.,Kind,Title 1,Title 2,Population,Footnote 1,Footnote 2",
               "T-1,Table,Demographics,By Treatment Group,Safety Population,Note A,Percentages use N"), f)
  m <- list(output_id = "No.", type = "Kind", title = c("Title 1", "Title 2"),
            population = "Population", footnote = c("Footnote 1", "Footnote 2"))
  sp2 <- tflspec::tfl_read_toc(f, map = m)
  ch <- toc_changes(x, sp2, last)
  # nothing to ask: title 1 was edited here, but the TOC did not change it
  expect_false(any(ch$lines$action == "ask"))
  expect_identical(ch$kept$line, "1")
  expect_true(all(c("add", "update", "move") %in% ch$lines$action))
  y <- toc_apply(x, sp2, ch)
  expect_identical(sheet_rows(y, "titles", "T-1")$center,
                   c("Demographics (edited)", "By Treatment Group", "Safety Population",
                     "Our own third line"))
  expect_identical(sheet_rows(y, "footnotes", "T-1")$left,
                   c("Note A", "Percentages use N", "Our own footnote"))
  # the line edited here can take the TOC's text, chosen
  expect_identical(sheet_rows(toc_apply(x, sp2, ch, use_toc = "T-1|titles|1"),
                              "titles", "T-1")$center[1L], "Demographics")
  # again with the same TOC: nothing changes, nothing asked
  last2 <- toc_snapshot(sp2, toc_title_offset(y), last)
  ch2 <- toc_changes(y, sp2, last2)
  expect_identical(nrow(ch2$lines), 0L)
  expect_identical(ch2$reports$status, "same")
  # the TOC changes title 1 too: now it is asked about
  writeLines(c("No.,Kind,Title 1,Title 2,Population,Footnote 1,Footnote 2",
               "T-1,Table,Demography,By Treatment Group,Safety Population,Note A,Percentages use N"), f)
  sp3 <- tflspec::tfl_read_toc(f, map = m)
  ch3 <- toc_changes(y, sp3, last2)
  expect_identical(ch3$lines$action, "ask")
  expect_identical(sheet_rows(toc_apply(y, sp3, ch3, use_toc = "T-1|titles|1"),
                              "titles", "T-1")$center[c(1, 4)],
                   c("Demography", "Our own third line"))
})

test_that("a report once taken in from a TOC is said to be missing every time", {
  x <- new_planner()
  sp1 <- tflspec::tfl_read_toc(toc_file(c("T-1,Table,A,Safety Population,",
                                          "T-2,Table,B,Safety Population,")), map = toc_map)
  x <- toc_apply(x, sp1, toc_changes(x, sp1))
  last <- toc_snapshot(sp1, 0L)
  sp2 <- tflspec::tfl_read_toc(toc_file("T-1,Table,A,Safety Population,"), map = toc_map)
  ch2 <- toc_changes(x, sp2, last)
  expect_identical(ch2$reports$status[ch2$reports$output_id == "T-2"], "missing")
  last2 <- toc_snapshot(sp2, 0L, last)
  expect_false(last2[["T-2"]]$in_toc)
  ch3 <- toc_changes(x, sp2, last2)
  expect_identical(ch3$reports$status[ch3$reports$output_id == "T-2"], "missing")
})

test_that("the dialog: the last TOC said, the same file noticed, two rows of one ID refused, an xlsx read", {
  local_home()
  toc_study("TD")
  f1 <- file.path(tempdir(), "toc_a.csv")
  writeLines(c("No.,Kind,Title,Population,Footnotes",
               "T-1,Table,Demographics,Safety Population,"), f1)
  f2 <- file.path(tempdir(), "toc_dup.csv")
  writeLines(c("No.,Kind,Title,Population,Footnotes",
               "T-1,Table,Demographics,Safety Population,",
               "T-1,Table,Again,Safety Population,"), f2)
  f3 <- file.path(tempdir(), "toc_b.xlsx")
  writexl::write_xlsx(list(
    Cover = data.frame(x = "cover"),
    TOC = data.frame(`No.` = c("Study ABC", "No.", "T-2"),
                     Kind = c(NA, "Kind", "Table"),
                     Title = c(NA, "Title", "Vital signs"),
                     check.names = FALSE)), f3, col_names = FALSE)
  up <- function(f) data.frame(name = basename(f), datapath = f, stringsAsFactors = FALSE)
  map <- function(n) {
    # the first three items mapped, the rest (however many) not
    l <- c(list("No.", "Kind", "Title"), as.list(rep("", length(tflspec::.toc_fields) - 3L)))
    names(l) <- paste0("toc", n, "_map_", tflspec::.toc_fields)
    l
  }
  shiny::testServer(server_for("TD"), {
    rv <- session$userData$rv
    session$setInputs(toc_new = 1)
    expect_null(output$toc1_prev$html)
    session$setInputs(toc1_file = up(f1), toc1_skip = 0)
    do.call(session$setInputs, map(1))
    expect_match(output$toc1_do_btn$html, "Taking it in", fixed = TRUE)
    session$setInputs(toc1_do = 1)
    expect_identical(toc_imports(rv$study)$import_id, "TOC001")
    # again: the last one said; the same file noticed
    session$setInputs(toc_new = 2)
    expect_match(output$toc2_prev$html, "TOC001 (toc_a.csv", fixed = TRUE)
    session$setInputs(toc2_file = up(f1), toc2_skip = 0)
    expect_match(output$toc2_same_file$html, "same file as TOC001", fixed = TRUE)
    # two rows of one ID: said with the rows, Take it in off
    session$setInputs(toc_new = 3)
    session$setInputs(toc3_file = up(f2), toc3_skip = 0)
    do.call(session$setInputs, map(3))
    expect_match(output$toc3_changes$html, "T-1 is on more than one row (rows 2, 3)", fixed = TRUE)
    expect_false(grepl("\\sdisabled(\\s|>|=)", output$toc3_do_btn$html))
    session$setInputs(toc3_do = 1)
    expect_identical(nrow(toc_imports(rv$study)), 1L)
    # an xlsx: its sheet and the rows above its header
    session$setInputs(toc_new = 4)
    session$setInputs(toc4_file = up(f3))
    expect_match(output$toc4_where$html, "Cover", fixed = TRUE)
    session$setInputs(toc4_sheet = "TOC", toc4_skip = 1)
    do.call(session$setInputs, map(4))
    expect_match(output$toc4_changes$html, "New 1", fixed = TRUE)
    # T-1 is not in this TOC: said, and the reports with no change folded
    expect_match(output$toc4_changes$html, "Not in the TOC", fixed = TRUE)
    session$setInputs(toc4_type_1 = "listing", toc4_do = 1)
    expect_identical(report_info(rv$p, "T-2")$type, "listing")
    expect_identical(sheet_rows(rv$p, "titles", "T-2")$center, "Vital signs")
  })
})

test_that("the dialog: what was edited here is offered the TOC's text, line by line or all", {
  local_home()
  toc_study("TE")
  f1 <- file.path(tempdir(), "toc_e.csv")
  writeLines(c("No.,Kind,Title", "T-1,Table,Demographics"), f1)
  up <- function(f) data.frame(name = basename(f), datapath = f, stringsAsFactors = FALSE)
  map <- function(n) {
    l <- c(list("No.", "Kind", "Title"), as.list(rep("", length(tflspec::.toc_fields) - 3L)))
    names(l) <- paste0("toc", n, "_map_", tflspec::.toc_fields)
    l
  }
  shiny::testServer(server_for("TE"), {
    rv <- session$userData$rv
    session$setInputs(toc_new = 1)
    session$setInputs(toc1_file = up(f1), toc1_skip = 0)
    do.call(session$setInputs, map(1))
    session$setInputs(toc1_do = 1)
    # edited here
    r <- sheet_rows(rv$p, "titles", "T-1")
    rv$p <- .pgs_set_line(rv$p, "T-1", "titles", r$line[1L], center = "Demographics (edited)")
    # the same TOC again: the edit offered, unticked by default
    session$setInputs(toc_new = 2)
    session$setInputs(toc2_file = up(f1), toc2_skip = 0)
    do.call(session$setInputs, map(2))
    h <- output$toc2_changes$html
    expect_match(h, "were edited here", fixed = TRUE)
    expect_match(h, "toc2_use_all", fixed = TRUE)
    expect_match(h, "toc2_kept_1", fixed = TRUE)
    # all: the TOC's text
    session$setInputs(toc2_use_all = TRUE, toc2_do = 1)
    expect_identical(sheet_rows(rv$p, "titles", "T-1")$center[1L], "Demographics")
  })
})

test_that("the TOC's headings become the reports' sections; one given here is kept", {
  x <- new_planner()
  sp <- tflspec::tfl_read_toc(toc_file(c(
    ",14.1 Demographics,,,",
    "T-14-1-1,Table,Demographics,Safety Population,",
    "T-14-1-2,Table,Disposition,All Subjects,",
    ",14.3 Safety,,,",
    "T-14-3-1,Table,Overview of TEAEs,Safety Population,")), map = toc_map)
  y <- toc_apply(x, sp, toc_changes(x, sp))
  expect_identical(y$outputs$section,
                   c("14.1 Demographics", "14.1 Demographics", "14.3 Safety"))
  # the picker's sections are the headings, in the TOC's order
  r <- .report_rows(y)
  expect_identical(.section_order(unique(r$section)), c("14.1 Demographics", "14.3 Safety"))
  # a section written here stays when the TOC is taken in again
  y <- .set_toc_key(y, "section", stats::setNames(list("Mine"), y$outputs$output_id[1L]))
  z <- toc_apply(y, sp, toc_changes(y, sp, last = toc_snapshot(sp, toc_title_offset(y))))
  expect_identical(z$outputs$section[1L], "Mine")
  # one cleared here stays clear; one as the TOC said follows a new TOC
  last <- toc_snapshot(sp, toc_title_offset(y))
  y <- .set_toc_key(y, "section", stats::setNames(list(NULL), y$outputs$output_id[2L]))
  z <- toc_apply(y, sp, toc_changes(y, sp, last = last))
  expect_true(is.na(z$outputs$section[2L]))
  sp2 <- tflspec::tfl_read_toc(toc_file(c(
    ",14.1 Demographics,,,",
    "T-14-1-1,Table,Demographics,Safety Population,",
    "T-14-1-2,Table,Disposition,All Subjects,",
    ",14.3 Safety Summary,,,",
    "T-14-3-1,Table,Overview of TEAEs,Safety Population,")), map = toc_map)
  z2 <- toc_apply(y, sp2, toc_changes(y, sp2, last = last))
  expect_identical(z2$outputs$section[3L], "14.3 Safety Summary")
  # the section is not a row of the tokens sheet
  expect_false("OUTPUT_SECTION" %in% .normalize_sheet(z2$sheets$tokens, "tokens")$name)
  # edited or cleared here: offered (kept unless chosen); chosen, the TOC's
  ch <- toc_changes(y, sp, last = last)
  inf <- ch$info[ch$info$name == "OUTPUT_SECTION", ]
  expect_identical(inf$action[inf$output_id == "T-14-1-1"], "keep")
  expect_identical(inf$action[inf$output_id == "T-14-1-2"], "keep")
  w <- toc_apply(y, sp, ch, use_toc = c("T-14-1-1|info|OUTPUT_SECTION",
                                        "T-14-1-2|info|OUTPUT_SECTION"))
  expect_identical(w$outputs$section[1:2], c("14.1 Demographics", "14.1 Demographics"))
})

test_that("2-1-3-1: the template's footnote lines the TOC does not have are !unset; one equal to an imported footnote stays once; the page style's stay; no imported footnote changes nothing", {
  home <- withr_tempdir()
  old <- options(tflplanner.home = home)
  on.exit(options(old), add = TRUE)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  tdir <- file.path(s$path, "spec", "series", "tflspec_v1", "templates")
  # the template of T-14-3-1 (compact): two footnote lines on first:3/4; the page
  # style (page_standard): two on first:1/2 (a standard note is the ordinary case)
  f1 <- file.path(tdir, "compact.yml")
  writeLines(c(readLines(f1), "  footnotes:", "    '3': {left: Template note A}",
               "    '4': {left: Template note B}"), f1)
  f2 <- file.path(tdir, "page_standard.yml")
  writeLines(c(readLines(f2), "  footnotes:", "    first:", "      '1': {left: Page style note 1}",
               "      '2': {left: Page style note 2}"), f2)
  p <- suppressMessages(open_study(s$path))$planner
  shown <- function(x, id) {
    d <- .pgs_lines(.pgs_spec(x), id, "footnotes")
    d[!d$omitted, c("line", "left", "from"), drop = FALSE]
  }
  before <- shown(p, "T-14-3-1")
  expect_true(all(c("Template note A", "Template note B", "Page style note 1", "Page style note 2") %in% before$left))
  f <- tempfile(fileext = ".csv")
  # the TOC: the template's first note (other case, blanks) and a new one
  writeLines(c("No.,Kind,Title,Population,Footnote 1,Footnote 2",
               "T-14-3-1,Table,Time to event,Safety Population, template NOTE a ,A new note"), f)
  m <- toc_map
  m$footnote <- c("Footnote 1", "Footnote 2")
  sp <- tflspec::tfl_read_toc(f, map = m)
  ch <- toc_changes(p, sp)
  u <- ch$lines[ch$lines$action == "unset", ]
  expect_identical(u$output_id, "T-14-3-1")
  expect_identical(u$now, "Template note B")
  y <- toc_apply(p, sp, ch)
  after <- shown(y, "T-14-3-1")
  # printed once; B is gone; the page style's stays; the new note is the report's own
  expect_identical(sum(tolower(trimws(after$left)) == "template note a"), 1L)
  expect_false("Template note B" %in% after$left)
  expect_true(all(c("Page style note 1", "Page style note 2") %in% after$left))
  expect_identical(after$from[after$left == "A new note"], "own")
  # in order: the fixed lines, then the imported note
  expect_identical(utils::tail(after$left, 1L), "A new note")
  # taken in again: nothing more to leave out
  expect_false("unset" %in% toc_changes(y, sp)$lines$action)
  # a TOC with no footnote for the report: its template's lines stay
  writeLines(c("No.,Kind,Title,Population,Footnote 1", "T-14-3-1,Table,Time to event,Safety Population,"), f)
  m$footnote <- "Footnote 1"
  sp0 <- tflspec::tfl_read_toc(f, map = m)
  expect_false("unset" %in% toc_changes(p, sp0)$lines$action)
  expect_true("Template note B" %in% shown(toc_apply(p, sp0, toc_changes(p, sp0)), "T-14-3-1")$left)
})

# ---- the report's label is the TOC's first title text ------------------------

# A TOC with a title and a subtitle column (the Title cell may be the number alone)
toc2_read <- function(rows) {
  f <- tempfile(fileext = ".csv")
  writeLines(c("No.,Title,Sub,Population", rows), f)
  tflspec::tfl_read_toc(f, map = list(output_id = "No.", title = c("Title", "Sub"), population = "Population"))
}
toc2_label <- function(x, id) x$outputs$description[match(id, x$outputs$output_id)]

test_that("a report taken in from a TOC gets its first title text as its label; none, none", {
  sp <- toc2_read(c("T-1,Demographics,,Safety Population",
                    "T-2,Table 14.1.1,Adverse events,Safety Population",
                    "T-3,Table 14.1.2 Vital signs,,Safety Population",
                    "T-4,,,Safety Population"))
  x <- new_planner()
  y <- toc_apply(x, sp, toc_changes(x, sp))
  # the number alone is skipped; a title that starts with it gives the rest; the analysis set line is no title
  expect_identical(toc2_label(y, c("T-1", "T-2", "T-3", "T-4")),
                   c("Demographics", "Adverse events", "Vital signs", NA))
})

test_that("a TOC taken in again: a label equal to the last TOC's title follows it, an edited one stays and is asked", {
  x <- new_planner()
  sp1 <- toc2_read(c("T-1,Demographics,,Safety Population", "T-2,Adverse events,,Safety Population"))
  x <- toc_apply(x, sp1, toc_changes(x, sp1))
  last <- toc_snapshot(sp1, 0L)
  x <- .set_report_label(x, "T-2", "Our own title")
  sp2 <- toc2_read(c("T-1,Demographic characteristics,,Safety Population",
                     "T-2,Adverse events by SOC,,Safety Population"))
  ch <- toc_changes(x, sp2, last = last)
  lab <- ch$info[ch$info$name == "REPORT_LABEL", ]
  expect_identical(lab$action[match(c("T-1", "T-2"), lab$output_id)], c("update", "ask"))
  y <- toc_apply(x, sp2, ch, last = last)
  expect_identical(toc2_label(y, c("T-1", "T-2")), c("Demographic characteristics", "Our own title"))
  # chosen: the TOC's
  z <- toc_apply(x, sp2, ch, last = last, use_toc = "T-2|info|REPORT_LABEL")
  expect_identical(toc2_label(z, "T-2"), "Adverse events by SOC")
})

test_that("a study whose last TOC was taken in before the label was kept keeps its labels", {
  x <- new_planner()
  sp1 <- toc2_read("T-1,Demographics,,Safety Population")
  x <- toc_apply(x, sp1, toc_changes(x, sp1))
  x <- .set_report_label(x, x$outputs$output_id[1L], "Old label")
  last <- toc_snapshot(sp1, 0L)
  last[["T-1"]]$tokens$REPORT_LABEL <- NULL   # (the record of those days has none)
  sp2 <- toc2_read("T-1,Demographic characteristics,,Safety Population")
  ch <- toc_changes(x, sp2, last = last)
  expect_false("REPORT_LABEL" %in% ch$info$name)
  expect_identical(toc2_label(toc_apply(x, sp2, ch, last = last), "T-1"), "Old label")
})

# ---- what is taken in is in the study's files (#1513) ------------------------

test_that("everything a TOC gave a report is there after a save and an open, a second TOC's too", {
  f <- tempfile(fileext = ".csv")
  toc <- function(rows) {
    writeLines(c("No.,Kind,Title,Population,Footnote,Program,File,Section,Datasets,Remarks", rows), f)
    tflspec::tfl_read_toc(f, map = c(toc_map[names(toc_map) != "footnote"], footnote = "Footnote", program = "Program",
                                     file = "File", section = "Section", datasets = "Datasets", note = "Remarks"))
  }
  has <- function(p, id) {
    i <- match(id, p$outputs$output_id)
    list(list = as.list(p$outputs[i, c("description", "section", "datasets")]),
         type = report_info(p, id)$type, file = p$sheets$report[match(id, p$sheets$report$output_id), c("program", "file")],
         remark = .spec_output(p, id)$note, titles = sheet_rows(p, "titles", id)$center, notes = sheet_rows(p, "footnotes", id)$left,
         entry = lapply(.toc_entries(p)[[id]][sort(names(.toc_entries(p)[[id]]))], unlist))
  }
  s <- toc_study("TOCKEEP")
  s <- open_study("TOCKEEP")
  sp <- toc(c("T-1,Table,Demographics,Safety Population,Note A | Note B,dm.R,t_dm,14.1 Baseline,ADSL | ADVS,Same as study 1",
              "L-1,Listing,Deaths,Safety Population,Note L,,,16.2 Lists,ADAE,"))
  s$planner <- toc_apply(s$planner, sp, toc_changes(s$planner, sp))
  one <- lapply(c("T-1", "L-1"), function(id) has(s$planner, id))
  expect_identical(one[[1L]]$list$datasets, "ADSL | ADVS")
  expect_identical(one[[1L]]$notes, c("Note A", "Note B"))
  expect_identical(one[[1L]]$file$program, "dm.R")
  expect_identical(one[[1L]]$remark, "Same as study 1")
  expect_null(one[[2L]]$remark)
  expect_identical(one[[1L]]$file$file, "t_dm")
  suppressMessages(save_study(s))
  s <- open_study("TOCKEEP")
  expect_identical(lapply(c("T-1", "L-1"), function(id) has(s$planner, id)), one)
  # a note is taken away and another changed, a line added here stays after them
  last <- toc_snapshot(sp, toc_title_offset(s$planner))
  s$planner <- .pgs_set_line(s$planner, "T-1", "footnotes", "9", left = "Mine")
  sp2 <- toc("T-1,Table,Demographics,Safety Population,Note A2,dm2.R,t_dm,14.1 Baseline,ADSL,With height")
  s$planner <- toc_apply(s$planner, sp2, toc_changes(s$planner, sp2, last = last), last = last)
  two <- has(s$planner, "T-1")
  expect_identical(two$notes, c("Note A2", "Mine"))
  expect_identical(two$file$program, "dm2.R")
  expect_identical(two$remark, "With height")
  expect_identical(two$list$datasets, "ADSL")
  suppressMessages(save_study(s))
  expect_identical(has(open_study("TOCKEEP")$planner, "T-1"), two)
  expect_identical(has(open_study("TOCKEEP")$planner, "L-1"), one[[2L]])
})

test_that("a remark written in the app stays when the TOC is taken in again", {
  f <- tempfile(fileext = ".csv")
  toc <- function(remark) {
    writeLines(c("No.,Kind,Title,Remarks", paste0("T-1,Table,Demographics,", remark)), f)
    tflspec::tfl_read_toc(f, map = c(output_id = "No.", type = "Kind", title = "Title", note = "Remarks"))
  }
  p <- toc_planner()
  sp <- toc("One")
  p <- toc_apply(p, sp, toc_changes(p, sp))
  last <- toc_snapshot(sp, toc_title_offset(p))
  o <- .spec_output(p, "T-1")
  expect_identical(o$note, "One")
  o$note <- "Mine"
  p <- .spec_set_output(p, "T-1", o)
  sp <- toc("Two")
  expect_identical(.spec_output(toc_apply(p, sp, toc_changes(p, sp, last = last), last = last), "T-1")$note, "Mine")
})

test_that("a TOC's analysis set is in the list, the data, the study's TOC and on the page, before and after a save", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  f <- tempfile(fileext = ".csv")
  writeLines(c("No.,Kind,Title,Population,Datasets", "T-1,Table,Demographics,Safety Population,", "L-1,Listing,Deaths,Safety Population,ADAE",
               "F-1,Figure,KM,Safety Population,", "T-9,Table,Odd,A set of no study,"), f)
  sp <- tflspec::tfl_read_toc(f, map = c(toc_map[names(toc_map) != "footnote"], datasets = "Datasets"))
  pop <- toc_populations(s$planner, f, "No.", "Population")
  pop <- stats::setNames(pop$population_id, pop$output_id)
  expect_identical(unname(pop[c("T-1", "L-1", "F-1", "T-9")]), c("SAF", "SAF", "SAF", NA))
  s$planner <- toc_apply(s$planner, sp, toc_changes(s$planner, sp), populations = pop[!is.na(pop)])
  # (a report whose TOC names no dataset gets no such key)
  expect_false("datasets" %in% names(.toc_entries(s$planner)[["T-1"]]))
  expect_identical(unlist(.toc_entries(s$planner)[["L-1"]]$datasets), "ADAE")
  # (and the same for a report added with its set)
  for (k in report_types()) s$planner <- add_output(s$planner, paste0("X-", k), k, type = k, population = "SAF")
  said <- function(p, id) {
    d <- sheet_rows(.with_population_tokens(p), "tokens", id)
    list(list = p$outputs$population[match(id, p$outputs$output_id)], set = report_population(p, id),
         toc = unlist(.toc_entries(p)[[id]]$population), page = d$value[d$name == "OUTPUT_POPULATION"])
  }
  ids <- c("T-1", "L-1", "F-1", paste0("X-", report_types()))
  was <- lapply(c(ids, "T-9"), said, p = s$planner)
  for (x in was[seq_along(ids)]) expect_identical(unlist(x[1:3], use.names = FALSE), rep("SAF", 3L))
  # (one the study does not have: its text is printed, no set is chosen)
  expect_identical(was[[length(was)]]$page, "A set of no study")
  suppressMessages(save_study(s))
  p <- open_study(s$meta$study_id)$planner
  expect_identical(lapply(c(ids, "T-9"), said, p = p), was)
})
