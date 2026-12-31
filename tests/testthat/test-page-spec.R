# Step 3 on the YAML spec (#438, B4): a page's values read layer by layer
# (the report's own over each definition of its template's chain, the
# study's copy of the series; the study's tokens) with where they come
# from, written into the one layer's file, the key changed only

page_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))$planner
}

texts_changed <- function(a, b) {
  k <- union(names(a$spec$text), names(b$spec$text))
  k[!vapply(k, function(r) identical(a$spec$text[[r]], b$spec$text[[r]]), NA)]
}
lines_new <- function(a, b, rel) setdiff(b$spec$text[[rel]], a$spec$text[[rel]])

test_that("a value comes from the report or a definition of its template's chain; a line by its block", {
  skip_on_cran()
  p <- page_sample()
  sp <- .pgs_spec(p)
  # (T-14-3-1 is a compact table, the sample's own style in its copy:
  # compact > its page page_standard; its look style_table has
  # no page, so no layer; the study's tokens, study.yml)
  expect_identical(names(.pgs_layers(sp, "T-14-3-1")),
                   c("own", "def:compact", "def:page_standard", "study"))
  a <- .pgs_arg(sp, "T-14-3-1", "rtf_page", "margin_left_in")
  expect_identical(a$from, "def:compact")
  expect_identical(a$value, 0.5)
  expect_identical(.pgs_arg(sp, "L-16-2-7", "rtf_page", "orientation")$from, "own")
  # (the report's body line, then page_standard's two last lines: the program
  # line and the book page's slot, the standard footer's two lines are the user's decision)
  d <- .pgs_lines(sp, "T-14-3-1", "footer")
  expect_identical(d$line, c("1", "last:1", "last:2"))
  expect_identical(d$from, c("own", "def:page_standard", "def:page_standard"))
  d <- .pgs_lines(sp, "T-14-1-1", "header")
  expect_identical(d$line, paste0("first:", 1:6))
  expect_identical(unique(d$from), "def:page_standard")
  expect_identical(d$left[d$line == "first:1"], "{COMPANY}")
  # a definition's form: its own values (a page style extends none, and
  # writes every value)
  expect_identical(names(.pgs_layers(sp, "@tflspec_v1/page_small")), "own")
  expect_identical(.pgs_arg(sp, "@tflspec_v1/page_small", "rtf_page", "margin_left_in")$from, "own")
  expect_identical(.pgs_lines(sp, "@tflspec_v1/page_small", "footer")$from, c("own", "own"))
  # (NA: the study's page, page_standard)
  expect_identical(names(.pgs_layers(sp, NA_character_)), "own")
  expect_identical(.pgs_lines(sp, NA_character_, "header")$from, rep("own", 6L))
  expect_true(all(c("page_standard", "page_small", "compact") %in% .pgs_style_names(sp)))
  # (a look gives no page)
  expect_false("style_table" %in% .pgs_style_names(sp))
  expect_identical(.pgs_style_names(sp)[1L], "page_standard")
  # the reports a definition reaches: those whose chain has it
  expect_identical(sort(.pgs_def_reports(sp, "tflspec_v1/compact")), c("T-14-3-1", "T-14-3-1C"))
  expect_identical(.pgs_def_reports(sp, "tflspec_v1/page_small"), character())
  expect_true(all(c("T-14-1-1", "L-16-2-7", "T-14-3-1") %in% .pgs_def_reports(sp, "tflspec_v1/page_standard")))
})

test_that("a study-wide edit goes to the definition its value comes from; the page style for a key none sets", {
  skip_on_cran()
  p <- page_sample()
  sp <- .pgs_spec(p)
  # (a page style writes every value itself: an edit of page_small's
  # dialog is page_small's -- its margin, its header, a key none sets)
  q <- .pgs_set_arg(p, "@tflspec_v1/page_small", "rtf_page", "margin_left_in", 0.6)
  expect_identical(names(q$style_edits), "tflspec_v1/page_small")
  expect_identical(q$style_edits[["tflspec_v1/page_small"]]$rtf_page$margin_left_in, 0.6)
  q <- .pgs_set_line(q, "@tflspec_v1/page_small", "header", "first:1", left = "Other Pharma",
                     right = "DRAFT")
  expect_identical(names(q$style_edits), "tflspec_v1/page_small")
  expect_identical(q$style_edits[["tflspec_v1/page_small"]]$header$first[[1L]]$left, "Other Pharma")
  q <- .pgs_set_arg(q, "@tflspec_v1/page_small", "rtf_document", "watermark", "DRAFT")
  expect_identical(q$style_edits[["tflspec_v1/page_small"]]$rtf_document$watermark, "DRAFT")
  # (a compact table's key none sets: its page style, page_standard)
  q <- .pgs_set_arg(q, "@tflspec_v1/compact", "rtf_document", "watermark", "DRAFT")
  expect_identical(q$style_edits[["tflspec_v1/page_standard"]]$rtf_document$watermark, "DRAFT")
  # (read back through the layers: a report reached sees it, with its source)
  sq <- .pgs_spec(q)
  a <- .pgs_arg(sq, "T-14-1-1", "rtf_document", "watermark")
  expect_identical(list(a$value, a$from), list("DRAFT", "def:page_standard"))
  # (the spec's files are not changed: the save writes the copies)
  expect_identical(texts_changed(p, q), character())
  # (back to the file's page: no edit left)
  r <- .pgs_set_arg(p, "@tflspec_v1/page_small", "rtf_page", "margin_left_in", 0.6)
  r <- .pgs_set_arg(r, "@tflspec_v1/page_small", "rtf_page", "margin_left_in", 0.5)
  expect_false("tflspec_v1/page_small" %in% names(r$style_edits))
  # a report's own edit is its own file's
  s <- .pgs_set_arg(p, "T-14-1-1", "rtf_page", "margin_left_in", 0.6)
  expect_null(s$style_edits)
  expect_identical(texts_changed(p, s), "spec/outputs/T-14-1-1.yml")
})

test_that("a value set back to the file's leaves no edit when the file keys its lines by number", {
  skip_on_cran()
  p <- page_sample()
  # (the study's copy of page_small with its lines keyed, '1': ..., as
  # tflspec's page styles write them)
  ch <- .pgs_chain(.pgs_spec(p)$study, "tflspec_v1/page_small")
  f <- ch$files[[match("page_small", ch$chain)]]
  y <- readLines(f)
  at <- grep("^      - ", y)
  y[at] <- sprintf("      '%d': %s", seq_along(at), sub("^      - ", "", y[at]))
  writeLines(y, f)
  expect_identical(names(.pgs_chain(.pgs_spec(p)$study, "tflspec_v1/page_small")$pages$page_small$header$first)[1:2],
                   c("1", "2"))
  r <- .pgs_set_arg(p, "@tflspec_v1/page_small", "rtf_page", "margin_left_in", 0.6)
  expect_true("tflspec_v1/page_small" %in% names(r$style_edits))
  r <- .pgs_set_arg(r, "@tflspec_v1/page_small", "rtf_page", "margin_left_in", 0.5)
  expect_false("tflspec_v1/page_small" %in% names(r$style_edits))
})

test_that("a code report chooses its page style (its look kept); a template report's is its template's", {
  skip_on_cran()
  p <- page_sample()
  q <- .pgs_set_style(p, "T-14-1-1", "page_small")
  expect_identical(.pgs_spec(q)$outputs[["T-14-1-1"]]$template$name, "tflspec_v1/page_small+style_table")
  expect_identical(lines_new(p, q, "spec/outputs/T-14-1-1.yml"),
                   "  name: [tflspec_v1/page_small, tflspec_v1/style_table]")
  expect_identical(.pgs_arg(.pgs_spec(q), "T-14-1-1", "rtf_page", "margin_left_in")$from, "def:page_small")
  expect_identical(.pgs_set_style(q, "T-14-1-1", "page_small"), q)
  expect_error(.pgs_set_style(p, "T-14-1-1", "no_such_style"), "No style")
  expect_error(.pgs_set_style(p, "T-14-1-1", "style_table"), "No style style_table")
  # a report whose template is a layout, not a style, takes the layout's style
  r <- .spec_ensure(p)
  o <- r$spec$outputs[["T-14-1-1"]]
  o$template <- list(name = "tflspec_v1/t_summary")
  r$spec$outputs[["T-14-1-1"]] <- o
  expect_error(.pgs_set_style(r, "T-14-1-1", "page_small"), "its template's style")
})

test_that("an argument written into the report's file only, and back; the same as below is nothing", {
  skip_on_cran()
  p <- page_sample()
  q <- .pgs_set_arg(p, "T-14-1-1", "rtf_page", "orientation", .pgs_value("portrait", "choice"))
  expect_identical(texts_changed(p, q), "spec/outputs/T-14-1-1.yml")
  expect_identical(lines_new(p, q, "spec/outputs/T-14-1-1.yml"), c("  rtf_page:", "    orientation: portrait"))
  # the view: the page sheet's row of the report
  expect_identical(sheet_rows(q, "page", "T-14-1-1")$orientation, "portrait")
  expect_true(any(grepl("orientation = \"portrait\"", program_code(q, "T-14-1-1"), fixed = TRUE)))
  r <- .pgs_set_arg(q, "T-14-1-1", "rtf_page", "orientation", NULL)
  expect_identical(texts_changed(p, r), character())
  expect_identical(.planner_body(r), .planner_body(p))
  expect_identical(program_code(r, "T-14-1-1"), program_code(p, "T-14-1-1"))
  # compact's 0.5 typed: nothing
  expect_identical(texts_changed(p, .pgs_set_arg(p, "T-14-3-1", "rtf_page", "margin_left_in",
                                                 .pgs_value("0.5", "number"))), character())
  # an argument no sheet has a column for
  q <- .pgs_set_arg(p, "T-14-1-1", "rtf_style", "row_height_twips", .pgs_value("300", "number"))
  expect_identical(lines_new(p, q, "spec/outputs/T-14-1-1.yml"),
                   c("  rtf_style:", "    row_height_twips: 300"))
  expect_error(.pgs_value("big", "pt"), "number of points")
  expect_identical(.pgs_value("8", "pt"), 16L)
  expect_identical(.pgs_value("fit", "inches"), "fit")
  expect_identical(.pgs_value("6", "inches"), 8640L)
  expect_s3_class(.pgs_value("(none)", "text"), "tfl_unset")
})

test_that("!unset: a line, a token, a value left out; Revert takes it back", {
  skip_on_cran()
  p <- page_sample()
  # (a configuration's line is left out by its block and number: standard's
  # last:1 is the "Generated on" line)
  q <- .pgs_set_line(p, "T-14-1-1", "footer", "last:1", omit = TRUE)
  expect_identical(lines_new(p, q, "spec/outputs/T-14-1-1.yml"),
                   c("    last:", "      '1': !unset ''"))
  d <- .pgs_lines(.pgs_spec(q), "T-14-1-1", "footer")
  expect_true(d$omitted[d$line == "last:1"])
  expect_false(any(grepl("Generated on", program_code(q, "T-14-1-1"), fixed = TRUE)))
  r <- .pgs_set_line(q, "T-14-1-1", "footer", "last:1", drop = TRUE)
  expect_identical(texts_changed(p, r), character())
  # a value of the study's standard taken away in one report (the standard
  # is the series copy's definition: an unsaved edit, the save writes it)
  q <- .pgs_set_arg(p, NA, "rtf_document", "watermark", "DRAFT")
  expect_identical(texts_changed(p, q), character())
  expect_identical(q$style_edits[["tflspec_v1/page_standard"]]$rtf_document$watermark, "DRAFT")
  expect_identical(.pgs_arg(.pgs_spec(q), "T-14-1-1", "rtf_document", "watermark")$value, "DRAFT")
  r <- .pgs_set_arg(q, "T-14-1-1", "rtf_document", "watermark", tflspec::tfl_unset())
  expect_identical(lines_new(q, r, "spec/outputs/T-14-1-1.yml"),
                   c("  rtf_document:", "    watermark: !unset ''"))
  expect_identical(.pgs_arg(.pgs_spec(r), "T-14-1-1", "rtf_document", "watermark")$unset, TRUE)
  # (none) where nothing below says it: nothing
  expect_identical(texts_changed(p, .pgs_set_arg(p, "T-14-1-1", "rtf_document", "watermark",
                                                 tflspec::tfl_unset())), character())
  # a token
  q <- .pgs_set_token(p, "T-14-1-1", "OUTPUT_TITLE", tflspec::tfl_unset())
  expect_true(.pgs_tokens(.pgs_spec(q), "T-14-1-1")$omitted[1L])
  # a line of the configuration's changed here: its own, in its block; a cell
  # left blank over one below: !unset
  q <- .pgs_set_line(p, "T-14-1-1", "header", "first:2", left = "Protocol X")
  expect_identical(lines_new(p, q, "spec/outputs/T-14-1-1.yml"),
                   c("  header:", "    first:", "      '2':", "        left: Protocol X", "        right: !unset ''"))
})

test_that("the study's token goes to study.yml tokens:, edited on the default configuration's form", {
  skip_on_cran()
  p <- page_sample()
  # (the sample's study.yml has tokens: COMPANY and STATUS, the page's)
  q <- .pgs_set_token(p, NA, "COMPANY", "Other Pharma")
  expect_identical(texts_changed(p, q), "study.yml")
  expect_identical(q$spec$study$study$tokens, list(COMPANY = "Other Pharma", STATUS = "DRAFT"))
  expect_true(any(grepl("^tokens:", q$spec$text[["study.yml"]])))
  d <- .pgs_tokens(.pgs_spec(q), "T-14-1-1")
  expect_identical(d$from[d$name == "COMPANY"], "study")
  # (a report's own value goes over it, in its file)
  r <- .pgs_set_token(q, "T-14-1-1", "COMPANY", "Other")
  expect_identical(texts_changed(q, r), "spec/outputs/T-14-1-1.yml")
  # (none left: no block)
  s <- .pgs_set_token(.pgs_set_token(q, NA, "COMPANY", NULL), NA, "STATUS", NULL)
  expect_false(any(grepl("^tokens:", s$spec$text[["study.yml"]])))
  # (back: the file as it was)
  expect_identical(texts_changed(p, .pgs_set_token(q, NA, "COMPANY", "ACME Pharma")), character())
})

test_that("the form: a card a function, the arguments with a value first, labels with the argument", {
  skip_on_cran()
  p <- page_sample()
  h <- as.character(.page_form_ui(p, "T-14-3-1", identity))
  expect_match(h, "(rtf_document(page =))", fixed = TRUE)
  expect_match(h, "(rtf_section(footer =))", fixed = TRUE)
  expect_match(h, "(font_size_half_points)", fixed = TRUE)
  # (the label says the unit shown; the half points the code has, in its (i))
  expect_match(h, "The code writes half points: font_size_half_points = pt x 2", fixed = TRUE)
  expect_false(grepl("= pt x 2)", h, fixed = TRUE))
  # the other settings: folded ("More settings"), each with rtfreporter's default
  expect_false(grepl("pg-lower\" open", h, fixed = TRUE))
  expect_match(h, "rtfreporter's default", fixed = TRUE)
  expect_match(h, "(margin_top_in)", fixed = TRUE)
  # (a value of the template's chain says its definition: T-14-3-1 is a compact)
  expect_match(h, "compact", fixed = TRUE)
  # the paper card's two rows above (paper, orientation, font, size; the
  # margins), whether written or not; the rest folded
  expect_lt(regexpr("data-arg=\"paper_size\"", h, fixed = TRUE), regexpr("margin_top_in", h, fixed = TRUE))
  expect_lt(regexpr("margin_top_in", h, fixed = TRUE), regexpr("More settings (", h, fixed = TRUE))
  # no figure card for a table
  expect_false(grepl("rtf_figures", h, fixed = TRUE))
  q <- .pgs_set_arg(p, "T-14-3-1", "rtf_page", "margin_top_in", 0.7)
  h <- as.character(.page_form_ui(q, "T-14-3-1", identity))
  expect_match(h, "pg-badge-own", fixed = TRUE)
  # (the badge itself takes the value back: no Revert button on a field, 3-3-5)
  back <- regmatches(h, gregexpr("<button[^>]*data-act=\"reset\"[^>]*>", h))[[1L]]
  expect_length(back, 1L)
  for (x in c("rp-badge-press", "pg-badge-own", "data-fn=\"rtf_page\"", "data-arg=\"margin_top_in\"")) {
    expect_match(back, x, fixed = TRUE)
  }
  # Standard and a pattern: both content cards
  h <- as.character(.page_form_ui(p, NA, identity))
  expect_match(h, "rtf_tables", fixed = TRUE)
  expect_match(h, "rtf_figures", fixed = TRUE)
})

test_that("step 3's form in the app: an argument, a line, the style, the study saved changes one file", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  root <- s$path
  md5 <- function() tools::md5sum(file.path(root, .spec_files_yaml(root)))
  before <- md5()
  shiny::testServer(server_for("SAMPLE-01"), {
    rv <- session$userData$rv
    session$setInputs(target = "T-14-1-1", nav = "make", step = "page")
    session$setInputs(pg_edit = list(kind = "arg", fn = "rtf_page", arg = "orientation",
                                     value = "portrait", n = 1))
    expect_identical(rv$p$spec$outputs[["T-14-1-1"]]$page$rtf_page$orientation, "portrait")
    expect_match(output$page_form$html, "pg-badge-own", fixed = TRUE)
    session$setInputs(pg_act = list(act = "omit", band = "footer", line = "last:98", n = 2))
    expect_s3_class(rv$p$spec$outputs[["T-14-1-1"]]$page$footer$last[["98"]], "tfl_unset")
    session$setInputs(pg_act = list(act = "drop", band = "footer", line = "last:98", n = 3))
    # the first page's sample follows an edit
    expect_false(grepl("Protocol X", output$page_sample$html, fixed = TRUE))
    session$setInputs(pg_act = list(act = "own", band = "header", line = "first:2", n = 4))
    session$setInputs(pg_edit = list(kind = "line", band = "header", line = "first:2", part = "left",
                                     value = "Protocol X", n = 5))
    session$elapse(3000)
    # (the report's YAML says it, the form shows it, and the first page's
    # sample prints it)
    expect_match(output$page_sample$html, "Protocol X", fixed = TRUE)
    expect_identical(rv$p$spec$outputs[["T-14-1-1"]]$page$header$first[["2"]]$left, "Protocol X")
    expect_match(output$page_form$html, 'value="Protocol X"', fixed = TRUE)
    session$setInputs(pg_act = list(act = "drop", band = "header", line = "first:2", n = 6))
    session$setInputs(page_pattern_by = list(report = "T-14-1-1", value = "page_small"))
    expect_identical(rv$p$spec$outputs[["T-14-1-1"]]$template$name, "tflspec_v1/page_small+style_table")
    session$setInputs(page_pattern_by = list(report = "T-14-1-1", value = "page_standard"))
    session$setInputs(save = 1)
  })
  after <- md5()
  expect_identical(names(after)[after != before], file.path(root, "spec/outputs/T-14-1-1.yml"))
})

test_that("a series' style: read from the study's copy, a code report chooses it", {
  skip_on_cran()
  home <- withr_tempdir()
  old <- options(tflplanner.home = home)
  on.exit(options(old), add = TRUE)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  p <- .spec_ensure(s$planner)
  tpl <- file.path(s$path, "spec", "series", "tflspec_v1", "templates")
  # (the study's copy is read, no reread: a page the study gives its copy)
  f <- file.path(tpl, "page_small.yml")
  expect_true(file.exists(f))
  x <- readLines(f)
  expect_true(any(grepl("margin_left_in: 0.5", x, fixed = TRUE)))
  writeLines(sub("margin_left_in: 0.5", "margin_left_in: 0.4", x, fixed = TRUE), f)
  # a code report on it: the copy's page
  q <- .pgs_set_style(p, "L-16-2-7", "page_small")
  sp <- .pgs_spec(q)
  a <- .pgs_arg(sp, "L-16-2-7", "rtf_page", "margin_left_in")
  expect_identical(list(a$value, a$from), list(0.4, "def:page_small"))
})

test_that("the paper card: paper, orientation, font, size; then the four margins (screen order)", {
  p <- .spec_rebase(.planner_from_yaml(system.file("sample", "SAMPLE-01", package = "tflplanner")), list())
  sp <- .pgs_spec(p)
  h <- as.character(.page_paper_ui(sp, NA_character_, function(x) x))
  at <- function(a) regexpr(sprintf('data-arg="%s"', a), h, fixed = TRUE)
  args <- c("paper_size", "orientation", "font_table", "font_size_half_points")
  pos <- vapply(args, at, 0)
  said <- pos[pos > 0]
  expect_identical(names(said), names(sort(said)))
  # the font and the size are not in their own cards any more
  h2 <- as.character(.page_form_ui(p, NA_character_, function(x) x))
  n <- function(x) lengths(regmatches(x, gregexpr('data-arg="font_table"', x, fixed = TRUE)))
  expect_identical(n(h2), n(h))
})

test_that("a page value its function refuses is marked, kept as typed, and said by the sample", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  sp <- .pgs_spec(s$planner)
  # nothing in the sample study is refused
  for (id in s$planner$outputs$output_id) {
    expect_length(.pgs_problems(sp, id), 0L)
  }
  # (a width the template fills in is not judged, one typed over it is)
  w <- "rtf_figures:width_twips"
  expect_identical(.pgs_arg(sp, "F-14-2-4", "rtf_figures", "width_twips")$value, "{panels_fit}")
  expect_named(.pgs_problems(sp, "F-14-2-4", "figure", stats::setNames(list("{panels_fit}"), w)), w)
  f <- .pgs_field("rtf_page", "margin_top_in")
  expect_identical(vapply(c("-1", "abc", "0", "0.5", "", "(none)"), function(v) .pgs_bad_text(f, v), NA,
                          USE.NAMES = FALSE), c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_false(.pgs_bad_text(.pgs_field("rtf_style", "row_height_twips"), "0"))
  expect_true(.pgs_bad_text(.pgs_field("rtf_style", "row_height_twips"), "1.5"))
  shiny::testServer(server_for("SAMPLE-01"), {
    rv <- session$userData$rv
    session$setInputs(target = "T-14-1-1", nav = "make", step = "page")
    edit <- function(fn, arg, value) {
      session$setInputs(pg_edit = list(kind = "arg", fn = fn, arg = arg, value = value, n = runif(1)))
    }
    margin <- function() rv$p$spec$outputs[["T-14-1-1"]]$page$rtf_page$margin_top_in
    expect_no_match(output$page_sample$html, "The page cannot be made from", fixed = TRUE)
    edit("rtf_page", "margin_top_in", "abc")
    expect_identical(margin(), "abc")
    expect_match(output$page_sample$html, "The page cannot be made from", fixed = TRUE)
    expect_match(output$page_sample$html, "(margin_top_in)", fixed = TRUE)
    edit("rtf_page", "margin_top_in", "1")
    expect_no_match(output$page_sample$html, "The page cannot be made from", fixed = TRUE)
    # a size that cannot be written stays typed only, and is said too
    before <- rv$p$spec$text
    edit("rtf_style", "font_size_half_points", "big")
    expect_identical(rv$p$spec$text, before)
    expect_match(output$page_sample$html, "(font_size_half_points)", fixed = TRUE)
    edit("rtf_style", "font_size_half_points", "9")
    expect_no_match(output$page_sample$html, "The page cannot be made from", fixed = TRUE)
  })
})

test_that("rtfreporter's values to insert are said in Japanese", {
  d <- .pg_builtins()
  d <- d[nzchar(d$description), , drop = FALSE]
  s <- .strings()
  expect_identical(setdiff(d$description, s$en[nzchar(s$ja)]), character())
})

test_that("3-14-2-1: each value says the file it is written in; 3-13-2-1: the layer below a report's own value is read under it", {
  skip_on_cran()
  p <- page_sample()
  sp <- .pgs_spec(p)
  f <- .pgs_files(sp, "T-14-3-1")
  dir <- sp$study$dir
  expect_identical(names(f), c("own", "def:compact", "def:page_standard", "study"))
  expect_true(all(file.exists(file.path(dir, unlist(f)))))
  expect_match(f$own, "outputs/T-14-3-1.yml", fixed = TRUE)
  expect_match(f[["def:page_standard"]], "page_standard.yml", fixed = TRUE)
  # a definition's own form: its own file
  expect_match(.pgs_files(sp, "@tflspec_v1/page_small")$own, "page_small.yml", fixed = TRUE)
  h <- as.character(.page_form_ui(p, "T-14-3-1", identity))
  expect_match(h, sprintf("title=\"Written in %s\"", f[["def:compact"]]), fixed = TRUE)
  below <- function(h) {
    h <- gsub("\n *", "", h)
    regmatches(h, gregexpr("<div class=\"pg-below\">.*?</div>", h, perl = TRUE))[[1L]]
  }
  # an argument: compact's 0.5 stays in sight under the report's 0.7
  n0 <- length(below(h))
  q <- .pgs_set_arg(p, "T-14-3-1", "rtf_page", "margin_left_in", 0.7)
  b <- below(as.character(.page_form_ui(q, "T-14-3-1", identity)))
  expect_length(b, n0 + 1L)
  expect_true(any(grepl("compact", b, fixed = TRUE) & grepl(">0.5</span>", b, fixed = TRUE)))
  # a line of the header, and one left out
  q <- .pgs_set_line(p, "T-14-1-1", "header", "first:1", left = "Another company")
  b <- below(as.character(.page_form_ui(q, "T-14-1-1", identity)))
  expect_true(any(grepl("page_standard", b, fixed = TRUE) & grepl("{COMPANY}", b, fixed = TRUE)))
  # nothing below a value only the report has
  expect_null(.pg_below(NA_character_, "x", NA, identity))
})

test_that("a line's own row height stays when its text is changed", {
  skip_on_cran()
  local_home()
  suppressMessages(.create_sample01(run = FALSE))
  id <- "T-14-1-1"
  s <- suppressMessages(open_study("SAMPLE-01"))
  f <- file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
  y <- readLines(f)
  at <- grep("left: SD = Standard Deviation.", y, fixed = TRUE)
  y <- append(y, "      row_height_twips: 400", at)
  writeLines(y, f)
  s <- suppressMessages(open_study("SAMPLE-01"))
  s$planner <- set_page_line(s$planner, id, "footer", "1", left = "SD, changed")
  suppressMessages(save_study(s))
  y[at] <- "      left: SD, changed"
  expect_identical(readLines(f), y)
  # (reverted: the line is gone whole, as before)
  s <- suppressMessages(open_study("SAMPLE-01"))
  s$planner <- set_page_line(s$planner, id, "footer", "1", how = "drop")
  suppressMessages(save_study(s))
  expect_false(any(grepl("row_height_twips", readLines(f))))
})
