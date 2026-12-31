# The GUI writes the definition; what it cannot show it must not change
# (design 13-2).  One test a form of steps 1, 3 and 4: a definition with
# values the form does not draw is read, shown, one other field changed
# and saved -- and those values are as they were.

# (slow: its tests write study folders or start the app -- run on CI
# and locally with NOT_CRAN=true, not in CRAN's check)
skip_on_cran()
skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

# what rhandsontable sends when one cell of a grid drawn by the app is
# changed: the grid's own rows (as the browser has them), one cell new
grid_edit <- function(session, output, id, row, col, value) {
  w <- jsonlite::fromJSON(output[[id]], simplifyVector = FALSE)$x
  hdr <- unlist(w$colHeaders)
  j <- match(col, hdr)
  data <- w$data
  old <- data[[row]][[j]]
  data[[row]][[j]] <- value
  v <- list(list(
    data = data,
    changes = list(event = "afterChange",
                   changes = list(list(row - 1L, col, old, value))),
    params = list(planner_key = w$planner_key, rClass = "data.frame",
                  rColHeaders = as.list(hdr), rColClasses = w$rColClasses,
                  rDataDim = list(length(data), length(hdr)))))
  names(v) <- id
  do.call(session$setInputs, v)
}

# values a form or grid could take for something else: text that looks
# like a number or a logical, a line break, a bar, a token, a blank cell
.odd <- c("007", "TRUE", "a\nb", "x | y", "{STUDY}", "1.50", NA)

test_that("the code lists' dialog: a grid edit changes that cell and nothing else", {
  local_home()
  p <- add_output(new_planner(), "T1", type = "table", description = "one")
  p <- add_output(p, "T2", type = "table", description = "other")
  text_sheets <- list(
    codelists = function(n) data.frame(variable = "SEX", value = paste0("v", seq_len(n)),
                                       label = .odd[seq_len(n)], order = c("2", "1", "3")[seq_len(n)]),
    # (a list is held in the object in its order, every value with its place: no blank order)
    titles = function(n) data.frame(line = as.character(seq_len(n)), left = .odd[seq_len(n)],
                                    center = rev(.odd)[seq_len(n)], right = "r"),
    footnotes = function(n) data.frame(line = as.character(seq_len(n)), left = .odd[seq_len(n)]),
    header = function(n) data.frame(line = as.character(seq_len(n)), left = "{STUDY}",
                                    right = .odd[seq_len(n)]),
    footer = function(n) data.frame(line = as.character(seq_len(n)), center = .odd[seq_len(n)]),
    tokens = function(n) data.frame(name = paste0("TK", seq_len(n)), value = .odd[seq_len(n)]))
  for (id in c("T1", "T2")) {
    n <- if (id == "T1") 3L else 2L
    p <- set_codelist(p, id, text_sheets$codelists(n))
    for (band in c("titles", "footnotes", "header", "footer")) {
      d <- text_sheets[[band]](n)
      # (the series' standard header has its lines on the first placement)
      if (band == "header") d$line <- paste0("first:", d$line)
      for (i in seq_len(n)) p <- do.call(.pgs_set_line, c(list(p, id, band), as.list(d[i, ])))
    }
    d <- text_sheets$tokens(n)
    for (i in seq_len(n)) p <- .pgs_set_token(p, id, d$name[i], d$value[i])
  }
  # (a code list is a report's: no study defaults; the sheets of the look
  # hold reports only, tflspec#1078 -- the study's look is its copy of its
  # series --: the tokens alone have study rows, study.yml's)
  p <- .pgs_set_token(p, NA, "TK1", .odd[1L])
  # the page and the report: settings the app draws no field for.  (A value
  # the series says already is not kept: portrait.  A report with no page
  # header has no header lines of its own: T1's go.)
  p <- .pgs_set_arg(p, "T1", "rtf_page", "orientation", "portrait")
  p <- .pgs_set_arg(p, "T1", "rtf_page", "margin_top_in", 1.25)
  p <- .pgs_set_arg(p, "T1", "rtf_style", "markup", "TRUE")
  p <- .pgs_set_arg(p, "T1", "rtf_document", "watermark", "DRAFT")
  p <- .pgs_set_band(p, "T1", "header", tflspec::tfl_unset())
  new_study("S1", planner = p)
  shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    # the code lists' editor (1-1's dialog): every variable
    session$setInputs(target = "T1", nav = "make", step = "page")
    session$setInputs(cl21_open = 1, cl21_all = TRUE)
    before <- rv$p
    d <- sheet_rows(before, "codelists", "T1")
    # one cell changed: the last column of the first row
    # (a code list's `list` cell names one of the study's lists, which the
    # grid does not set: one row's cell alone would not agree with the
    # variable's other rows either -- test-codelist-refs.R tests it)
    col <- setdiff(names(d), c("output_id", "note", "list"))
    col <- col[length(col)]
    grid_edit(session, output, "cl21_hot", 1L, col, "changed")
    after <- sheet_rows(rv$p, "codelists", "T1")
    want <- d
    want[[col]][1L] <- "changed"
    # (a code list is held in its `order`: the same rows, in that order)
    want <- want[order(as.numeric(want$order)), , drop = FALSE]
    rownames(want) <- NULL
    expect_identical(after, want)
    # the other sheets, the other report's rows and the study defaults: untouched
    for (sh in c(names(text_sheets), "page", "report")) {
      for (id in c("T1", "T2", NA)) {
        if (sh == "codelists" && identical(id, "T1")) next
        expect_identical(sheet_rows(rv$p, sh, id), sheet_rows(before, sh, id), info = paste(sh, id))
      }
    }
    edited <- rv$p
    session$setInputs(save = 1)
    saved <- open_study("S1")$planner
    for (sh in c(names(text_sheets), "page", "report")) {
      expect_identical(saved$sheets[[sh]], edited$sheets[[sh]], info = sh)
    }
  })
})

# a table study with an ARD read for the builder: AGE (continuous), SEX
# (categorical) by TRT01A
builder_study <- function(id, p) {
  s <- new_study("B1", planner = p)
  ard <- cards::ard_stack(cards::ADSL, .by = TRT01A,
                          cards::ard_continuous(variables = AGE),
                          cards::ard_categorical(variables = SEX))
  data <- rtfreporter::normalize_ard(ard)
  m <- ard_meta(ard, data)
  f <- .meta_file(s, id)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  saveRDS(m, f)
  saveRDS(data, sub("[.]rds$", "_data.rds", f))
  m
}

# every field of the builder's form as the browser has it once drawn
builder_show <- function(session, bform) {
  st <- bform$st
  b <- function(x) paste0("b", bform$n, "_", x)
  v <- list()
  v[[b("key")]] <- st$key
  v[[b("vars")]] <- st$variables$variable
  for (k in st$key) v[[b(paste0("arms_", make.names(k)))]] <- st$arms[[k]]
  v[[b("rows")]] <- st$rows
  v[[b("value")]] <- st$value
  for (k in names(st$digits)) v[[b(paste0("dg_", k))]] <- st$digits[[k]]
  v[[b("cat")]] <- st$cat_format
  v[[b("pct")]] <- st$pct_decimals
  for (i in seq_len(nrow(st$variables))) {
    v[[b(paste0("lab", i))]] <- st$variables$label[i] %||% ""
    lv <- st$levels[[st$variables$variable[i]]]
    if (length(lv)) v[[b(paste0("lv", i))]] <- lv
  }
  do.call(session$setInputs, v)
  session$elapse(1000)
}

test_that("step 2, the table builder: what it cannot show stays as written", {
  skip_on_cran()
  local_home()
  p <- add_output(new_planner(), "T-DM", type = "table")
  # a statistic's own template and digits, a condition, significant
  # digits; a categorical template that is none of the builder's formats
  p <- .spec_set_items(p, "T-DM", list(
    list(fn = "table_plan", args = list(cols = "TRT01A", rows = list(group = "variable"))),
    list(fn = "plan_cells", args = list(
      continuous = tflspec::tfl_call("cell_rows", list(
        n = "{N}", `Mean (SD)` = "{mean:.2f} [{sd:.3f}]",
        Median = list(tflspec::tfl_r("!is.na(median) ~ \"{median:.3s}\"")))),
      categorical = "{n:.0f} [{p:.1f}%]", na = "-")),
    list(fn = "plan_levels", args = list(variable = c("AGE", "SEX"), .drop_empty = "SEX")),
    list(fn = "plan_labels", args = list(variable = list(AGE = "Age (years)"))),
    list(fn = "plan_sort", args = list(keys = TRUE)),
    list(fn = "plan_columns", args = list(widths = list(.values = 3))),
    list(fn = "plan_cell_style", args = list(
      where = tflspec::tfl_r("label == \"Mean (SD)\""), bold = TRUE))))
  builder_study("T-DM", p)
  shiny::testServer(server_for("B1"), {
    rv <- session$userData$rv
    bform <- session$userData$bform
    p0 <- rv$p
    session$setInputs(target = "T-DM", nav = "make", step = "content",
                      content_nav = "content", table_right = "result")
    expect_false(is.null(bform$st))
    # shown: nothing written
    builder_show(session, bform)
    for (sh in table_sheets()) {
      expect_identical(sheet_rows(rv$p, sh, "T-DM"), sheet_rows(p0, sh, "T-DM"),
                       info = paste("shown:", sh))
    }
    # (written into the report's YAML items, #417: the sheets are their view)
    content <- function(x) .spec_output(x, "T-DM")$content
    item <- function(x, fn) Filter(function(it) identical(it$fn, fn), content(x))[[1L]]$args
    c0 <- content(p0)
    # one label changed: that label, nothing else
    i <- match("SEX", bform$st$variables$variable)
    v <- list()
    v[[paste0("b", bform$n, "_lab", i)]] <- "Sex"
    do.call(session$setInputs, v)
    session$elapse(1000)
    # (the headings under `variable =`, as tflspec writes them: #358)
    expect_identical(item(rv$p, "plan_labels")$variable$SEX, "Sex")
    expect_identical(item(rv$p, "plan_labels")$variable$AGE, "Age (years)")
    others <- function(x) Filter(function(it) !identical(it$fn, "plan_labels"), content(x))
    expect_identical(others(rv$p), others(p0))
    # a statistic's decimals changed: in the rows' templates; each row's
    # condition and significant digits, the categorical format, the
    # missing text stay
    v <- list()
    v[[paste0("b", bform$n, "_dg_mean")]] <- bform$st$digits[["mean"]] + 1
    do.call(session$setInputs, v)
    session$elapse(1000)
    pc <- item(rv$p, "plan_cells")
    pc0 <- item(p0, "plan_cells")
    expect_identical(pc$continuous$args[["Mean (SD)"]], "{mean:.3f} [{sd:.3f}]")
    expect_identical(pc$continuous$args$Median, pc0$continuous$args$Median)
    expect_match(as.character(unclass(pc$continuous$args$Median[[1L]])), "!is.na(median)", fixed = TRUE)
    expect_identical(pc$categorical, pc0$categorical)
    # (the missing text as the program has it: the report's own "-" is the
    # study's copy of its series' (style_table's plan_cells), so the
    # report's own layer, which holds what differs, may leave it out)
    eff <- function(x) .builder_args(builder_items(x, "T-DM"), "plan_cells")$na
    expect_identical(eff(rv$p), "-")
    expect_identical(eff(rv$p), eff(p0))
    expect_identical(item(rv$p, "table_plan"), item(p0, "table_plan"))
    edited <- rv$p
    session$setInputs(save = 1)
    saved <- open_study("B1")$planner
    expect_identical(.spec_output(saved, "T-DM")$content, content(edited))
  })
})

test_that("step 2, the listing form: what it cannot show stays as written", {
  local_home()
  p <- add_output(new_planner(), "L1", type = "listing")
  # a dataset the catalog does not have; columns the form has no field for
  p <- set_lf_rows(p, "listings", "L1", data.frame(
    type = "multiline", dataset = "ADXX", where = "AESEV == \"SEVERE\"",
    sort = "USUBJID | -ASTDT", max_rows = "22", blank_row = "TRUE",
    wrap = "TRUE"))
  p <- set_lf_rows(p, "listing_cols", "L1", data.frame(
    vars = "USUBJID | AGE", label = "Subject\nAge", width = "12",
    collapse_repeats = "TRUE"))
  new_study("S1", planner = p)
  shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    env <- session$userData$lf_env
    p0 <- rv$p
    session$setInputs(target = "L1", nav = "make", step = "content",
                      content_nav = "content", lf_right = "result")
    expect_match(output$lf_data_form$html, "ADXX", fixed = TRUE)
    # the dataset and the condition are the data step's; the rest
    # (type, rows per page, order) the Content step's: each drawn once
    expect_match(output$lf_data_form$html, "Condition (R)", fixed = TRUE)
    expect_false(grepl("_dataset", output$lf_form$html, fixed = TRUE))
    expect_false(grepl("_where", output$lf_form$html, fixed = TRUE))
    expect_match(output$lf_form$html, "_max_rows", fixed = TRUE)
    id <- function(x) paste0("lf", env$n, "_", x)
    # shown: every field as drawn
    v <- list()
    v[[id("type")]] <- "multiline"
    v[[id("dataset")]] <- "ADXX"
    v[[id("where")]] <- "AESEV == \"SEVERE\""
    v[[id("sort")]] <- "USUBJID | -ASTDT"
    v[[id("max_rows")]] <- 22
    do.call(session$setInputs, v)
    session$elapse(1000)
    expect_identical(rv$p$lf, p0$lf)
    # one field changed: that field, nothing else
    v <- list()
    v[[id("max_rows")]] <- 30
    do.call(session$setInputs, v)
    session$elapse(1000)
    want <- p0$lf
    want$listings$max_rows[want$listings$output_id == "L1"] <- "30"
    expect_identical(rv$p$lf, want)
    edited <- rv$p
    session$setInputs(save = 1)
    expect_identical(open_study("S1")$planner$lf, edited$lf)
  })
})

test_that("a form keeps the spaces typed: quoted in the sheet, shown without", {
  expect_identical(.text_to_cell("  Total"), "\"  Total\"")
  expect_identical(.text_to_cell("Total "), "\"Total \"")
  expect_identical(.text_to_cell("Total"), "Total")
  expect_identical(.text_to_cell(" "), "\" \"")
  expect_identical(.text_to_cell("\"  Total\""), "\"  Total\"")
  expect_identical(.text_from_cell(c("\"  Total\"", "Total", NA)),
                   c("  Total", "Total", NA))
  l <- list(list(line = 1L, cells = list(
    .header_cell("row_label", "  Characteristic"), .header_cell(".values", "  {col}", "each"))))
  rows <- header_write(l)
  expect_identical(rows$text, c("\"  Characteristic\"", "\"  {col}\""))
  back <- header_read(rows)
  expect_identical(vapply(back[[1L]]$cells, `[[`, "", "text"), c("  Characteristic", "  {col}"))
})

test_that("the builder's header form: spaces typed are saved, quoted, and reach the program", {
  skip_on_cran()
  local_home()
  p <- with_sample_tokens(add_output(new_planner(), "T-DM", type = "table"))
  p <- .spec_set_item(p, "T-DM", "plan_col_header", list(header = list(
    list(line = "1", cols = "row_label", text = "Characteristic"),
    list(line = "1", cols = ".values", span = "each", text = "{col}"))))
  builder_study("T-DM", p)
  shiny::testServer(server_for("B1"), {
    rv <- session$userData$rv
    bform <- session$userData$bform
    session$setInputs(target = "T-DM", nav = "make", step = "content",
                      content_nav = "content", table_right = "result")
    builder_show(session, bform)
    l <- bform$hdr[[1L]]
    v <- list()
    for (k in 1:2) {
      id <- function(part) paste0("b", bform$n, "_h", l$cells[[k]]$uid, "_", part)
      v[[id("text")]] <- c("Characteristic", "  {col}")[k]
      v[[id("align")]] <- ""
      v[[id("bold")]] <- FALSE
      v[[id("ul")]] <- FALSE
    }
    do.call(session$setInputs, v)
    session$elapse(1000)
    # (the report's plan_col_header(), #417: the text as typed)
    hdr <- function(x) .builder_args(builder_items(x, "T-DM"), "plan_col_header")$header
    texts <- function(h) vapply(h, function(r) r$text %||% NA_character_, "")
    expect_identical(texts(hdr(rv$p))[2L], "  {col}")
    session$setInputs(save = 1)
    q <- open_study("B1")$planner
    expect_identical(texts(hdr(q))[2L], "  {col}")
    expect_true(any(grepl("  {col}", program_code(q, "T-DM"), fixed = TRUE)))
    # the form shows it without the quotes
    expect_identical(header_read(.header_df(hdr(q)))[[1L]]$cells[[2L]]$text, "  {col}")
  })
})

test_that("a quoted title keeps its spaces through the save and the program", {
  local_home()
  p <- with_sample_tokens(add_output(new_planner(), "T1", type = "table"))
  p <- set_sheet_rows(p, "titles", "T1", data.frame(line = "1", left = "Table 1"))
  new_study("S1", planner = rows_planner(p))
  shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    session$setInputs(target = "T1", nav = "make", step = "page")
    title <- function(x) set_sheet_rows(rv$p, "titles", "T1", data.frame(line = "1", left = x))
    rv$p <- title("\"  Indented title\"")
    session$setInputs(save = 1)
    q <- open_study("S1")$planner
    expect_identical(sheet_rows(q, "titles", "T1")$left, "\"  Indented title\"")
    code <- program_code(q, "T1")
    expect_true(any(grepl("\"  Indented title\"", code, fixed = TRUE) &
                      grepl("rtf_titles", code, fixed = TRUE)))
    # without quotes the spaces are a pasted cell's: not kept
    rv$p <- title("  plain  ")
    expect_identical(sheet_rows(rv$p, "titles", "T1")$left, "plain")
  })
})

# What no card offers as a field stays in the report's file through an edit
# beside it and a save
test_that("a row label as a text template and a plan step written twice and a note stay through an edit of a card and a save", {
  skip_on_cran()
  local_home()
  suppressMessages(.create_sample01(run = FALSE))
  s <- suppressMessages(open_study("SAMPLE-01"))
  it <- tflspec::tfl_item
  id <- "T-14-1-1"
  look <- function(col) list(where = tflspec::tfl_r("n > 0"), columns = col, bold = TRUE)
  f <- file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
  o <- tflspec::tfl_read_output(f)
  o$note <- "To be checked with the statistician"
  o$content <- list(
    it("table_plan", list(cols = "TRT01A", rows = list(group = "variable"), label = list(label = "{variable_level} *"))),
    it("plan_cell_style", look("label")), it("plan_cell_style", look(".values")),
    it("plan_columns", list(sep = "____")))
  tflspec::tfl_write_output(o, f)
  before <- readLines(f)
  s <- suppressMessages(open_study("SAMPLE-01"))
  s$planner <- .spec_set_item(s$planner, id, "plan_columns", list(sep = "--"))
  suppressMessages(save_study(s))
  after <- readLines(f)
  expect_identical(after, sub("____", "--", before, fixed = TRUE))
  expect_length(grep("To be checked with the statistician", after, fixed = TRUE), 1L)
  expect_length(grep("plan_cell_style:", after), 2L)
  expect_length(grep("{variable_level} *", after, fixed = TRUE), 1L)
})
