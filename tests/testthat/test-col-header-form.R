test_that("the presets read into the form's lines and back unchanged", {
  hp <- header_presets()
  for (nm in names(hp)) {
    d <- hp[[nm]]
    l <- header_read(d, "TRT01A")
    expect_false(is.null(l), label = nm)
    expect_true(.same_header(d, header_write(l)), label = nm)
  }
  l <- header_read(hp[["Arm / (N=n)"]], "TRT01A")
  expect_identical(l[[2]]$cells[[1]]$at, "row_label")
  expect_identical(l[[2]]$cells[[1]]$text, "Characteristic")
  expect_identical(header_mode(l[[2]], header_columns(list(TRT01A = "A"))), "each")
  expect_identical(l[[2]]$cells[[2]]$text, "(N={n})")
})

test_that("a spanner over a key, merged row-header columns, a line with no value cell", {
  d <- data.frame(line = c("1", "1", "2", "2"),
                  cols = c("a | b", ".values", "a", "b"),
                  span = c(NA, "TRT01A", NA, NA),
                  text = c("Parameter", "{col1}", "Name", "Unit"),
                  bold = c(NA, "TRUE", NA, NA),
                  border_bottom = c(NA, "single", NA, NA))
  l <- header_read(d, c("TRT01A", "SEX"))
  expect_identical(l[[1]]$cells[[1]]$at, c("a", "b"))
  tab <- header_columns(list(TRT01A = "A", SEX = "F"), used = c("a", "b"))
  expect_identical(header_mode(l[[1]], tab), "key")
  expect_identical(l[[1]]$cells[[2]]$span, "TRT01A")
  expect_identical(header_mode(l[[2]], tab), "none")
  expect_true(.same_header(d, header_write(l)))
})

test_that("a header the form cannot show is left to the sheet", {
  expect_null(header_read(data.frame(line = "1", cols = "3:5", span = NA, text = "x")))
  expect_null(header_read(data.frame(line = "1", cols = "TRT01A = Placebo", span = NA,
                                     text = "x")))
  # two value cells on one line
  expect_null(header_read(data.frame(line = c("1", "1"), cols = ".values",
                                     span = c("each", NA), text = c("a", "b"))))
  expect_identical(header_read(NULL), list())
})

test_that("a token's chip says what it holds in the preview", {
  tk <- data.frame(token = c("{col}", "{n}"), resolved = c(TRUE, FALSE))
  tk$values <- list(c(A = "Placebo", B = "Drug"), NULL)
  l <- header_token_labels(c("{col}", "{n}", "{n:sum}"), tk)
  expect_identical(unname(l), c("{col}", "{n}", "{n:sum}"))
  expect_identical(names(l), c("{col} = Placebo / Drug", "{n}", "{n:sum}"))
  expect_identical(names(header_token_labels("{col}")), "{col}")
})

test_that("the tokens are the table's", {
  expect_identical(header_token_choices("TRT01A"), c("{col}", "{n}", "{n:sum}"))
  expect_true(all(c("{col1}", "{col2}", "{n2}") %in%
                    header_token_choices(c("TRT01A", "SEX"))))
  expect_true("{N}" %in% header_token_choices("TRT01A", "n = page | N = table"))
  expect_identical(header_token_choices("TRT01A", NULL), c("{col}", "{n}", "{n:sum}"))
  expect_true(header_uses_n(list(list(cells = list(.header_cell(".values", "(N={n})"))))))
  expect_false(header_uses_n(list(list(cells = list(.header_cell(".values", "{col}"))))))
})

test_that("the builder's header form writes the report's col_header", {
  skip_on_cran()
  local_home()
  # the company defaults; the row-header column the preview's header needs
  # (row_label) the report's own stub: the preview is made from the
  # report's rows, and the study's look -- its copy of its series, whose
  # style_table has the stub -- is no study row since tflspec#1078
  p <- add_standard_defaults(add_output(new_planner(), "T-DM", type = "table"), "H1")
  p <- set_sheet_rows(p, "layout", "T-DM", data.frame(stub_name = "row_label", stub_before = "TRUE"))
  s <- new_study("H1", planner = rows_planner(p))
  ard <- cards::ard_stack(cards::ADSL, .by = TRT01A,
                          cards::ard_continuous(variables = AGE))
  data <- rtfreporter::normalize_ard(ard)
  m <- ard_meta(ard, data)
  f <- .meta_file(s, "T-DM")
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  saveRDS(m, f)
  saveRDS(data, sub("[.]rds$", "_data.rds", f))
  shiny::testServer(server_for("H1"), {
    rv <- session$userData$rv
    bform <- session$userData$bform
    session$setInputs(target = "T-DM", nav = "make", step = "content", content_nav = "content",
                      table_nav = "builder")
    b <- function(x) paste0("b", bform$n, "_", x)
    v <- list()
    v[[b("key")]] <- "TRT01A"
    v[[b("vars")]] <- "AGE"
    v[[b("arms_TRT01A")]] <- m$keys$TRT01A
    v[[b("stats")]] <- c("n", "mean_sd")
    v[[b("dec")]] <- 0
    v[[b("cat")]] <- "npct"
    v[[b("pct")]] <- 1
    v[[b("lab1")]] <- ""
    do.call(session$setInputs, v)
    # a preset into the lines, then the lines into col_header
    v2 <- list(); v2[[b("hdr_preset")]] <- "Arm / (N=n)"
    do.call(session$setInputs, v2)
    # a preset replaces the lines only when confirmed
    v2 <- list(); v2[[b("hdr_preset_ok")]] <- 1
    do.call(session$setInputs, v2)
    session$elapse(1000)
    # the header as the report has it: its own rows, else the study's (a
    # study's rows of a view built before tflspec#1078)
    eff <- function() {
      own <- sheet_rows(rv$p, "col_header", "T-DM")
      if (nrow(own)) own else inherited_rows(rv$p, "col_header", "T-DM")
    }
    # (the report's own header is already this preset's lines: style_table's
    # "Characteristic / (N={n})" since tflspec#1117, canon 12-06 the old
    # look; so no rows of its own are written, and the form shows the lines)
    expect_identical(nrow(eff()), 0L)
    h <- output[[b("hdr_ui")]]$html
    expect_match(h, "Line 2", fixed = TRUE)
    tk <- output[[b("hdr_tok")]]$html
    expect_match(tk, "{n:sum}", fixed = TRUE)
    # the preview's values beside the tokens
    expect_match(tk, "{col} = ", fixed = TRUE)
    # {n} is used: what it counts is asked, in a box of its own
    expect_match(h, "What the header's {n} counts", fixed = TRUE)
    expect_match(h, "rp-hdr-box", fixed = TRUE)
    # (a cell's number: the line's cell over the value columns is its last)
    cell_no <- function(i, k = length(bform$hdr[[i]]$cells)) bform$hdr[[i]]$cells[[k]]$uid
    # a line's tools come before its fields (its number on top of it)
    at_tools <- regexpr("Line 1", h, fixed = TRUE)
    at_field <- regexpr(paste0(b(paste0("h", cell_no(1, 1))), "_"), h, fixed = TRUE)
    expect_true(at_tools > 0 && at_field > 0 && at_tools < at_field)
    # the head: one button to load a standard header, no select
    expect_match(h, b("hdr_load"), fixed = TRUE)
    expect_false(grepl("From a preset", h, fixed = TRUE))
    # the insert chips in their box
    expect_match(tk, "rp-hdr-box", fixed = TRUE)
    # {n}: the ARD states one population here, chosen, with its values
    nh <- output[[b("hdr_n_ui")]]$html
    expect_match(nh, "Subjects, by TRT01A: ", fixed = TRUE)
    expect_match(nh, "checked", fixed = TRUE)
    # every field as the browser has it, by each line's own number
    fields <- function() {
      v <- list()
      for (l in bform$hdr) for (cell in l$cells) {
        id <- function(part) paste0(b(paste0("h", cell$uid)), "_", part)
        v[[id("text")]] <- if (is.na(cell$text)) "" else cell$text
        v[[id("align")]] <- if (is.na(cell$align)) "" else cell$align
        v[[id("bold")]] <- isTRUE(as.logical(cell$bold))
        v[[id("ul")]] <- !is.na(cell$border_bottom)
      }
      do.call(session$setInputs, v)
    }
    fields()
    u2 <- cell_no(2)
    # a line's text changed
    v3 <- list(); v3[[paste0(b(paste0("h", u2)), "_text")]] <- "N={n}"
    do.call(session$setInputs, v3)
    session$elapse(1000)
    ch <- eff()
    expect_identical(ch$text[ch$line == "2" & ch$cols == ".values"], "N={n}")
    # a line added above: the others keep what they say
    v4 <- list(); v4[[b("hdr_add")]] <- 1
    do.call(session$setInputs, v4)
    fields()
    session$elapse(1000)
    ch <- eff()
    expect_identical(ch$text[ch$cols == ".values"], c(NA, "{col}", "N={n}"))
    # the new line moved down: still its own text, the others theirs
    nu <- cell_no(1)
    v5 <- list(); v5[[paste0(b(paste0("h", nu)), "_text")]] <- "Treatment"
    do.call(session$setInputs, v5)
    v6 <- list(); v6[[b("hdr_act")]] <- list(i = 1L, act = "down", t = 1)
    do.call(session$setInputs, v6)
    fields()
    session$elapse(1000)
    ch <- eff()
    expect_identical(ch$text[ch$cols == ".values"], c("{col}", "Treatment", "N={n}"))
    # a line removed
    v7 <- list(); v7[[b("hdr_act")]] <- list(i = 2L, act = "del", t = 2)
    do.call(session$setInputs, v7)
    fields()
    session$elapse(1000)
    ch <- eff()
    expect_identical(ch$text[ch$cols == ".values"], c("{col}", "N={n}"))
    # bold and underline ticked on line 1 (its value cells): in the sheet,
    # the preview, the RTF
    u1 <- cell_no(1)
    v8 <- list()
    v8[[paste0(b(paste0("h", u1)), "_bold")]] <- TRUE
    v8[[paste0(b(paste0("h", u1)), "_ul")]] <- TRUE
    do.call(session$setInputs, v8)
    session$elapse(1000)
    ch <- eff()
    expect_identical(ch$bold[ch$line == "1" & ch$cols == ".values"], "TRUE")
    expect_identical(ch$border_bottom[ch$line == "1" & ch$cols == ".values"], "single")
    expect_true(all(is.na(ch$bold[ch$line == "2"])))
    pages <- preview_pages(rv$p, "T-DM", data)
    hd <- pages[[1]]$col_header[[1]]
    val <- hd[vapply(hd, function(x) as.integer(x$from) > 1L, NA)]
    expect_true(all(vapply(val, function(x) isTRUE(x$bold), NA)))
    pv <- as.character(preview_html(pages))
    th <- regmatches(pv, gregexpr("<th[^>]*>[^<]*", pv))[[1L]]
    lab <- val[[1L]]$label
    one <- th[grepl(sub("\n.*$", "", lab), th, fixed = TRUE)][1L]
    expect_match(one, "font-weight: bold;", fixed = TRUE)
    expect_match(one, "border-bottom: 1px solid", fixed = TRUE)
    expect_false(any(grepl("font-weight: bold", th[grepl("N=", th, fixed = TRUE)], fixed = TRUE)))
    f <- tempfile(fileext = ".rtf")
    rtfreporter::generate_rtfreport(
      rtfreporter::rtf_tables(rtfreporter::rtf_document(), pages), f)
    rtf <- paste(readLines(f, warn = FALSE), collapse = "\n")
    expect_match(rtf, paste0("\\b ", sub("\n.*$", "", lab)), fixed = TRUE)
    expect_match(rtf, "\\clbrdrb", fixed = TRUE)
    # lines of value cells only (no row-header cell), as a report's own
    # header may write them: each line in the grid, no error
    own <- list(list(line = "1", cols = ".values", span = "each", text = "{col}"),
                list(line = "2", cols = "row_label", text = "Characteristic"),
                list(line = "2", cols = ".values", span = "each", text = "(N={n})"),
                list(line = "3", cols = ".values", text = "Subjects"))
    lines <- header_read(.header_df(own), "TRT01A")
    bform$hdr <- lapply(seq_along(lines), function(i) c(lines[[i]], uid = 900L + i))
    # (a line moved: the form is drawn again)
    v9 <- list(); v9[[b("hdr_act")]] <- list(i = 1L, act = "down", t = 9)
    do.call(session$setInputs, v9)
    h <- output[[b("hdr_ui")]]$html
    expect_match(h, "Line 3", fixed = TRUE)
    expect_match(h, "Subjects", fixed = TRUE)
    # the row-label cell joined with the values, in bold: written as one cell
    hdr_do <- function(a) {
      v <- list(); v[[b("hdr_act")]] <- c(a, t = stats::runif(1))
      do.call(session$setInputs, v)
    }
    k <- which(vapply(bform$hdr, function(l) length(l$cells), 1L) == 2L)
    hdr_do(list(i = k, act = "join", j = 1L))
    v <- list(); v[[paste0(b(paste0("h", cell_no(k))), "_bold")]] <- TRUE
    do.call(session$setInputs, v)
    session$elapse(1000)
    ch <- eff()
    expect_identical(ch$cols[ch$line == k], "row_label | .values")
    expect_identical(ch$bold[ch$line == k], "TRUE")
  })
})

hdr_arms <- c("Placebo", "Low", "High")

test_that("every column alike: read and written back with its style, joined and split over the boundary", {
  d <- data.frame(line = c("1", "1", "1", "2", "2"),
                  cols = c("soc | pt", "TRT01A = Placebo", "TRT01A = Low | TRT01A = High",
                           "soc", "pt | .values"),
                  span = NA, text = c("SOC / PT", "Control", "Drug", NA, "Number (%)"),
                  align = c("center", NA, "right", NA, NA), bold = c("TRUE", NA, NA, NA, NA),
                  border_top = NA, border_bottom = c("single", NA, NA, NA, NA))
  l <- header_read(d, "TRT01A")
  expect_true(.same_header(d, header_write(l)))
  stub <- c("soc", "pt")
  tab <- header_columns(list(TRT01A = hdr_arms), c(stub, hdr_arms, "Difference (95% CI)"))
  span <- function(line) t(vapply(header_layout(line, tab), function(x) c(x$from, x$to), c(1L, 1L)))
  expect_identical(span(l[[1]]), rbind(c(1L, 2L), c(3L, 3L), c(4L, 5L), c(6L, 6L)))
  expect_identical(span(l[[2]]), rbind(c(1L, 1L), c(2L, 5L), c(6L, 6L)))
  # split: a cell a column again, the text in the first, each with the style
  one <- header_split(l[[1]], 1L, tab)
  expect_identical(vapply(one$cells, function(x) x$at[1L], "")[1:2], stub)
  expect_identical(vapply(one$cells[1:2], `[[`, "", "bold"), c("TRUE", "TRUE"))
  # joined again; then the last row-label cell with the first value
  expect_identical(header_join(one, 1L, tab)$cells[[1]]$at, stub)
  over <- header_join(one, 2L, tab)
  expect_identical(over$cells[[2]]$at, c("pt", "TRT01A = Placebo"))
  expect_identical(over$cells[[2]]$text, "Control")
  # with a field over all the value columns: one cell over them all
  each <- header_read(data.frame(line = "1", cols = c("soc", "pt", ".values"),
                                 span = c(NA, NA, "each"), text = c(NA, NA, "{col}")), "TRT01A")[[1]]
  all <- header_join(each, 2L, tab)
  expect_identical(all$cells[[2]]$at, c("pt", ".values"))
  expect_identical(header_mode(all, tab), "all")
})

test_that("joined cells split into what they were; one that came joined, with the automatic texts", {
  d <- data.frame(line = "1", cols = c("visit", "TRT01A = Placebo", "TRT01A = Low", "TRT01A = High"), span = NA,
                  text = c("Visit", "Control", "Drug\n5 mg", "Drug\n10 mg"), align = c(NA, NA, "right", NA))
  tab <- header_columns(list(TRT01A = hdr_arms), c("visit", hdr_arms))
  l <- header_read(d, "TRT01A")
  n <- 0L
  num <- function() n <<- n + 1L
  do <- function(l, act, j, ...) header_act(l, list(i = 1L, act = act, j = j), tab, num, ...)
  # two, then three: the texts left out are said, and all come back
  r <- do(l, "join", 2L)
  expect_identical(r$left, "Drug\n5 mg")
  expect_match(header_left_say(r$left, identity), "Drug 5 mg", fixed = TRUE)
  expect_true(.same_header(d, header_write(do(r$lines, "split", 2L)$lines)))
  r <- do(r$lines, "join", 2L)
  expect_identical(r$lines[[1]]$cells[[2]]$at, paste("TRT01A =", hdr_arms))
  expect_true(.same_header(d, header_write(do(r$lines, "split", 2L)$lines)))
  # a text typed into the joined cell stays, in the first
  r$lines[[1]]$cells[[2]]$text <- "Treatment"
  back <- header_write(do(r$lines, "split", 2L)$lines)
  expect_identical(back$text, c("Visit", "Treatment", "Drug\n5 mg", "Drug\n10 mg"))
  # nothing of it is written
  saved <- header_write(do(l, "join", 2L)$lines)
  expect_setequal(setdiff(names(saved), names(header_write(l))), character())
  # opened again, no more is known: the automatic header's text, or none
  again <- header_read(saved, "TRT01A")
  expect_identical(header_write(do(again, "split", 2L, l)$lines)$text, d$text)
  expect_identical(do(again, "split", 2L)$lines[[1]]$cells[[3]]$text, NA_character_)
})

test_that("a joined cell over an inner variable's values, opened again, splits into one on each", {
  keys <- list(TRT01A = hdr_arms, variable = c("AVAL", "CHG"))
  tab <- header_columns(keys, c("visit", paste(rep(hdr_arms, each = 2L), c("AVAL", "CHG"), sep = "____")))
  d <- data.frame(line = c("1", "1", "2", "2", "2"),
                  cols = c("visit", ".values", "visit", "variable = AVAL", "variable = CHG"),
                  span = c(NA, "TRT01A", NA, "each", "each"), text = c(NA, "{col1}", "Visit", "Value", "Change"))
  l <- header_read(d, names(keys))
  n <- 0L
  num <- function() n <<- n + 1L
  do <- function(l, act, ...) header_act(l, list(i = 2L, act = act, j = 2L), tab, num, ...)$lines
  again <- header_read(header_write(do(l, "join")), names(keys))
  expect_length(again[[2L]]$cells, 2L)
  expect_true(.same_header(d, header_write(do(again, "split", l))))
  # (no automatic header known: the cells stand, the second with no text)
  expect_identical(header_write(do(again, "split"))$text, c(NA, "{col1}", "Visit", "Value", NA))
})

test_that("two column variables: a line's cells at its variable's depth; no cell over columns apart", {
  keys <- list(TRT = c("X", "C", "Total"), SEX = c("F", "M", "Total"))
  tab <- header_columns(keys, c("row_label", "X____F", "X____M", "C____F", "C____M", "Total____Total"))
  expect_identical(tab$name, c("row_label", "X____F", "X____M", "C____F", "C____M", "Total____Total"))
  d <- data.frame(line = c("1", "1", "2", "2"), cols = c("row_label", ".values"),
                  span = c(NA, "TRT", NA, "SEX"), text = c(NA, "{col1}", "Characteristic", "{col2}"))
  l <- header_read(d, names(keys))
  expect_true(.same_header(d, header_write(l)))
  up <- header_set_mode(l[[1]], "cells", NA, tab)
  expect_identical(vapply(up$cells, `[[`, "", "at"), c("row_label", "TRT = X", "TRT = C", "TRT = Total"))
  low <- header_set_mode(l[[2]], "cells", NA, tab)
  expect_identical(vapply(low$cells, `[[`, "", "at"), tab$name)
  expect_identical(header_set_mode(low, "key", "SEX", tab)$cells, l[[2]]$cells)
  inner <- function(v) header_read(data.frame(line = "1", cols = paste("SEX =", v), span = NA, text = "x"),
                                   names(keys))[[1]]
  expect_null(header_layout(inner("F"), tab))
  expect_length(header_layout(inner("Total"), tab), 4L)
})

test_that("what {n} counts: the ARD's populations, each with its values", {
  # no ARD yet: the three in words
  ch <- col_header_values_choices(NULL, "TRT01A")
  expect_identical(unname(ch$choices), c("", "table", "n = page | N = table"))
  expect_identical(ch$selected, "")
  expect_match(ch$note, "not known yet")
  expect_identical(col_header_values_choices(NULL, "TRT01A", "page")$choices[[1L]], "page")
  # one population: it alone, chosen, col_header_values as it is
  one <- data.frame(scope = "all", page = NA, column = c("A", "B", NA),
                    value = c(86, 84, 170), stringsAsFactors = FALSE)
  attr(one, "differ") <- FALSE
  ch <- col_header_values_choices(one, "TRT01A")
  expect_identical(names(ch$choices), "Subjects, by TRT01A: 86 / 84")
  expect_identical(unname(ch$choices), "")
  expect_identical(col_header_values_choices(one, "TRT01A", "table")$selected, "table")
  # only the total stated: it
  tot <- one[3L, ]
  attr(tot, "differ") <- FALSE
  expect_match(names(col_header_values_choices(tot, "TRT01A")$choices), ": 170$")
  # a joined key's columns are not shown: the first key's
  two <- data.frame(scope = "all", page = NA,
                    column = c("A", "A____F", "A____M", "B"),
                    value = c(86, 40, 46, 84), stringsAsFactors = FALSE)
  attr(two, "differ") <- FALSE
  expect_match(names(col_header_values_choices(two, c("TRT01A", "SEX"))$choices),
               "by TRT01A \u00d7 SEX: 86 / 84$")
  # two populations that differ: each, both, nothing chosen and a warning
  pg <- data.frame(scope = c("page", "page", "page", "page", "table", "table"),
                   page = c("ALT", "ALT", "HGB", "HGB", NA, NA),
                   column = c("A", "B", "A", "B", "A", "B"),
                   value = c(22, 24, 20, 21, 25, 26), stringsAsFactors = FALSE)
  attr(pg, "differ") <- TRUE
  attr(pg, "page_col") <- "PARAMCD"
  ch <- col_header_values_choices(pg, "TRT01A")
  expect_identical(unname(ch$choices), c("page", "table", "n = page | N = table"))
  expect_identical(names(ch$choices)[1:2], c(
    "Subjects on each page (per PARAMCD, by TRT01A): 22 / 24 (the first page, ALT)",
    "Analysis set (by TRT01A, the same on every page): 25 / 26"))
  expect_null(ch$selected)
  expect_match(ch$warn, "different numbers")
  ch <- col_header_values_choices(pg, "TRT01A", "table")
  expect_identical(ch$selected, "table")
  expect_null(ch$warn)
  # the same numbers: one choice
  attr(pg, "differ") <- FALSE
  ch <- col_header_values_choices(pg, "TRT01A")
  expect_length(ch$choices, 1L)
  expect_match(names(ch$choices), "the same numbers", fixed = TRUE)
  # in Japanese
  ja <- function(x) tr(x, lang = "ja")
  expect_match(names(col_header_values_choices(one, "TRT01A", tr = ja)$choices), "\u88ab\u9a13\u8005\u6570")
})

test_that("what {n} counts, read from a page-split ARD as rtfreporter prints it", {
  set.seed(1)
  lb <- expand.grid(USUBJID = cards::ADSL$USUBJID, PARAM = c("ALT", "HGB"),
                    stringsAsFactors = FALSE)
  lb$BASEGR <- sample(c("G0", "G1"), nrow(lb), TRUE)
  lb$WORSTGR <- sample(c("G0", "G1", "G2"), nrow(lb), TRUE)
  lb <- lb[!(lb$PARAM == "HGB" & seq_len(nrow(lb)) %% 10 == 0), ]
  d <- rtfreporter::normalize_ard(cards::bind_ard(
    cards::ard_categorical(lb, by = c(PARAM, BASEGR), variables = WORSTGR),
    cards::ard_categorical(lb, by = PARAM, variables = BASEGR),
    cards::ard_total_n(cards::ADSL)), drop_contexts = "attributes")
  plan <- rtfreporter::table_plan(d, cols = "BASEGR", rows = c(PARAM = "PARAM"),
                                  label = c(label = ".label")) |>
    rtfreporter::plan_cells("{n}") |>
    rtfreporter::plan_paginate_group(keep = FALSE)
  ch <- col_header_values_choices(rtfreporter::plan_n_candidates(plan), "BASEGR")
  expect_identical(unname(ch$choices), c("page", "table", "n = page | N = table"))
  expect_match(names(ch$choices)[1L], "per PARAM, by BASEGR", fixed = TRUE)
  expect_match(names(ch$choices)[1L], "(the first page, ALT)", fixed = TRUE)
  expect_match(ch$warn, "different numbers")
})

test_that("a preset's lines in short, for the list it is chosen from", {
  pr <- header_presets()
  smp <- vapply(pr, header_preset_sample, "")
  expect_true(all(nzchar(smp)))
  expect_false(any(grepl("\n", smp, fixed = TRUE)))
  expect_match(smp[["Arm / (N=n)"]], "{n}", fixed = TRUE)
  expect_identical(header_preset_sample(NULL), "")
})

test_that("a preset with the report's own header lines writes no change", {
  # (style_table's header since tflspec#1117 is the "Arm / (N=n)" lines)
  hp <- header_presets()
  rows <- hp[["Arm / (N=n)"]]
  rows$output_id <- NULL
  its <- list(list(fn = "plan_col_header", args = list(header = .header_list(rows))))
  expect_null(.builder_header_write(its, list(header = "Arm / (N=n)")))
  w <- .builder_header_write(its, list(header = "Arm (N=n) n (%), SOC / PT"))
  expect_identical(w$fn, "plan_col_header")
  expect_false(.same_header(.header_df(w$args$header), rows))
})

test_that("a header with a blank over one column is read and written as it was", {
  cells <- list(list(line = "1", cols = "row_label", text = "Characteristic"),
                list(line = "1", cols = ".values", span = "SEX", text = "{col2} (N={n})"),
                list(line = "1", cols = "SEX = Total", text = " "))
  keys <- c("TRT01A", "SEX")
  expect_identical(.header_list(header_write(header_read(.header_df(cells), keys))), cells)
  # the blank cell has the column of its own, the others stay the line's
  tab <- header_columns(list(TRT01A = c("X", "Y", "Total"), SEX = c("F", "M", "Total")),
                        c("row_label", "X____F", "X____M", "Y____F", "Y____M", "Total____Total"))
  lay <- header_layout(header_read(.header_df(cells), keys)[[1L]], tab)
  expect_identical(vapply(lay, function(x) c(x$k, x$from, x$to), integer(3)),
                   cbind(1:3 * c(1L, 0L, 0L) + c(0L, 1L, 1L), c(2L, 2L, 5L), c(3L, 6L, 6L)))
  # the line each variable has alone may not go
  expect_identical(header_line_needs(2L, data.frame(line = c(1, 2), variable = keys)), keys)
  expect_identical(header_line_needs(3L, data.frame(line = c(1, 2, 3), variable = c("SEX", "SEX", NA))),
                   c(NA_character_, NA_character_, NA_character_))
})

test_that("a cell of a value the known columns have not is kept, one by a column's whole name is not", {
  keys <- c("TRT01A", "SEX")
  cells <- list(list(line = "1", cols = ".values", span = "SEX", text = "{col2}"),
                list(line = "1", cols = "SEX = Total", text = " "),
                list(line = "1", cols = "Z____F", text = "gone"))
  tab <- header_columns(list(TRT01A = c("X", "Y"), SEX = c("F", "M")))
  n <- 0L
  l <- header_number(header_read(.header_df(cells), keys), tab, function() n <<- n + 1L)
  expect_identical(.header_list(header_write(l)), cells[1:2])
})

test_that("a line is named by its variable, and an edit that loses it is known", {
  keys <- c("TRT01A", "SEX")
  l <- header_read(.header_df(list(
    list(line = "1", cols = ".values", span = "TRT01A", text = "{col1}"),
    list(line = "2", cols = "row_label", text = "Characteristic"),
    list(line = "2", cols = ".values", span = "each", text = "{col}"),
    list(line = "3", cols = ".values", span = "each", text = "(N={n})"))), keys)
  expect_identical(header_line_needs(3L, header_names(l, keys)), c("TRT01A", "SEX", NA))
  expect_identical(header_lost(l, l[-3L], keys), character())
  expect_identical(header_lost(l, l[-1L], keys), "TRT01A")
})

test_that("a text typed over does not take a column variable's line away, and an old field says nothing back", {
  keys <- "TRT01A"
  tab <- header_columns(list(TRT01A = c("Drug X", "Placebo")))
  n <- 0L
  num <- function() n <<- n + 1L
  l <- header_number(header_read(.header_df(list(
    list(line = "1", cols = ".values", span = "each", text = "{col}", bold = "false"),
    list(line = "2", cols = "row_label", text = "Item"))), keys), tab, num)
  typed <- l
  typed[[1L]]$cells[[1L]]$text <- "Drug"
  typed[[2L]]$cells[[1L]]$text <- "Variable"
  kept <- header_guard(l, typed, keys)
  expect_identical(kept[[1L]]$cells[[1L]]$text, "{col}")
  expect_identical(kept[[2L]]$cells[[1L]]$text, "Variable")
  # bold "false" is no style: read and written, the header is the same
  expect_true(is.na(header_write(l)$bold[1L]))
  # the value columns of a line made anew: its fields have new names
  x <- header_act(l, list(act = "mode", i = 2L, j = 0L, v = "none"), tab, num)
  expect_false(identical(x$lines[[2L]]$uid, l[[2L]]$uid))
  # a table no variable splits has its one block of value columns
  expect_identical(header_levels(data.frame(token = "{n}"), character()), list())
})

test_that("a text on each column of an inner variable's value (t_by_visit's header) is shown and written back", {
  keys <- c("TRT01A", "variable")
  tab <- header_columns(list(TRT01A = c("Drug X", "Placebo"), variable = c("AVAL", "CHG")))
  rows <- .header_df(list(
    list(line = "1", cols = ".values", span = "TRT01A", text = "{col1}"),
    list(line = "2", cols = "row_label", text = "Visit"),
    list(line = "2", cols = "variable = AVAL", span = "each", text = "Value"),
    list(line = "2", cols = "variable = CHG", span = "each", text = "Change from Baseline")))
  n <- 0L
  l <- header_number(header_read(rows, keys), tab, function() n <<- n + 1L)
  lay <- header_layout(l[[2L]], tab)
  expect_identical(vapply(lay, `[[`, 1L, "k"), c(1L, 2L, 3L, 2L, 3L))
  expect_identical(vapply(lay, function(x) isTRUE(x$more), NA), c(FALSE, FALSE, FALSE, TRUE, TRUE))
  # typed once, it is every group's
  f <- sprintf("h%d_text", l[[2L]]$cells[[3L]]$uid)
  now <- header_inputs(l, tab, function(x) if (identical(x, f)) "Change")
  w <- header_write(now)
  expect_identical(w$text[w$cols == "variable = CHG"], "Change")
  expect_identical(w$span[w$cols == "variable = CHG"], "each")
  expect_identical(header_line_needs(2L, header_names(now, keys)), keys)
})

test_that("a header the form draws and sends back as it is writes nothing: every template of the series that has one", {
  skip_on_cran()
  skip_if_quick()
  home <- local_home()
  dat <- e2e_study("HK-HDR", c("adsl", "adae", "adlb", "adtte", "adrs", "advs", "adex", "adtr"), home)
  s <- suppressMessages(open_study("HK-HDR", home = home))
  p <- s$planner
  cases <- template_value_cases(s$path, dat$data)
  for (cs in cases) {
    o <- tflspec::tfl_set_report_set(tflspec::tfl_output(cs$id, cs$kind, label = cs$short,
                                                         template = list(name = cs$name, args = cs$args)), "SAF")
    p <- .spec_add_output(p, o, label = cs$short, population = "SAF")
  }
  n <- 0L
  for (cs in cases) {
    its <- builder_items(p, cs$id)
    ch <- .builder_args(its, "plan_col_header")
    if (!length(ch$header) || !is.list(ch$header)) next
    d <- .header_df(ch$header)
    # (the form's lines as the page draws them; a header it cannot show is not drawn)
    lines <- header_read(d, "TRT01A")
    if (is.null(lines)) next
    rows <- header_write(lines)
    n <- n + 1L
    expect_true(.same_header(d, rows), label = cs$short)
    expect_null(.builder_header_write(its, list(header = rows)), label = cs$short)
    # a real edit of the header is written, and only the header
    rows$text[which(!is.na(rows$text))[1L]] <- "Edited"
    w <- .builder_header_write(its, list(header = rows))
    expect_identical(w$fn, "plan_col_header", label = cs$short)
    expect_identical(names(w$args), names(ch), label = cs$short)
  }
  expect_gt(n, 3L)
})

test_that("the same cells in another order of lines are the same header, a cell moved in its line is not", {
  a <- data.frame(line = c("1", "1", "2", "2", "1"), cols = c("row_label", ".values", "row_label", ".values", "risk_diff"),
                  text = c("A", "B", NA, NA, "C"), span = c(NA, "each", NA, NA, NA), stringsAsFactors = FALSE)
  b <- a[c(1, 2, 5, 3, 4), ]
  expect_true(.same_header(a, b))
  expect_false(.same_header(a, a[c(2, 1, 3, 4, 5), ]))
})
