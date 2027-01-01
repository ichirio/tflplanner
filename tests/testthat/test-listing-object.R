# A listing's settings on its report's own SPEC object (tflplanner#1513): a
# changed cell of its form or of its columns' table is one key of the file,
# and nothing else of the file changes.

lo_study <- function(env = parent.frame()) {
  local_home(env)
  suppressMessages(tflplanner::create_sample_study(run = FALSE))$planner
}
lo_text <- function(p, id) p$spec$text[[p$spec$where[[id]]]]
# the lines taken away and the lines added, cut of their blanks
lo_diff <- function(a, b) list(gone = trimws(setdiff(a, b)), new = trimws(setdiff(b, a)))

test_that("a listing's changed cell is its one line of the file; the view says it back", {
  skip_on_cran()
  p <- .tpl_to_code(lo_study(), "16.2.1")
  id <- "16.2.1"
  was <- lo_text(p, id)
  # a column's width, a heading, a repeated value
  d <- lf_rows(p, "listing_cols", id)
  d$width[2L] <- "20"
  q <- set_lf_rows(p, "listing_cols", id, d)
  expect_identical(lo_diff(was, lo_text(q, id)), list(gone = "width: 14.0", new = "width: 20"))
  expect_identical(lf_rows(q, "listing_cols", id)$width[2L], "20")
  d$collapse_repeats[1L] <- "TRUE"
  q <- set_lf_rows(q, "listing_cols", id, d)
  expect_true("collapse_repeats: yes" %in% trimws(lo_text(q, id)) || "collapse_repeats: true" %in% trimws(lo_text(q, id)))
  # the rows of a page: its card keeps its id and its place; emptied, it goes
  l <- lf_rows(p, "listings", id)
  l$max_rows <- "30"
  q <- set_lf_rows(p, "listings", id, l)
  expect_identical(lo_diff(was, lo_text(q, id)), list(gone = "max_rows: 36", new = "max_rows: 30"))
  l$max_rows <- NA
  q <- set_lf_rows(p, "listings", id, l)
  expect_false("plan_paginate_rows" %in% .content_fns(q$spec$outputs[[id]]$content))
  expect_true("plan_empty" %in% .content_fns(q$spec$outputs[[id]]$content))
  l$max_rows <- "0"
  expect_error(set_lf_rows(p, "listings", id, l), "whole number of 1 or more")
  # the same rows: nothing written
  expect_identical(set_lf_rows(p, "listings", id, lf_rows(p, "listings", id))$spec, p$spec)
})

test_that("the form shows and writes the named data the listing prints", {
  skip_on_cran()
  p <- .tpl_to_code(lo_study(), "16.2.1")
  id <- "16.2.1"
  f <- lf_rows(p, "listings", id)
  expect_identical(c(f$dataset, f$where, f$sort), c("ADSL", "DCTREAS == \"ADVERSE EVENT\"", "TRT01A | USUBJID"))
  q <- .set_listing_form(p, id, list(where = "DCTREAS == \"DEATH\"", sort = "USUBJID"))
  row <- tflspec::.listing_row(q$spec$outputs[[id]])
  expect_identical(row$id, "lst_sub")
  expect_identical(row$subjects_in, "adsl_sub")
  expect_identical(unlist(row$arrange), "USUBJID")
  expect_length(q$spec$outputs[[id]]$ard$analysis_data, 2L)
  expect_identical(lf_rows(q, "listings", id)$where, "DCTREAS == \"DEATH\"")
  # emptied: the key is gone
  q <- .set_listing_form(q, id, list(where = ""))
  expect_null(tflspec::.listing_row(q$spec$outputs[[id]])$where)
  # the file read anew says the same
  g <- tempfile(fileext = ".yml")
  writeLines(lo_text(q, id), g, useBytes = TRUE)
  expect_identical(tflspec::tfl_read_output(g), q$spec$outputs[[id]])
})

test_that("a new listing: its dataset makes its data row, in the report's set; another dataset renames it", {
  skip_on_cran()
  p <- lo_study()
  p <- add_output(p, "16.9.9", description = "A new listing", type = "listing")
  expect_error(set_lf_rows(p, "listings", "16.9.9", data.frame(where = "AESER == \"Y\"")), "choose it first")
  p <- set_lf_rows(p, "listings", "16.9.9", data.frame(type = "multiline", dataset = "ADAE", where = "AESER == \"Y\"",
                                                      sort = "USUBJID | -ASTDT", max_rows = "20", blank_row = "TRUE"))
  p <- set_lf_rows(p, "listing_cols", "16.9.9", data.frame(vars = c("USUBJID", "AEBODSYS | AEDECOD"),
                                                         label = c("Subject", "Class/Term"), width = c("12", "40")))
  o <- p$spec$outputs[["16.9.9"]]
  row <- tflspec::.listing_row(o)
  expect_identical(row[c("id", "from")], list(id = "adae_sub", from = "ADAE"))
  expect_identical(unlist(row$arrange), c("USUBJID", "-ASTDT"))
  expect_identical(.content_fns(o$content), c("plan_listing", "plan_blanks", "plan_paginate_rows"))
  l <- lf_rows(p, "listings", "16.9.9")
  expect_identical(c(l$dataset, l$where, l$sort, l$max_rows, l$blank_row),
                   c("ADAE", "AESER == \"Y\"", "USUBJID | -ASTDT", "20", "TRUE"))
  p <- .set_listing_form(p, "16.9.9", list(dataset = "ADLB"))
  o <- p$spec$outputs[["16.9.9"]]
  expect_identical(o$data$data, "adlb_sub")
  expect_identical(tflspec::.listing_row(o)$from, "ADLB")
  expect_identical(lf_rows(p, "listings", "16.9.9")$dataset, "ADLB")
  # a column put between two and one taken away: the others' own arguments stay
  d <- lf_rows(p, "listing_cols", "16.9.9")
  d <- d[c(1L, 1L, 2L), ]
  d$vars[2L] <- "SITEID"
  d$label[2L] <- "Site"
  p <- set_lf_rows(p, "listing_cols", "16.9.9", d)
  expect_identical(lf_rows(p, "listing_cols", "16.9.9")$vars, c("USUBJID", "SITEID", "AEBODSYS | AEDECOD"))
  p <- set_lf_rows(p, "listing_cols", "16.9.9", d[-1L, ])
  expect_identical(lf_rows(p, "listing_cols", "16.9.9")$label, c("Site", "Class/Term"))
})

test_that("the set chosen for a new listing stands on the data its form makes, and leaves out the others' records", {
  skip_on_cran()
  skip_if_not_installed("haven")
  home <- local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  # (a subject with adverse events, not of the safety set)
  f <- file.path(s$path, "data/adam", c("adsl.xpt", "adae.xpt"))
  adsl <- haven::read_xpt(f[1L])
  adae <- haven::read_xpt(f[2L])
  out <- adae$USUBJID[1L]
  adsl$SAFFL[adsl$USUBJID == out] <- "N"
  haven::write_xpt(adsl, f[1L])
  inside <- adae$USUBJID %in% adsl$USUBJID[adsl$SAFFL == "Y"]
  id <- "L-16-9-8"
  new <- tflspec::tfl_output(id, "listing", template = list(name = "tflspec_v1/page_standard"))
  row <- function(p) tflspec::.listing_row(p$spec$outputs[[id]])
  toc_set <- function(p) unlist(lapply(p$spec$study$toc$outputs, function(e) if (identical(e$id, id)) e$population))
  # the subjects printed, one for each record
  printed <- function(p) {
    p <- set_lf_rows(p, "listing_cols", id, data.frame(vars = "USUBJID", label = "Subject", width = "30"))
    s$planner <- p
    pages <- preview_listing(s, id)
    unlist(lapply(pages, function(g) grep("^[0-9A-Z]+-", trimws(unlist(g$data)), value = TRUE)), use.names = FALSE)
  }
  # (from a TOC; from the add dialog)
  for (p in list(.spec_add_output(s$planner, new, label = id, population = "SAF"),
                 set_report_population(.spec_add_template(s$planner, new, label = id), id, "SAF"))) {
    expect_identical(toc_set(p), "SAF")
    # (the dialog's own row, and one whose set was changed before the dataset)
    other <- setdiff(p$ard$populations$population_id, "SAF")[1L]
    q <- .set_listing_form(set_report_population(p, id, other), id, list(dataset = "ADAE"))
    expect_identical(row(q)[c("id", "from", "population")], list(id = "adae_sub", from = "ADAE", population = other))
    p <- .set_listing_form(p, id, list(dataset = "ADAE"))
    expect_length(.o_data_items(p$spec$outputs[[id]]), 1L)
    expect_identical(row(p)[c("id", "from", "population")], list(id = "adae_sub", from = "ADAE", population = "SAF"))
    got <- printed(p)
    expect_false(out %in% got)
    expect_identical(sort(got), sort(as.character(adae$USUBJID[inside])))
    # another dataset, then another set, then none: the row, the list and the TOC say the same
    q <- .set_listing_form(p, id, list(dataset = "ADLB"))
    expect_identical(row(q)[c("id", "from", "population")], list(id = "adlb_sub", from = "ADLB", population = "SAF"))
    q <- set_report_population(p, id, other)
    expect_identical(c(row(q)$population, report_population(q, id), toc_set(q)), rep(other, 3L))
    q <- set_report_population(p, id, NA)
    expect_null(c(row(q)$population, toc_set(q)))
    expect_identical(report_population(q, id), NA_character_)
  }
  expect_length(printed(q), nrow(adae))
  # none chosen before the data: none on it
  q <- set_report_population(.spec_add_output(s$planner, new, label = id, population = "SAF"), id, NA)
  q <- .set_listing_form(q, id, list(dataset = "ADAE"))
  expect_null(row(q)$population)
  # a row the user named keeps its name
  o <- p$spec$outputs[[id]]
  o <- .o_data_renamed(.o_put_data_items(o, lapply(.o_data_items(o), function(a) utils::modifyList(a, list(id = "adae")))), "adae_sub", "adae")
  q <- .set_listing_form(.spec_set_report(p, id, o), id, list(dataset = "ADLB"))
  expect_identical(row(q)[c("id", "from")], list(id = "adae", from = "ADLB"))
  # a figure and a table with a set on their TOC line alone: their programs
  # do not read it, so no screen says it
  for (k in c("figure", "table")) {
    n <- tflspec::tfl_output("X-9", k, template = list(name = "tflspec_v1/page_standard"))
    expect_identical(report_population(.spec_add_output(s$planner, n, label = "X", population = "SAF"), "X-9"), NA_character_)
  }
})

test_that("a template's listing and one of its own code are not changed through the rows", {
  skip_on_cran()
  p <- lo_study()
  expect_error(set_lf_rows(p, "listings", "16.2.7", data.frame(dataset = "ADLB")), "are the template's")
  q <- .tpl_to_code(p, "16.2.1")
  o <- q$spec$outputs[["16.2.1"]]
  o$content <- tflspec::tfl_r("content <- 1")
  q <- .spec_set_output(q, "16.2.1", o)
  expect_error(set_lf_rows(q, "listing_cols", "16.2.1", data.frame(vars = "USUBJID", label = "ID")), "its own R code")
})

test_that("a second row and a shared file are refused in words", {
  skip_on_cran()
  p <- .tpl_to_code(lo_study(), "16.2.1")
  l <- lf_rows(p, "listings", "16.2.1")
  expect_error(set_lf_rows(p, "listings", "16.2.1", rbind(l, l)), "has one row here")
  d <- l
  d$blank_row <- "USUBJID"
  expect_error(set_lf_rows(p, "listings", "16.2.1", d), "TRUE or FALSE")
  p$spec$where[["16.2.7"]] <- p$spec$where[["16.2.1"]]
  l$max_rows <- "30"
  expect_error(set_lf_rows(p, "listings", "16.2.1", l), class = "tflplanner_said")
})

test_that("a refused field of the form keeps what is typed, says why at the field, and holds up no other", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE, home = home))
  s$planner <- .tpl_to_code(s$planner, "16.2.1")
  suppressMessages(save_study(s))
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    told <- list()
    sent <- character()
    for (f in c("sendCustomMessage", "sendInputMessage")) unlockBinding(f, session)
    session$sendCustomMessage <- function(type, message) if (type == "rp-field-problem") told[[length(told) + 1L]] <<- message
    session$sendInputMessage <- function(inputId, message) sent <<- c(sent, inputId)
    session$setInputs(target = "16.2.1", nav = "make", step = "content", content_nav = "content", lf_right = "result")
    output$lf_data_form
    n <- session$userData$lf_env$n
    at <- function(k) paste0("lf", n, "_", k)
    words <- "Rows per page: a whole number of 1 or more."
    set <- function(...) {
      told <<- list()
      v <- list(...)
      names(v) <- paste0("lf", n, "_", names(v))
      do.call(session$setInputs, v)
      session$elapse(1000)
      session$flushReact()
    }
    base <- lf_rows(rv$p, "listings", "16.2.1")
    set(type = base$type, dataset = base$dataset, where = base$where, sort = base$sort, max_rows = as.numeric(base$max_rows))
    for (v in c(0, -3, 2.5)) {
      set(max_rows = v)
      expect_identical(lf_rows(rv$p, "listings", "16.2.1")$max_rows, base$max_rows)
      expect_identical(told, list(list(id = at("max_rows"), msg = words)), info = as.character(v))
    }
    # (a text the browser reads as no number is not an emptied field)
    set(max_rows = NA, max_rows__bad = TRUE)
    expect_identical(lf_rows(rv$p, "listings", "16.2.1")$max_rows, base$max_rows)
    expect_identical(told[[1L]]$msg, words)
    set(max_rows__bad = FALSE)
    expect_true(is.na(lf_rows(rv$p, "listings", "16.2.1")$max_rows))
    set(max_rows = as.numeric(base$max_rows))
    # the refused one still in the field, sent with the next: that one goes in
    set(max_rows = 0.5, where = "DCTREAS == \"DEATH\"")
    now <- lf_rows(rv$p, "listings", "16.2.1")
    expect_identical(now$where, "DCTREAS == \"DEATH\"")
    expect_identical(now$max_rows, base$max_rows)
    expect_false(any(grepl("^lf", sent)))
    # the form drawn again (another change of the study, a save): the text is
    # in its field, and said again
    rv$ver <- rv$ver + 1L
    session$flushReact()
    n <- session$userData$lf_env$n
    expect_match(as.character(output$lf_form$html), "value=\"0.5\"", fixed = TRUE)
    set(type = base$type, dataset = base$dataset, where = now$where, sort = base$sort, max_rows = 0.5)
    expect_identical(told, list(list(id = at("max_rows"), msg = words)))
    # right now: written, the message gone
    set(max_rows = 12)
    expect_identical(lf_rows(rv$p, "listings", "16.2.1")$max_rows, "12")
    expect_identical(told, list(list(id = at("max_rows"), msg = NULL)))
    # Discard: the field is the report's again
    set(max_rows = 0)
    session$setInputs(discard_ok = 1)
    session$flushReact()
    expect_match(as.character(output$lf_form$html), paste0("value=\"", base$max_rows, "\""), fixed = TRUE)
  })
})

test_that("a condition or an order refused stays in its field with the reason; the shared file's says what to do", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE, home = home))
  s$planner <- .tpl_to_code(s$planner, "16.2.1")
  suppressMessages(save_study(s))
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    told <- list()
    unlockBinding("sendCustomMessage", session)
    session$sendCustomMessage <- function(type, message) if (type == "rp-field-problem") told[[length(told) + 1L]] <<- message
    session$setInputs(target = "16.2.1", nav = "make", step = "content", content_nav = "content", lf_right = "result")
    output$lf_data_form
    n <- session$userData$lf_env$n
    set <- function(...) {
      told <<- list()
      v <- list(...)
      names(v) <- paste0("lf", n, "_", names(v))
      do.call(session$setInputs, v)
      session$elapse(1000)
      session$flushReact()
    }
    base <- lf_rows(rv$p, "listings", "16.2.1")
    set(type = base$type, dataset = base$dataset, where = base$where, sort = base$sort, max_rows = as.numeric(base$max_rows))
    rv$p$spec$where[["16.2.7"]] <- rv$p$spec$where[["16.2.1"]]
    set(where = "AGE > 1", sort = "SEX")
    expect_identical(vapply(told, `[[`, "", "id"), paste0("lf", n, c("_where", "_sort")))
    expect_match(told[[1L]]$msg, "shares its file spec/outputs/16.2.1.yml with others. Give each report a file of its own", fixed = TRUE)
    now <- lf_rows(rv$p, "listings", "16.2.1")
    expect_identical(c(now$where, now$sort), c(base$where, base$sort))
  })
})

test_that("R added to a listing's data in its form is the `then` of its row: saved, read again, in the program", {
  skip_on_cran()
  home <- local_home()
  suppressMessages(sample_study_copy(home))
  id <- "L-16-2-7"
  shiny::testServer(server_for("SAMPLE-01"), {
    rv <- session$userData$rv
    told <- list()
    unlockBinding("sendCustomMessage", session)
    session$sendCustomMessage <- function(type, message) if (type == "rp-field-problem") told[[length(told) + 1L]] <<- message
    session$setInputs(target = id, nav = "make", step = "data")
    expect_match(output$lf_data_form$html, "R code added (then)", fixed = TRUE)
    set <- function(...) {
      told <<- list()
      v <- list(...)
      names(v) <- paste0("lf", session$userData$lf_env$n, "_", names(v))
      do.call(session$setInputs, v)
      session$elapse(1000)
      session$flushReact()
    }
    was <- lf_rows(rv$p, "listings", id)
    row <- function() tflspec::.listing_row(rv$p$spec$outputs[[id]])
    row0 <- row()
    set(type = was$type, dataset = was$dataset, where = if (is.na(was$where)) "" else was$where, sort = was$sort,
        max_rows = as.numeric(was$max_rows), then = "")
    expect_identical(row(), row0)
    # (not one step of the pipe: said at the field, the row as it was)
    for (bad in c("data <- head(data)", "dplyr::mutate(", "data$X", "1 + 1", "(dplyr::mutate(X = 1))", "function(d) d",
                  "if (TRUE) head(data)", "head", "head()\nhead()")) {
      set(then = bad)
      expect_match(told[[1L]]$msg, "with no assignment", fixed = TRUE)
      expect_identical(row(), row0)
    }
    set(then = "dplyr::mutate(AESEV = toupper(AESEV))")
    expect_identical(as.character(row()$then), "dplyr::mutate(AESEV = toupper(AESEV))")
    expect_identical(row()[names(row0)], row0)
    # (emptied at the field: the row as before)
    set(then = "")
    expect_identical(row(), row0)
    # (two steps of the pipe are one that goes on)
    set(then = "dplyr::mutate(X = 1) |> dplyr::select(-X)")
    expect_identical(as.character(row()$then), "dplyr::mutate(X = 1) |> dplyr::select(-X)")
    set(then = "dplyr::mutate(AESEV = toupper(AESEV))")
    session$setInputs(save = 1)
    expect_false(session$userData$dirty())
  })
  p <- suppressMessages(open_study("SAMPLE-01", home = home))$planner
  expect_identical(.listing_then(p, id), "dplyr::mutate(AESEV = toupper(AESEV))")
  code <- unlist(strsplit(program_code(p, id), "\n", fixed = TRUE))
  expect_silent(parse(text = code))
  # (after the row's order)
  order <- grep("arrange(", code, fixed = TRUE)
  expect_gt(length(order), 0L)
  expect_gt(grep("AESEV = toupper(AESEV)", code, fixed = TRUE), max(order))
  # emptied: the row as before
  q <- .set_listing_form(p, id, list(then = ""))
  expect_null(tflspec::.listing_row(q$spec$outputs[[id]])$then)
  # a listing has no rework, a table's row is not a listing's
  expect_error(set_report_process_code(p, id, "data$X <- 1"), "a listing has no rework", fixed = TRUE)
})

# cells of the listing's table (`listings`) changed, as the table sends them
lo_put <- function(p, id, ...) {
  d <- lf_rows(p, "listings", id)
  for (k in names(list(...))) d[[k]] <- list(...)[[k]]
  set_lf_rows(p, "listings", id, d)
}
lo_ids <- function(p, id) vapply(.o_data_items(p$spec$outputs[[id]]), .item_id, "")
lo_row <- function(p, id, row) .o_data_items(p$spec$outputs[[id]])[[match(row, lo_ids(p, id))]]
# 16.2.1 with `f` done to its object
lo_with <- function(p, id, f) .spec_set_report(p, id, f(p$spec$outputs[[id]]))

test_that("a cell of the table is written into the named data's row, which nothing else reads", {
  skip_on_cran()
  p <- .tpl_to_code(lo_study(), "16.2.1")
  id <- "16.2.1"
  was <- lo_text(p, id)
  l <- lf_rows(p, "listings", id)
  expect_identical(unlist(l[c("data", "dataset", "population_id", "where", "sort")], use.names = FALSE),
                   c("lst_sub", "ADSL", "ENRL", "DCTREAS == \"ADVERSE EVENT\"", "TRT01A | USUBJID"))
  put <- function(...) lo_diff(was, lo_text(lo_put(p, id, ...), id))
  expect_identical(put(where = "DCTREAS == \"DEATH\""),
                   list(gone = "where: !r DCTREAS == \"ADVERSE EVENT\"", new = "where: !r DCTREAS == \"DEATH\""))
  expect_identical(put(where = NA), list(gone = "where: !r DCTREAS == \"ADVERSE EVENT\"", new = character()))
  # (the one variable stays, the other goes; the lines are the file's)
  expect_identical(put(sort = "TRT01A"), list(gone = "- USUBJID", new = character()))
  expect_identical(put(dataset = "ADAE")$new, "from: ADAE")
  # the set stands on the subjects it keeps
  q <- lo_put(p, id, population_id = "SAF")
  expect_identical(lo_diff(was, lo_text(q, id)), list(gone = "population: ENRL", new = "population: SAF"))
  expect_identical(c(lf_rows(q, "listings", id)$population_id, report_population(q, id)), c("SAF", "SAF"))
  # another cell alone: the data is as it was
  expect_identical(put(max_rows = "30"), list(gone = "max_rows: 36", new = "max_rows: 30"))
  # the table and the form write the same
  expect_identical(lo_put(p, id, where = "AGE > 65")$spec, .set_listing_form(p, id, list(where = "AGE > 65"))$spec)
  expect_identical(lo_ids(q, id), c("adsl_sub", "lst_sub"))
})

test_that("a named data something else reads stays: the listing has a copy of its row, changed, and prints it", {
  skip_on_cran()
  p <- .tpl_to_code(lo_study(), "16.2.1")
  id <- "16.2.1"
  add <- function(o, ...) {
    o$ard$analysis_data <- c(o$ard$analysis_data, list(list(...)))
    o
  }
  readers <- list(
    from = function(o) add(o, id = "old_sub", from = "lst_sub", where = tflspec::tfl_r("AGE > 65")),
    subjects_in = function(o) add(o, id = "ae_sub", from = "ADAE", subjects_in = "lst_sub"),
    subjects_by = function(o) add(o, id = "ae_sub", from = "ADAE", subjects_by = "lst_sub"),
    analysis = function(o) {
      o$ard$analyses <- list(list(id = "AN1", data = "lst_sub", variable = "AGE", method = "summary"))
      o
    },
    code = function(o) add(o, id = "x_sub", from = "ADSL", where = tflspec::tfl_r("USUBJID %in% lst_sub$USUBJID")))
  # (some of these rows would not run: here only what the edit leaves is looked at)
  for (k in names(readers)) {
    b <- readers[[k]](p$spec$outputs[[id]])
    expect_true(.o_row_read(b, "lst_sub", c(adsl_sub = NA, lst_sub = "adsl_sub")), info = k)
  }
  expect_false(.o_row_read(p$spec$outputs[[id]], "lst_sub", c(adsl_sub = NA, lst_sub = "adsl_sub")))
  # (a longer name with it in it is another name)
  expect_false(.o_row_read(add(p$spec$outputs[[id]], id = "z", from = "ADSL", where = tflspec::tfl_r("my_lst_sub > 1")),
                           "lst_sub", c(adsl_sub = NA, lst_sub = "adsl_sub")))
  # (a row named as its dataset: `from: adae` on it or above it is the dataset)
  o <- p$spec$outputs[[id]]
  o$ard$analysis_data <- list(list(id = "x_sub", from = "adae"), list(id = "adae", from = "adae"))
  expect_false(.o_row_read(o, "adae", c(x_sub = NA, adae = NA)))
  o$data$data <- "adae"
  q <- lo_put(.spec_set_report(p, id, o), id, where = "AGE > 65")
  expect_identical(lo_ids(q, id), c("x_sub", "adae"))
  expect_true(.o_row_read(add(o, id = "y_sub", from = "adae"), "adae", c(x_sub = NA, adae = NA, y_sub = NA)))
  for (k in c("from", "subjects_in", "analysis")) {
    b <- lo_with(p, id, readers[[k]])
    expect_identical(lf_rows(b, "listings", id)$data, "lst_sub", info = k)
    q <- lo_put(b, id, where = "DCTREAS == \"DEATH\"")
    expect_identical(q$spec, .set_listing_form(b, id, list(where = "DCTREAS == \"DEATH\""))$spec, info = k)
    # what was there is there as it was; the copy stands below the row
    rest <- setdiff(lo_ids(b, id), "lst_sub")
    for (r in c("lst_sub", rest)) expect_identical(lo_row(q, id, r), lo_row(b, id, r), info = paste(k, r))
    expect_identical(q$spec$outputs[[id]]$ard$analyses, b$spec$outputs[[id]]$ard$analyses, info = k)
    expect_identical(match("lst_sub_lst", lo_ids(q, id)), match("lst_sub", lo_ids(q, id)) + 1L, info = k)
    want <- lo_row(b, id, "lst_sub")
    want$id <- "lst_sub_lst"
    want$where <- lo_row(q, id, "lst_sub_lst")$where
    expect_identical(lo_row(q, id, "lst_sub_lst"), want, info = k)
    expect_identical(as.character(want$where), "DCTREAS == \"DEATH\"", info = k)
    # (a line of the file gone: only the name of the row printed, where it is not the last)
    expect_identical(lo_diff(lo_text(b, id), lo_text(q, id))$gone, if (k == "analysis") character() else "data: lst_sub", info = k)
    expect_identical(.listing_rows_made(b, q, id), "lst_sub_lst", info = k)
    # the file read again: the listing prints its own row, the next edit is in it
    f <- tempfile(fileext = ".yml")
    writeLines(lo_text(q, id), f, useBytes = TRUE)
    expect_identical(tflspec::.listing_row(tflspec::tfl_read_output(f))$id, "lst_sub_lst", info = k)
    l <- lf_rows(q, "listings", id)
    expect_identical(c(l$data, l$dataset, l$where, l$sort), c("lst_sub_lst", "ADSL", "DCTREAS == \"DEATH\"", "TRT01A | USUBJID"), info = k)
    q2 <- lo_put(q, id, sort = "AGE")
    expect_identical(lo_ids(q2, id), lo_ids(q, id), info = k)
    expect_identical(unlist(lo_row(q2, id, "lst_sub_lst")$arrange), "AGE", info = k)
    expect_null(.listing_rows_made(q, q2, id))
  }
  # a cell that is not the data's makes no row, and the row printed stays
  b <- lo_with(p, id, readers$from)
  q <- lo_put(b, id, max_rows = "30")
  expect_identical(lo_ids(q, id), lo_ids(b, id))
  expect_identical(lf_rows(q, "listings", id)$data, "lst_sub")
  # its set, on the subjects' row: what reads the row keeps its subjects
  q <- lo_put(b, id, population_id = "SAF")
  expect_identical(lo_ids(q, id), c("adsl_sub", "adsl_sub_lst", "lst_sub", "lst_sub_lst", "old_sub"))
  for (r in lo_ids(b, id)) expect_identical(lo_row(q, id, r), lo_row(b, id, r))
  expect_identical(lo_row(q, id, "lst_sub_lst")$subjects_in, "adsl_sub_lst")
  expect_identical(lf_rows(q, "listings", id)$population_id, "SAF")
  # the subjects another data keeps too: a copy of their row has the new set
  b <- lo_with(p, id, function(o) {
    o$ard$analysis_data <- append(o$ard$analysis_data, list(list(id = "ae_sub", from = "ADAE", subjects_in = "adsl_sub")), 1L)
    o
  })
  q <- lo_put(b, id, population_id = "SAF")
  expect_identical(lo_ids(q, id), c("adsl_sub", "adsl_sub_lst", "ae_sub", "lst_sub"))
  expect_identical(lo_row(q, id, "adsl_sub")$population, "ENRL")
  expect_identical(lo_row(q, id, "adsl_sub_lst")$population, "SAF")
  expect_identical(lo_row(q, id, "lst_sub")$subjects_in, "adsl_sub_lst")
  expect_identical(lf_rows(q, "listings", id)$population_id, "SAF")
})

test_that("a file with a row laid on the named data's shows and changes that row", {
  skip_on_cran()
  p <- .tpl_to_code(lo_study(), "16.2.1")
  id <- "16.2.1"
  b <- lo_with(p, id, function(o) {
    o$ard$analysis_data <- c(o$ard$analysis_data, list(list(id = "lst_sub_lst", from = "lst_sub", where = tflspec::tfl_r("DCTREAS == \"DEATH\""))))
    o$data$data <- "lst_sub_lst"
    o
  })
  l <- lf_rows(b, "listings", id)
  expect_identical(c(l$dataset, l$where), c("lst_sub", "DCTREAS == \"DEATH\""))
  q <- lo_put(b, id, where = "AGE > 65")
  expect_identical(lo_diff(lo_text(b, id), lo_text(q, id)), list(gone = "where: !r DCTREAS == \"DEATH\"", new = "where: !r AGE > 65"))
})

test_that("the table shows the named data's facts, an edit there is saved and the table drawn after it shows it", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE, home = home))
  id <- "16.2.1"
  s$planner <- lo_with(.tpl_to_code(s$planner, id), id, function(o) {
    o$ard$analysis_data <- c(o$ard$analysis_data, list(list(id = "old_sub", from = "lst_sub")))
    o
  })
  suppressMessages(save_study(s))
  notes <- character()
  local_mocked_bindings(showNotification = function(ui, ...) {
    notes <<- c(notes, paste(as.character(ui), collapse = ""))
    invisible("n")
  }, .package = "shiny")
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    session$setInputs(target = id, nav = "make", step = "content")
    grid <- function() jsonlite::fromJSON(output$hot_lf_listings, simplifyVector = FALSE)$x
    cell <- function(w, k) w$data[[1L]][[match(k, unlist(w$colHeaders))]]
    w <- grid()
    expect_identical(cell(w, "where"), "DCTREAS == \"ADVERSE EVENT\"")
    w$data[[1L]][[match("where", unlist(w$colHeaders))]] <- "AGE > 65"
    session$setInputs(hot_lf_listings = list(
      data = w$data, changes = list(event = "afterChange", changes = list(list(0L, 0L, "", "AGE > 65"))),
      params = list(planner_key = w$planner_key, rClass = "data.frame", rColHeaders = w$colHeaders,
                    rColClasses = w$rColClasses, rDataDim = list(length(w$data), length(w$colHeaders)))))
    expect_identical(cell(grid(), "where"), "AGE > 65")
    expect_identical(cell(grid(), "data"), "lst_sub_lst")
    expect_match(notes, "The listing has a data row of its own now: lst_sub_lst", fixed = TRUE, all = FALSE)
    session$setInputs(save = 1)
  })
  p <- suppressMessages(open_study(s$meta$study_id, home = home))$planner
  expect_identical(lf_rows(p, "listings", id)$where, "AGE > 65")
  expect_identical(lo_ids(p, id), c("adsl_sub", "lst_sub", "lst_sub_lst", "old_sub"))
})
