# What one edit on the builder's form does: what did not change is not drawn
# again, the ARD's fingerprint is made once, and nothing shows the value of
# before

# the sample study's table 14.1.3 as content cards (its ARD read), in a home
# of its own
edit_study <- function(env = parent.frame()) {
  base <- withr::local_tempdir(.local_envir = env)
  home <- file.path(base, "home")
  withr::local_options(tflplanner.home = home, .local_envir = env)
  dir.create(file.path(base, "studies"))
  suppressMessages(setup_tflplanner(studies_root = file.path(base, "studies"), language = "en"))
  # (the sample with all its reports, not this folder's small one)
  s <- suppressMessages(tflplanner::create_sample_study(home = home))
  s$planner <- .tpl_to_code(s$planner, "14.1.3")
  s <- suppressMessages(save_study(s, home = home))
  f <- file.path(s$path, "spec", "outputs", "14.1.3.yml")
  y <- readLines(f)
  from <- grep("^content:", y)
  to <- min(c(grep("^[a-z_]+:", y), length(y) + 1L)[c(grep("^[a-z_]+:", y), length(y) + 1L) > from])
  writeLines(c(y[seq_len(from - 1L)], "content:", "  - table_plan:", "      cols: TRT01A",
               "      rows: {group: variable}", "      label: variable_level",
               if (to <= length(y)) y[to:length(y)]), f)
  s <- suppressMessages(open_study(s$path, home = home))
  suppressMessages(fetch_ard(s, "14.1.3", home = home))
  s
}

# `n$<name>`: the calls of each function of `names`, till the end of `env`
calls_of <- function(names, n, env) {
  ns <- asNamespace("tflplanner")
  fns <- mget(names, ns)
  count <- function(k) n[[k]] <- 1L + (n[[k]] %||% 0L)
  for (k in names) body(fns[[k]]) <- bquote({
    .(count)(.(k))
    .(body(fns[[k]]))
  })
  do.call(local_mocked_bindings, c(fns, .package = "tflplanner", .env = env))
}

# the form of the report `id` as the page sends it once it is drawn
edit_open <- function(session, id) {
  session$setInputs(target = id, nav = "make", step = "content", content_nav = "content",
                    table_nav = "builder")
  for (i in 1:5) session$elapse(500)
  bf <- session$userData$bform
  v <- list(key = "TRT01A", vars = bf$st$variables$variable, layers = bf$st$layers,
            value = bf$st$value, cat = bf$st$cat_format)
  do.call(session$setInputs, stats::setNames(v, paste0("b", bf$n, "_", names(v))))
  for (i in 1:5) session$elapse(500)
  function(name, value) {
    do.call(session$setInputs, stats::setNames(list(value), paste0("b", bf$n, "_", name)))
    for (i in 1:5) session$elapse(500)
  }
}

test_that("an edit of a cell's format makes the ARD's fingerprint once and draws nothing that stays as it was", {
  skip_on_cran()
  s <- edit_study()
  test <- environment()
  n <- new.env()
  # (.ard_packages_print(): once a fingerprint made)
  calls_of(c(".ard_packages_print", ".preview_spec_pages", "pane_head", ".ard_card_ui",
             "header_chips_ui", "col_header_values_choices", "ard_preview_state",
             ".group_choices"), n, test)
  buttons <- character()
  btn <- .btn
  local_mocked_bindings(.btn = function(id, ...) {
    buttons <<- c(buttons, id)
    btn(id, ...)
  })
  # (the table drawn: `body_in` is the content step's, not the page's picture)
  tables <- 0L
  html <- preview_html
  local_mocked_bindings(preview_html = function(pages, ..., body_in) {
    if (missing(body_in)) return(html(pages, ...))
    tables <<- tables + 1L
    html(pages, ..., body_in = body_in)
  })
  # (the fields drawn, by their label)
  tip <- with_tip
  local_mocked_bindings(with_tip = function(label, ...) {
    buttons <<- c(buttons, paste(unlist(label), collapse = " "))
    tip(label, ...)
  })
  local_mocked_bindings(.behind_one = function(...) TRUE)
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    edit <- edit_open(session, "14.1.3")
    expect_true("Rework" %in% buttons)
    for (v in c("n", "nNpct")) {
      rm(list = ls(n, all.names = TRUE), envir = n)
      buttons <<- character()
      tables <<- 0L
      edit("cat", v)
      expect_identical(n$.preview_spec_pages, 1L)
      expect_identical(n$.ard_packages_print, 1L)
      # (the table: once in the pane, once in its larger window -- a session
      # of tests draws what is hidden too --, and its ARD asked after once)
      expect_identical(tables, 2L)
      expect_identical(n$ard_preview_state, 1L)
      # (the rework's editor, where a person may be typing; the analysis
      # form's variables)
      expect_false("Rework" %in% buttons)
      expect_null(n$.group_choices)
      # (the note, the ARD's card, the header's chips and counts)
      expect_null(n$pane_head)
      expect_null(n$.ard_card_ui)
      expect_null(n$header_chips_ui)
      expect_null(n$col_header_values_choices)
      # (Save and Discard changes, the Trial run button: the second edit
      # changes nothing of them)
      if (v == "nNpct") expect_identical(intersect(buttons, c("discard", "trial_run")), character())
    }
  }))
})

test_that("after an edit of the content, a code list, an analysis, a title and another report, what is shown is new", {
  skip_on_cran()
  s <- edit_study()
  local_mocked_bindings(.behind_one = function(...) TRUE)
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    html <- function(x) paste(as.character(x$html), collapse = "")
    settle <- function() for (i in 1:5) session$elapse(500)
    edit <- edit_open(session, "14.1.3")
    pv <- function() html(output$builder_preview)
    expect_match(pv(), "[0-9]\\.[0-9]\\)")
    expect_false(grepl("ARD is outdated", pv()))
    expect_match(html(output$save_state), "Saved")
    # the content
    edit("cat", "n")
    expect_false(grepl("[0-9]\\.[0-9]\\)", pv()))
    expect_match(html(output$save_state), "Unsaved changes")
    expect_false(grepl("disabled", html(output$discard_btn)))
    # a code list: what a value prints
    rv$p <- set_codelist(rv$p, "14.1.3", data.frame(variable = "SEX", value = c("F", "M"),
                                                    label = c("Female as edited", "Male"), order = c("1", "2")))
    settle()
    expect_match(pv(), "Female as edited", fixed = TRUE)
    # the column header
    edit_header <- .spec_set_items(rv$p, "14.1.3", list(list(fn = "plan_col_header",
      args = list(header = list("Drug-A-as-edited")), drop_empty = TRUE)))
    rv$p <- edit_header
    settle()
    expect_match(pv(), "Drug-A-as-edited", fixed = TRUE)
    # a title
    p <- rv$p
    p$outputs$description[p$outputs$output_id == "14.1.3"] <- "A description as edited"
    rv$p <- p
    settle()
    expect_match(html(output$report_head), "A description as edited", fixed = TRUE)
    # an analysis: the ARD is another's now, said where it shows
    expect_identical(session$userData$rv$p$spec$study$dir, s$path)
    p <- rv$p
    p$ard$analyses$variables[which(p$ard$analyses$output_id == "14.1.3")[1L]] <- "AGEGR1"
    rv$p <- p
    settle()
    expect_match(html(output$step_mark_ard), "outdated")
    expect_match(pv(), "ARD is outdated")
    # another report: everything of it (nothing unsaved: a switch asks first)
    rv$saved <- rv$p
    settle()
    expect_match(html(output$save_state), "Saved")
    expect_match(html(output$discard_btn), "disabled")
    card <- html(output$builder_ard_card)
    expect_match(card, "SEX")
    session$setInputs(target = "14.1.4")
    settle()
    expect_match(html(output$report_head), "14.1.4", fixed = TRUE)
    expect_false(grepl("A description as edited", html(output$report_head), fixed = TRUE))
    expect_false(grepl("Drug-A-as-edited", pv(), fixed = TRUE))
    expect_false(identical(html(output$builder_ard_card), card))
  }))
})
