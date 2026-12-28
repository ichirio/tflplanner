# A report nobody touched is not changed by drawing the screen: every
# template of the series, added with the values its required arguments need,
# opened on its steps, what the page sends back after drawing sent as the
# page sends it (the drawn HTML's inputs, sent_inputs()), saved.  Two
# checks: the report's file is the same, byte for byte; the report's own
# programs (ARD, then TFL) run as the official run does (TFLPLANNER_HEAVY).
# (shiny::testServer sees none of this alone: the fault of t_disposition
# came from what the page sends back after drawing, tflplanner#1555.)
#
# A fault is listed by template, with the lines that differ: set
# TFLPLANNER_SWEEP_OUT to a file to have the list written to it.
skip_if_quick()

# every input the drawn HTML holds, as the page holds it before anyone
# touches it (sent_value()): fields, nest selects, tables
sweep_inputs <- function(h) {
  ids <- unique(c(
    sub('^.*id="([^"]*)".*$', "\\1", regmatches(h, gregexpr('<(select|textarea)[^>]*id="[^"]*"', h))[[1L]]),
    sub('^.*id="([^"]*)".*$', "\\1", regmatches(h, gregexpr('<input[^>]*id="[^"]*"', h))[[1L]]),
    sub('^.*id="([^"]*)"$', "\\1", regmatches(h, gregexpr('<div class="rp-tbl [^"]*" id="[^"]*"', h))[[1L]])))
  ids <- ids[nzchar(ids) & !grepl("^(rp-|shiny-)", ids)]
  inp <- list()
  for (f in ids) {
    v <- sent_value(h, f)
    if (!is.null(v)) inp[f] <- list(v)
  }
  inp
}

sweep_outputs <- c("tpl_card_data", "tpl_card_ard", "tpl_card", "tpl_card_lf", "tpl_card_fig", "tpl_card_page",
                   "builder_form", "lf_form", "adata_detail", "page_form", "ard_spec_pane", "ard_adata", "ard_outline")

sweep_files <- function(s, id) {
  f <- list.files(file.path(s$path, "spec"), pattern = paste0("^", id, "[.]yml$"), recursive = TRUE, full.names = TRUE)
  stats::setNames(lapply(f, readLines, warn = FALSE), sub(paste0("^", s$path, "/"), "", f))
}

# one report: opened, its cards drawn and said back as drawn, saved
sweep_open <- function(sid, id) {
  shiny::testServer(server_for(sid), {
    open_report(session, id, nav = "make", step = "data", content_nav = "content", table_nav = "builder")
    tpl_reopen(session, id)
    session$flushReact()
    for (st in c("data", "ard", "content", "page")) {
      session$setInputs(step = st, content_nav = "content", table_nav = "builder")
      session$elapse(1500)
      session$flushReact()
      for (o in sweep_outputs) {
        h <- tryCatch(paste(as.character(output[[o]]$html), collapse = ""), error = function(e) "")
        inp <- c(sent_inputs(h), sweep_inputs(h))
        inp <- inp[!duplicated(names(inp))]
        if (nzchar(Sys.getenv("TFLPLANNER_SWEEP_TRACE")) && st == "content") writeLines(h, paste0(Sys.getenv("TFLPLANNER_SWEEP_TRACE"), ".", id, ".", o, ".html"))
        if (nzchar(Sys.getenv("TFLPLANNER_SWEEP_TRACE"))) cat(sprintf("%s %s %s: %d chars, %d inputs\n", id, st, o, nchar(h), length(inp)), file = Sys.getenv("TFLPLANNER_SWEEP_TRACE"), append = TRUE)
        if (length(inp)) do.call(session$setInputs, inp)
      }
      session$flushReact()
    }
    session$setInputs(save = 1L)
    session$flushReact()
  })
}

test_that("a report nobody touched is not changed by drawing its steps, every template of the series", {
  skip_on_cran()
  skip_if_not(identical(tolower(Sys.getenv("TFLPLANNER_HEAVY")), "true"), "heavy test: set TFLPLANNER_HEAVY=true")
  home <- local_home()
  withr::local_envvar(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  st <- e2e_study("SWEEP-1", c("adsl", "adae", "adlb", "adtte", "adrs", "advs", "adex", "adtr"), home)
  s <- suppressMessages(open_study("SWEEP-1", home = home))
  p <- s$planner
  cases <- template_value_cases(s$path, st$data)
  only <- Sys.getenv("TFLPLANNER_SWEEP_ONLY")
  if (nzchar(only)) cases <- Filter(function(cs) grepl(only, cs$short), cases)
  # (a line a template in TFLPLANNER_SWEEP_LINES, written as each is done: a run cut
  # goes on with the ones not in the file)
  lines_f <- Sys.getenv("TFLPLANNER_SWEEP_LINES")
  if (nzchar(lines_f) && file.exists(lines_f)) {
    done <- sub("^(OK|DIFF|STOP) ([^ :]*).*$", "\\2", readLines(lines_f))
    cases <- Filter(function(cs) !cs$short %in% done, cases)
  }
  for (cs in cases) {
    o <- tflspec::tfl_set_report_set(tflspec::tfl_output(cs$id, cs$kind, label = cs$short,
                                                         template = list(name = cs$name, args = cs$args)), "SAF")
    p <- .spec_add_output(p, o, label = cs$short, population = "SAF")
  }
  s$planner <- p
  s <- suppressWarnings(suppressMessages(save_study(s, home = home, fill_widths = TRUE)))
  # (the ARD made first: the builder's cards -- a nest's levels -- come from it)
  suppressMessages(run_batch(s, "ard", wait = TRUE))
  out <- character()
  for (cs in cases) {
    s <- suppressMessages(open_study("SWEEP-1", home = home))
    before <- sweep_files(s, cs$id)
    err <- tryCatch({ suppressWarnings(suppressMessages(sweep_open("SWEEP-1", cs$id))); NULL },
                    error = function(e) conditionMessage(e))
    after <- sweep_files(s, cs$id)
    n0 <- length(out)
    if (!is.null(err)) out <- c(out, paste0("STOP ", cs$short, ": ", substr(err, 1, 200)))
    for (f in union(names(before), names(after))) {
      if (!identical(before[[f]], after[[f]])) {
        d <- c(paste0("- ", setdiff(before[[f]], after[[f]])), paste0("+ ", setdiff(after[[f]], before[[f]])))
        out <- c(out, paste0("DIFF ", cs$short, " ", f), paste0("    ", d))
      }
    }
    if (nzchar(lines_f)) cat(if (length(out) > n0) out[n0 + seq_len(length(out) - n0)] else paste0("OK ", cs$short), sep = "\n",
                             file = lines_f, append = TRUE)
  }
  # second pass: the reports' own programs, ARD then TFL, as the official run runs them
  s <- suppressMessages(open_study("SWEEP-1", home = home))
  suppressMessages(run_batch(s, c("ard", "tfl"), wait = TRUE))
  res <- study_status(s)
  res <- res[res$output_id %in% vapply(cases, function(cs) cs$id, ""), c("output_id", "status"), drop = FALSE]
  for (i in which(!res$status %in% c("ok", "current", "done"))) {
    lg <- list.files(s$path, paste0("^", res$output_id[i], "[.]log$"), recursive = TRUE, full.names = TRUE)
    x <- unlist(lapply(lg, readLines, warn = FALSE))
    e <- grep("Error|error", x)
    out <- c(out, paste0("RUN ", res$output_id[i], ": ", res$status[i], " ",
                         if (length(e)) paste(x[e[1L]:min(length(x), e[1L] + 2L)], collapse = " ")))
  }
  of <- Sys.getenv("TFLPLANNER_SWEEP_OUT")
  if (nzchar(of)) writeLines(out, of)
  expect_identical(out, character())
})
