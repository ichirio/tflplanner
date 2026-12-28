# A report opened on its steps and saved, nothing touched, keeps the template's
# column header: its file is as it was, and after `by` changes (and a total is
# added) the official run goes through, the header following the new groups.
# Slow (two official runs): only with TFLPLANNER_HEAVY=true.
skip_if_quick()

# every input the drawn HTML holds, as the page holds it before anyone touches it
header_kept_inputs <- function(h) {
  found <- function(re) regmatches(h, gregexpr(re, h))[[1L]]
  ids <- unique(sub('^.*id="([^"]*)".*$', "\\1", c(found('<(select|textarea|input)[^>]*id="[^"]*"'),
                                                   found('<div class="rp-tbl [^"]*" id="[^"]*"'))))
  inp <- list()
  for (f in ids[nzchar(ids) & !grepl("^(rp-|shiny-)", ids)]) {
    v <- sent_value(h, f)
    if (!is.null(v)) inp[f] <- list(v)
  }
  c(sent_inputs(h), inp[setdiff(names(inp), names(sent_inputs(h)))])
}

test_that("a header nobody touched stays the template's: the steps opened and saved, then `by` changed and a total added", {
  skip_on_cran()
  skip_if_not(identical(tolower(Sys.getenv("TFLPLANNER_HEAVY")), "true"), "heavy test: set TFLPLANNER_HEAVY=true")
  skip_if_not_installed("rtfreporter")
  home <- local_home()
  withr::local_envvar(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  st <- e2e_study("HK-RUN", c("adsl", "adae", "adlb", "adtte", "adrs", "advs", "adex", "adtr"), home)
  s <- suppressMessages(open_study("HK-RUN", home = home))
  cs <- Filter(function(x) x$short == "t_ae_soc_pt", template_value_cases(s$path, st$data))[[1L]]
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output("T-1", cs$kind, label = "AE",
                                                       template = list(name = cs$name, args = cs$args)), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "AE", population = "SAF")
  s <- suppressWarnings(suppressMessages(save_study(s, home = home, fill_widths = TRUE)))
  # (the ARD first: the builder's cards are drawn from it)
  suppressMessages(run_batch(s, "ard", wait = TRUE))
  file <- function() readLines(file.path(s$path, "spec", "outputs", "T-1.yml"), warn = FALSE)
  before <- file()
  shiny::testServer(server_for("HK-RUN"), {
    open_report(session, "T-1", nav = "make", step = "data", content_nav = "content", table_nav = "builder")
    tpl_reopen(session, "T-1")
    for (step in c("data", "ard", "content", "page")) {
      session$setInputs(step = step, content_nav = "content", table_nav = "builder")
      session$elapse(1500)
      session$flushReact()
      for (part in c("builder_form", "tpl_card_data", "tpl_card_ard", "tpl_card", "tpl_card_page")) {
        h <- tryCatch(paste(as.character(output[[part]]$html), collapse = ""), error = function(e) "")
        inp <- header_kept_inputs(h)
        if (length(inp)) do.call(session$setInputs, inp)
      }
      session$flushReact()
    }
    session$setInputs(save = 1L)
    session$flushReact()
  })
  expect_identical(file(), before)

  s <- suppressMessages(open_study("HK-RUN", home = home))
  p <- s$planner
  o <- p$spec$outputs[["T-1"]]
  o$template$args$by <- "SEX"
  o$template$args$total <- TRUE
  o$template$args$ref_group <- NULL
  s$planner <- .spec_set_output(p, "T-1", o)
  s <- suppressWarnings(suppressMessages(save_study(s, home = home)))
  suppressMessages(run_batch(s, c("ard", "tfl"), wait = TRUE))
  res <- study_status(s)
  expect_identical(res$status[res$output_id == "T-1"], "ok")
  rtf <- list.files(s$path, "^T-1[.]rtf$", recursive = TRUE, full.names = TRUE)
  x <- readLines(rtf[order(file.mtime(rtf), decreasing = TRUE)][1L], warn = FALSE)
  expect_true(any(grepl("Total", x, fixed = TRUE)))
  expect_false(any(grepl("Drug X", x, fixed = TRUE)))
})
