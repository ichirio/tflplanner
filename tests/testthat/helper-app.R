# Shared by the app's tests: a home of its own, two studies, a server

# started on one of them.



# The series folder tflspec is told (.series_dir_option(): the screens,
# the copy and the programs set it for the home, by design) put back when
# the calling test ends, so no later test reads a removed home -- as
# test-series-screen.R does for its file
local_series_opt <- function(env = parent.frame()) {
  was <- list(dir = getOption("tflspec.series_dir"), set = .series_opt[["tflspec.series_dir"]])
  do.call(on.exit, list(substitute({
    options(tflspec.series_dir = was$dir)
    .series_opt[["tflspec.series_dir"]] <- was$set
  }), add = TRUE), envir = env)
  invisible(was)
}

local_home <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  local_code_context(env)
  local_series_opt(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  # (new reports minimal: the tests look at what a dialog gives the report; the
  # full form, the app's default, has its own in test-report-params.R)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "ws"),
                                    report_params = "minimal"))
  home
}

two_studies <- function() {
  p1 <- add_output(new_planner(), "A", process_code = "a <- 1",
                   description = "first")
  p2 <- add_output(new_planner(), "B", process_code = "b <- 2",
                   description = "second")
  new_study("S1", planner = p1)
  new_study("S2", planner = p2)
}

# The whole app's server, started on a study.  5-10 s a block: off on CRAN
# (its check time), run on CI and locally (NOT_CRAN=true)
server_for <- function(study) {
  testthat::skip_on_cran()
  start <- open_study(study)
  function(input, output, session) {
    # (a form's edit is applied once the form is drawn, not 1.5 s after:
    # .form_live())
    session$userData$form_settle <- 0
    app_server(input, output, session, start)
  }
}

# Another report opened in a server_for() session.  With unsaved changes
# the app asks first (Save, Discard or Cancel: the forms apply their edits
# at once); a test that goes on with its edits answers Save, as a user who
# keeps them does.  Not asked (nothing unsaved): only the report opened.
# The other inputs (`...`: a step, a switch) are set on the report opened.
open_report <- function(session, target, ...) {
  session$setInputs(target = target)
  if (!identical(shiny::isolate(session$userData$current()), target)) {
    n <- (session$userData$switch_saves %||% 0) + 1
    session$userData$switch_saves <- n
    session$setInputs(switch_save = n)
  }
  if (...length()) session$setInputs(...)
  invisible()
}

# A template report's argument cards of every step, as one text: an
# argument is drawn in the step its `step:` names (data, analysis, content,
# page), the content step's card `main`
tpl_cards_html <- function(output, main = "tpl_card") {
  one <- function(o) tryCatch(paste(as.character(output[[o]]$html), collapse = ""),
                              error = function(e) "")
  paste(vapply(c("tpl_card_data", "tpl_card_ard", main, "tpl_card_page"), one, ""), collapse = " ")
}

# A study made for a test: create_study() with the series every test study
# starts from (a study's series is chosen when it is made, canon 11-24)
test_series <- "tflspec_v1"
new_study <- function(study_id, ...) create_study(study_id, series = test_series, ...)
# (a planner of no study has the test series: .planner_series())
options(tflplanner.series = test_series)

# A planner with these rows: `p`, a planner whose rows (sheets, ard, lf, outputs, setup) the
# test wrote, with the spec those rows say, made by tflspec's converter.  The app itself
# writes the spec, never the rows (#1513); this is the one place where a test goes the other way.
rows_planner <- function(p) {
  o <- p$outputs[names(.empty_outputs())]
  o$setup_code <- rep(NA_character_, nrow(o))
  every <- o[NA_integer_, ][1L, ]
  every$description <- "(every report)"
  every$setup_code <- p$setup
  st <- p$spec$study
  sheets <- list(table = unclass(.spec_object(p, c(table_sheets(), report_sheets()), unique(unlist(.study_keys)))),
                 planner = rbind(every, o), ard = p$ard, listing = p$lf, figures = p$fig_designs %||% list(),
                 study = list())
  if (length(st$options$tokens)) sheets$study_options <- list(tokens = st$options$tokens)
  dir <- withr::local_tempdir()
  root <- .series_copy_root(dir)
  dir.create(root, recursive = TRUE)
  s <- .planner_series(p)
  file.copy(s$from, root, recursive = TRUE)
  tflspec::tfl_yaml_from_sheets(sheets, dir, overwrite = TRUE, series = s$series)
  # (what is the study's own, not its rows': as the planner has it)
  own <- names(p$spec$text)[!grepl("^spec/(outputs/|toc[.]yml|data[.]yml)", names(p$spec$text))]
  for (f in own) {
    lines <- as.character(p$spec$text[[f]])
    # (study.yml: the tokens and keys the rows say, with the rest of the study's own)
    if (identical(f, .study_file())) lines <- .keep_study_yml_keys(.study_yml_lines(file.path(dir, f)), lines)
    writeLines(lines, file.path(dir, f), useBytes = TRUE)
  }
  p$spec <- .spec_load(.spec_view_dir(dir))
  .spec_of_fields(p, list())
}

# The planner's rows are the view of its object: made from it anew, they are the same
expect_view_of_spec <- function(p, info = NULL) {
  v <- .planner_from_spec(p$spec$study, p$spec$outputs)
  expect_null(.body_changed_reports(.planner_body(p), .planner_body(v), own = TRUE), info = info)
}
# a report's object (`p$spec$outputs`)
.spec_output <- function(p, output_id) p$spec$outputs[[output_id]]

# A table with the least content a program can be written from: its ARD normalized, its table_plan()
with_plan <- function(p, id, cols = "TRTA") {
  o <- p$spec$outputs[[id]]
  o$content <- list(tflspec::tfl_item("normalize_ard", list()), tflspec::tfl_item("table_plan", list(cols = cols)))
  .spec_set_report(p, id, o)
}

# The planner in a study of its own (its home the test's, local_home()): what makes a
# program asks for the study's id, its series copy and its setup
study_planner <- function(p) suppressMessages(new_study(basename(tempfile("ST")), planner = p))$planner

# The lines of a study's spec file.  A study with nothing in its defaults has no
# spec/defaults.yml: its first line alone
spec_file_lines <- function(f) {
  if (file.exists(f)) return(readLines(f, encoding = "UTF-8", warn = FALSE))
  paste0("spec_version: ", tflspec::.spec_version)
}

# A planner of no study has no study id: a report program needs the tokens its
# page's header says, {STUDY_ID} and the sample standard's COMPANY and STATUS
with_study_id <- function(p) {
  p$sheets$tokens <- rbind(p$sheets$tokens, .normalize_sheet(
    data.frame(output_id = NA_character_, name = "STUDY_ID", value = "S1"), "tokens"))
  p
}
program_planner <- function() with_study_id(with_sample_tokens(new_planner()))

# A template report's arguments put in the builder, as after Add (spec
# 2-4-1: the dialog asks none): the report chosen, its cards drawn (their
# fields' observers then bound), then each field set.
tpl_fill <- function(session, output, rid, args = list()) {
  tp <- .tpl_of(session$userData$rv$p, rid)
  if (is.null(tp)) return(invisible(rid))
  suppressWarnings(suppressMessages({
    session$setInputs(target = rid, nav = "make", step = "data", content_nav = "content")
    for (o in c("tpl_card_head", "tpl_card_data", "tpl_card_ard", "tpl_card", "tpl_card_lf",
                "tpl_card_fig", "tpl_card_page")) try(output[[o]], silent = TRUE)
    for (a in names(args)) {
      do.call(session$setInputs, stats::setNames(list(args[[a]]),
                                                  paste0("tpl_", .tpl_id_part(tp$name), "__", .tpl_id_part(a))))
    }
  }))
  invisible(rid)
}

# The report left and opened again: its cards are drawn whole (a card the page
# has already is not sent again, so its output holds only the mark for that)
tpl_reopen <- function(session, rid) {
  session$userData$current(NULL)
  session$flushReact()
  session$userData$current(rid)
  session$flushReact()
  invisible(rid)
}

# A summary table report started the way the app's object route writes it
# (what the old starter wrote): the dataset and the analysis set in the ARD
# catalogs, the report, its analyses (STACK with CONT and CAT inside, or
# CONT and CAT one by one) and its table_plan card (the group as columns).
# The subjects per group (BIGN) as the old starter wrote them: one by one
# always, a stack when the report's header asks for N.
start_summary_table <- function(x, output_id, path, data, population, group,
                                variables, stack = TRUE, description = NA_character_) {
  id <- output_id
  kind <- vapply(variables, function(v) .column_kind(data[[v]]), "")
  # the dataset
  ds <- ard_rows(x, "datasets")
  dsn <- ds$dataset[match(path, ds$path)]
  if (is.na(dsn)) {
    dsn <- .dataset_name(path)
    ds[nrow(ds) + 1L, ] <- NA
    ds$dataset[nrow(ds)] <- dsn
    ds$level[nrow(ds)] <- if (grepl("sdtm", path, ignore.case = TRUE)) "SDTM" else "ADaM"
    ds$path[nrow(ds)] <- path
    x <- set_ard_rows(x, "datasets", "", ds)
  }
  # the analysis set
  pop <- sub("FL$", "", population)
  po <- ard_rows(x, "populations")
  where <- sprintf("%s == \"Y\"", population)
  have <- po$population_id[!is.na(po$where) & po$where == where &
                             !is.na(po$dataset) & po$dataset == dsn]
  if (length(have)) {
    pop <- have[1L]
  } else {
    while (pop %in% po$population_id) pop <- paste0(pop, "_", dsn)
    po[nrow(po) + 1L, ] <- NA
    po$population_id[nrow(po)] <- pop
    po$dataset[nrow(po)] <- dsn
    po$where[nrow(po)] <- where
    x <- set_ard_rows(x, "populations", "", po)
  }
  # the report
  if (!id %in% x$outputs$output_id) {
    x <- add_output(x, id, description = description, type = "table")
  }
  groups <- list(CONT = variables[kind == "continuous"],
                 CAT = variables[kind == "categorical"])
  groups <- groups[lengths(groups) > 0L]
  methods <- c(CONT = "cards::ard_summary", CAT = "cards::ard_tabulate")[names(groups)]
  vars <- vapply(groups, paste, "", collapse = " | ")
  g <- data[[group]]
  if (sum((is.na(g) | !nzchar(trimws(as.character(g)))) & data[[population]] %in% "Y") > 0L) {
    stack <- FALSE
  }
  an <- if (isTRUE(stack)) {
    data.frame(
      analysis_id = c("STACK", names(groups)),
      parent = c(NA, rep("STACK", length(groups))),
      label = c(if (is.na(description)) "Summary table" else description,
                rep(NA, length(groups))),
      method = c(.stack_fn, methods),
      dataset = c(dsn, rep(NA, length(groups))),
      population_id = c(pop, rep(NA, length(groups))),
      by = c(group, rep(NA, length(groups))),
      variables = c(NA, vars),
      args = c(".total_n = TRUE", rep(NA, length(groups))),
      stringsAsFactors = FALSE, row.names = NULL)
  } else {
    data.frame(
      analysis_id = names(groups), label = rep(NA_character_, length(groups)),
      method = unname(methods), dataset = dsn, population_id = pop,
      by = group, variables = unname(vars),
      stringsAsFactors = FALSE, row.names = NULL)
  }
  x <- set_ard_rows(x, "analyses", id, an)
  x <- .starter_bign(x, id, group, list(dataset = dsn, population_id = pop),
                     method = "cards::ard_tabulate", always = !isTRUE(stack))
  # the table: the group as columns, one group per variable
  .builder_item_write(x, id, "table_plan", list(cols = group, rows = list(group = "variable")))
}
