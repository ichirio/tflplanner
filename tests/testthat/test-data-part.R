# The data step's code and datasets of a report: made from that report alone,
# writing only the program that has its data rows

# The finished sample study, every kind of report in it: made once for this file
data_part_study <- local({
  made <- NULL
  function(env = parent.frame()) {
    if (is.null(made)) {
      home <- tempfile("tflplanner-data-part")
      dir.create(home)
      old <- options(tflplanner.home = home)
      on.exit(options(old), add = TRUE)
      suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
      made <<- list(home = home, study = suppressMessages(tflplanner::create_sample_study(run = FALSE)))
    }
    withr::local_options(tflplanner.home = made$home, .local_envir = env)
    made$study
  }
})
withr::defer(unlink(environment(data_part_study)$made$home, recursive = TRUE), teardown_env())

# (as it was made before: both programs whole, looked in one after the other)
both_programs <- function(p, id, dir) {
  sp <- .code_spec(p)
  o <- sp$outputs[[id]]
  rows <- Filter(.dcard_is_row, c(.dcard_own(.tpl_resolve_kept(o, sp$study)), .dcard_own(o)))
  ids <- vapply(rows, function(r) .dcard_id(r) %||% NA_character_, "")
  a <- .with_figures(structure(p$ard, class = "tfl_ard_spec"), p)
  ard <- if (.report_uses_ard(p, id) && any(a$analyses$output_id %in% id)) {
    ard_program_code(a, id, dir = dir, codelists = .study_codelists(p))
  }
  .data_rows_code(list(.with_study_code(.report_program(p, id, todo = FALSE)), ard), ids)
}

test_that("a report's data rows are found in the program that has them, the same lines as in both written whole", {
  skip_on_cran()
  skip_if_quick()
  s <- data_part_study()
  p <- s$planner
  written <- character()
  report <- .report_program
  ard <- ard_program_code
  local_mocked_bindings(
    .report_program = function(...) {
      written <<- c(written, "report")
      report(...)
    },
    ard_program_code = function(spec, ...) {
      written <<- c(written, "ard")
      # (no other report's rows in it)
      others <<- c(others, setdiff(spec$analyses$output_id, id))
      ard(spec, ...)
    })
  others <- character()
  ways <- character()
  ids <- Filter(function(i) !is.null(.tpl_of(p, i)), output_ids(p))
  for (id in ids) {
    was <- both_programs(p, id, s$path)
    written <- others <- character()
    now <- .report_data_code(p, id, s$path)
    if (is.null(was)) {
      expect_null(now$start, label = id)
      next
    }
    expect_identical(now[c("lines", "run", "start")], was[c("lines", "run", "start")], label = id)
    expect_length(written, 1L)
    expect_identical(others, character(), label = id)
    expect_identical(now$file, if (written == "ard") file.path(study_layout()[["programs_ard"]], .ard_prog_name(id)) else
      report_info(p, id)$program, label = id)
    ways <- c(ways, written)
  }
  # (both kinds are in the sample)
  expect_setequal(ways, c("report", "ard"))
})

test_that("a report's ARD program is the same from its own rows as from every report's", {
  skip_on_cran()
  skip_if_quick()
  s <- data_part_study()
  p <- s$planner
  a <- .with_figures(structure(p$ard, class = "tfl_ard_spec"), p)
  ids <- intersect(output_ids(p), a$analyses$output_id)
  expect_gt(length(ids), 30L)
  # (every report of the sample; one that cannot be written: for the same reason)
  text <- function(e) tryCatch(e, error = conditionMessage)
  for (id in ids) {
    expect_identical(text(.report_ard_program(p, id, s$path)),
                     text(ard_program_code(a, id, dir = s$path, codelists = .study_codelists(p))),
                     label = paste(id, "from its own rows"), expected.label = "from every report's")
  }
  expect_null(.report_ard_program(p, "none", s$path))
})

test_that("a report's program that cannot be written is said at its code, its data step shows its data", {
  skip_on_cran()
  skip_if_quick()
  s <- data_part_study()
  local_mocked_bindings(.report_program = function(...) stop("made up"))
  suppressWarnings(suppressMessages(shiny::testServer(
    function(input, output, session) app_server(input, output, session, s), {
      session$setInputs(target = "14.1.2", nav = "make", step = "data")
      expect_match(output$tpl_data_code, "adsl", fixed = TRUE)
      expect_no_match(output$tpl_data_code, "made up", fixed = TRUE)
      said <- expect_error(output$program_table)
      expect_match(conditionMessage(said), "made up", fixed = TRUE, label = class(said)[[1L]])
    })))
})

test_that("a dataset is shown as its values are, whatever they hold", {
  odd <- c("<b>x</b>", "a & b", "\"q\" 'r'", NA)
  d <- data.frame(v = odd, n = c(1.5, NA, 3, 4), check.names = FALSE)
  names(d)[1L] <- "<i>&\""
  view <- function(x) xml2::read_html(as.character(htmltools::renderTags(.tpl_obj_body("d", x, identity))$html))
  skip_if_not_installed("xml2")
  h <- view(list(rows = 4L, subjects = NA, head = d))
  txt <- function(at) xml2::xml_text(xml2::xml_find_all(h, at))
  expect_identical(txt("//table/thead/tr/th"), names(d))
  expect_identical(trimws(txt("//table/tbody/tr/td[1]")), c(odd[1:3], ""))
  expect_identical(txt("//table/tbody/tr/td[2]"), c("1.5", "", "3.0", "4.0"))
  expect_length(xml2::xml_find_all(h, "//table//b | //table//i"), 0L)
  # no rows: the heads alone
  h <- view(list(rows = 0L, subjects = NA, head = d[0L, ]))
  expect_identical(txt("//table/thead/tr/th"), names(d))
  expect_length(xml2::xml_find_all(h, "//table/tbody/tr"), 0L)
})
