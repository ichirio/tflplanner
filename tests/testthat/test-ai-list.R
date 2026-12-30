# The AI tab's step 4: the list of the AI's reports and their adopting
# (R/ai_list_ui.R); the screen itself in test-ai-draft.R

test_that("a report's file is the study's own (spec/outputs) or a draft in the AI's area", {
  expect_identical(.ai_in_study_spec(c("spec/outputs/T-1.yml", "ai/spec/outputs/T-1.yml", NA,
                                       "spec\\outputs\\T-2.yml")),
                   c(TRUE, FALSE, FALSE, TRUE))
})

test_that("no study, or one tflspec cannot list: no list", {
  expect_null(.ai_list(NULL))
  expect_null(.ai_list(file.path(tempdir(), "no-such-study")))
  expect_null(.ai_adopt_diff(tempdir(), character()))
})

test_that("the list ticks at first the drafts not adopted yet", {
  d <- data.frame(output_id = c("A", "B", "C", "D", "E"),
                  file = c("ai/spec/outputs/A.yml", "ai/spec/outputs/B.yml", "ai/spec/outputs/C.yml", NA,
                           "ai/spec/outputs/E.yml"),
                  status = c("ok", "warning", "ok", "no answer", "error"),
                  adopted = c("no", "yes", "yes, draft newer", "no", "no"))
  expect_identical(.ai_adoptable(d), c(TRUE, TRUE, TRUE, FALSE, FALSE))
  # (tflspec cannot say: the list's own `adopted` says it)
  expect_identical(.ai_ticked_first(d, .ai_copy_state(d, NULL)), c("A", "C"))
})

test_that("a report's copy state is the plan's, or the list's adopted column when the plan is NULL", {
  d <- data.frame(output_id = c("A", "B", "C", "D", "E", "F"),
                  file = c("ai/spec/outputs/A.yml", "ai/spec/outputs/B.yml", "ai/spec/outputs/C.yml", NA,
                           "ai/spec/outputs/E.yml", "ai/spec/outputs/F.yml"),
                  status = c("ok", "warning", "ok", "no answer", "error", "ok"),
                  adopted = c("no", "yes", "yes, draft newer", "no", "no", NA))
  plan <- data.frame(output_id = c("C", "B", "A", "F"), status = c("replace", "same", "new", "no draft"))
  expect_identical(.ai_copy_state(d, plan), c("new", "same", "replace", NA, NA, NA))
  expect_identical(.ai_copy_state(d, NULL), c("new", "same", "replace", NA, NA, "new"))
  # ticked at first: new and replace, not same
  expect_identical(.ai_ticked_first(d, .ai_copy_state(d, plan)), c("A", "C"))
})

test_that("the reports adopted go into their TOC batches, as spec/toc.yml says them", {
  d <- withr_tempdir()
  dir.create(file.path(d, "spec"))
  expect_identical(nrow(.ai_toc_batches(d)), 0L)
  writeLines(c("outputs:", "  - id: T-1", "    sets: [Topline]", "  - id: T-2",
               "    batches: [Topline, Safety]", "  - id: T-3",
               "batches:", "  DSUR: [T-3, T-1]"), file.path(d, "spec", "toc.yml"))
  b <- .ai_toc_batches(d)
  expect_identical(b$batch, c("Topline", "Topline", "Safety", "DSUR", "DSUR"))
  expect_identical(b$output_id, c("T-1", "T-2", "T-2", "T-3", "T-1"))
  x <- new_planner()
  for (id in c("T-1", "T-2", "T-3", "T-4")) x <- add_output(x, id, process_code = "1")
  x <- .set_report_batches(x, list(`T-2` = "Mine"))
  y <- .ai_apply_toc_batches(x, d, c("T-1", "T-2", "T-3", "T-4"))
  expect_identical(y$outputs$batches, c("Topline | DSUR", "Mine", "DSUR", NA))
  # only the reports adopted
  expect_identical(.ai_apply_toc_batches(x, d, "T-3")$outputs$batches, c(NA, "Mine", "DSUR", NA))
})


test_that("an official run says the AI's reports whose draft changed or that leave places to confirm", {
  d <- withr_tempdir()
  expect_identical(.ai_run_warnings(NULL, "T-1"), list(newer = character(), confirm = character()))
  expect_identical(.ai_run_warnings(d, "T-1"), list(newer = character(), confirm = character()))
  dir.create(file.path(d, "ai", "spec", "outputs"), recursive = TRUE)
  f <- file.path(d, "ai", "spec", "outputs", c("T-1.yml", "T-2.yml"))
  writeLines("id: T-1", f[1])
  writeLines("id: T-2", f[2])
  utils::write.csv(data.frame(output_id = c("T-1", "T-2"), adopted = "2026-10-29 03:00:00",
                              md5 = unname(tools::md5sum(f))),
                   file.path(d, "ai", "adopted.csv"), row.names = FALSE)
  writeLines("id: T-2\nlabel: redrafted", f[2])
  w <- .ai_run_warnings(d, c("T-1", "T-2", "T-3"))
  expect_named(w, c("newer", "confirm"))
  expect_identical(w$newer, "T-2")
  expect_identical(w$confirm, character())
  # a report in the study whose ai: block leaves a place to confirm
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  o <- tflspec::tfl_output("T-3", "table", template = list(name = "tflspec_v1/page_standard+style_table"))
  o$ai <- list(confirm = list(list(where = "content", item = "plan_cells", why = "the denominator")))
  tflspec::tfl_write_output(o, file.path(d, "spec", "outputs", "T-3.yml"))
  w <- .ai_run_warnings(d, c("T-1", "T-2", "T-3"))
  expect_identical(w$confirm, "T-3")
  # (only the reports run)
  expect_identical(.ai_run_warnings(d, "T-1")$confirm, character())
})

test_that("step 4: Tick only those not in the study yet", {
  d <- data.frame(output_id = c("A", "B", "C", "D"),
                  file = c("ai/spec/outputs/A.yml", "ai/spec/outputs/B.yml", NA, "ai/spec/outputs/D.yml"),
                  status = c("ok", "warning", "no answer", "error"),
                  adopted = c("no", "yes", "no", "no"), title = "t", population = "SAF",
                  split = NA_character_, rtf = NA_character_, problem = NA_character_,
                  stringsAsFactors = FALSE)
  local_mocked_bindings(.ai_list = function(dir) d)
  shiny::testServer(function(input, output, session) {
    session$userData$rv <- shiny::reactiveValues(job = NULL)
    ai_list_server(input, output, session, function() tempdir(), shiny::reactiveVal(0L), function(...) TRUE,
                   notify = function(...) NULL, guarded = function(x) x, t = function(x) x)
  }, {
    expect_match(output$list_ticked$html, "1 ticked", fixed = TRUE)
    session$setInputs(list_all = 1)
    expect_match(output$list_ticked$html, "2 ticked", fixed = TRUE)
    session$setInputs(list_new = 1)
    expect_match(output$list_ticked$html, "1 ticked", fixed = TRUE)
    session$setInputs(list_none = 1)
    expect_match(output$list_ticked$html, "0 ticked", fixed = TRUE)
  })
})

# a study of four drafts: A new, B replace, C same, D no file (invented data)
.copy_list <- function() {
  data.frame(output_id = c("A", "B", "C", "D"),
             file = c("ai/spec/outputs/A.yml", "ai/spec/outputs/B.yml", "ai/spec/outputs/C.yml", NA),
             status = c("ok", "ok", "ok", "no answer"),
             adopted = c("no", "yes, draft newer", "yes", "no"), title = "t", population = "SAF",
             split = NA_character_, rtf = NA_character_, problem = NA_character_,
             stringsAsFactors = FALSE)
}
.copy_plan <- function(dir, ids) {
  data.frame(output_id = ids, status = c(A = "new", B = "replace", C = "same")[ids])
}
.copy_mocks <- function(env = parent.frame()) {
  local_mocked_bindings(.ai_list = function(dir) .copy_list(), .ai_adopt_plan = .copy_plan,
                        .ai_adopt_diff = function(dir, ids) NULL, .env = env)
}
.copy_app <- function(input, output, session) {
  ai_list_server(input, output, session, function() tempdir(), shiny::reactiveVal(0L),
                 function(...) TRUE, notify = function(...) NULL, guarded = function(x) x,
                 t = function(x) x)
}

test_that("step 4: the list is read only once its tab is opened, then as before", {
  n <- 0L
  local_mocked_bindings(.ai_list = function(dir) {
    n <<- n + 1L
    .copy_list()
  }, .ai_adopt_plan = .copy_plan)
  ver <- shiny::reactiveVal(0L)
  shiny::testServer(function(input, output, session) {
    ai_list_server(input, output, session, function() tempdir(), ver,
                   function(...) TRUE, notify = function(...) NULL, guarded = function(x) x,
                   t = function(x) x, shown = .ai_list_opened(input))
  }, {
    session$setInputs(step = "prepare")
    expect_identical(n, 0L)
    session$setInputs(step = "list")
    expect_identical(n, 1L)
    expect_match(output$list_ticked$html, "2 ticked", fixed = TRUE)
    # (another step, then the answers checked again: read again, as before)
    session$setInputs(step = "check")
    ver(1L)
    session$flushReact()
    expect_identical(n, 2L)
  })
})

test_that("step 4: the buttons tick the new, the updated and the changed drafts", {
  .copy_mocks()
  shiny::testServer(.copy_app, {
    # at first: new and replace, not the same
    expect_match(output$list_ticked$html, "2 ticked", fixed = TRUE)
    session$setInputs(list_new = 1)
    expect_match(output$list_ticked$html, "1 ticked", fixed = TRUE)
    session$setInputs(list_newer = 1)
    expect_match(output$list_ticked$html, "1 ticked", fixed = TRUE)
    session$setInputs(list_none = 1)
    expect_match(output$list_ticked$html, "0 ticked", fixed = TRUE)
    session$setInputs(list_changed = 1)
    expect_match(output$list_ticked$html, "2 ticked", fixed = TRUE)
    session$setInputs(list_all = 1)
    expect_match(output$list_ticked$html, "3 ticked", fixed = TRUE)
  })
})

test_that("6-5-1-9: a draft unticked stays so when the open study is read again; another study has its own ticks", {
  .copy_mocks()
  # (the folder is read, as the real one does: read again with the study)
  local_mocked_bindings(.ai_list = function(dir) {
    force(dir)
    .copy_list()
  })
  where <- shiny::reactiveVal("a")
  again <- shiny::reactiveVal(0L)
  shiny::testServer(function(input, output, session) {
    ai_list_server(input, output, session, shiny::reactive({ again(); where() }), shiny::reactiveVal(0L),
                   function(...) TRUE, notify = function(...) NULL, guarded = function(x) x, t = function(x) x)
  }, {
    session$flushReact()
    session$setInputs(list_none = 1)
    expect_match(output$list_ticked$html, "0 ticked", fixed = TRUE)
    # (a connection chosen, a check: the same folder)
    for (i in 1:2) {
      again(i)
      session$flushReact()
      expect_match(output$list_ticked$html, "0 ticked", fixed = TRUE)
    }
    where("b")
    session$flushReact()
    session$flushReact()
    expect_match(output$list_ticked$html, "2 ticked", fixed = TRUE)
  })
})

test_that("6-5-1-9: what the person unticked only the person ticks again, also after an ERROR in between; a draft never seen is ticked", {
  st <- c(A = "ok", B = "ok", C = "no answer")
  local_mocked_bindings(
    .ai_list = function(dir) {
      force(dir)
      d <- .copy_list()[1:3, ]
      d$status <- unname(st)
      d$file <- "ai/spec/outputs/x.yml"
      d
    },
    .ai_adopt_plan = function(dir, ids) data.frame(output_id = ids, status = "new"))
  ver <- shiny::reactiveVal(0L)
  shiny::testServer(function(input, output, session) {
    ai_list_server(input, output, session, function() tempdir(), ver, function(...) TRUE, notify = function(...) NULL,
                   guarded = function(x) x, t = function(x) x)
  }, {
    said <- function(...) {
      now <- c(...)
      st[names(now)] <<- now
      ver(shiny::isolate(ver()) + 1L)
      session$flushReact()
      session$flushReact()
      output$list_ticked$html
    }
    session$flushReact()
    expect_match(output$list_ticked$html, "2 ticked", fixed = TRUE)
    # by its box: A away, at ERROR, mended
    session$setInputs(ck_toggle = list(id = "A", on = FALSE))
    expect_match(said(A = "error"), "1 ticked", fixed = TRUE)
    expect_match(said(A = "ok"), "1 ticked", fixed = TRUE)
    # B, still ticked, comes back ticked; C, answered for the first time, is ticked
    said(B = "error")
    expect_match(said(B = "ok"), "1 ticked", fixed = TRUE)
    expect_match(said(C = "ok"), "2 ticked", fixed = TRUE)
    # ticked again by the person: it counts as any other
    session$setInputs(ck_toggle = list(id = "A", on = TRUE))
    said(A = "error")
    expect_match(said(A = "ok"), "3 ticked", fixed = TRUE)
    # by a button: none, then one mended
    session$setInputs(list_none = 1)
    said(A = "error")
    expect_match(said(A = "ok"), "0 ticked", fixed = TRUE)
  })
})

test_that("step 4: one confirmation; overwrite copies both, the other button only the new ones", {
  calls <- list()
  shown <- list()
  local_mocked_bindings(
    tfl_ai_adopt = function(dir, outputs, overwrite = FALSE, ...) {
      calls[[length(calls) + 1L]] <<- list(outputs = outputs, overwrite = overwrite)
      invisible(data.frame(output_id = outputs))
    },
    .package = "tflplanner")
  local_mocked_bindings(showModal = function(ui, ...) shown[[length(shown) + 1L]] <<- as.character(ui),
                        removeModal = function(...) NULL, .package = "shiny")
  .copy_mocks()
  shiny::testServer(.copy_app, {
    session$setInputs(adopt = 1)
    expect_length(shown, 1L)
    expect_match(shown[[1]], "modal-xl", fixed = TRUE)
    expect_match(shown[[1]], "Overwrite 1 and copy", fixed = TRUE)
    expect_match(shown[[1]], "Copy the 1 not in the study yet", fixed = TRUE)
    expect_false(grepl("adopt_sure", shown[[1]], fixed = TRUE))
    # only the new ones
    session$setInputs(adopt_fresh = 1)
    expect_length(calls, 1L)
    expect_identical(calls[[1]], list(outputs = "A", overwrite = FALSE))
    # both: the new ones copied, the study's overwritten; no second dialog
    session$setInputs(adopt_over = 1)
    expect_length(calls, 3L)
    expect_identical(calls[[2]], list(outputs = "A", overwrite = FALSE))
    expect_identical(calls[[3]], list(outputs = "B", overwrite = TRUE))
    expect_length(shown, 1L)
  })
})

test_that("step 4: adopted and saved but for a report is said so; not saved is said so", {
  local_mocked_bindings(tfl_ai_adopt = function(dir, outputs, ...) invisible(data.frame(output_id = outputs)),
                        .package = "tflplanner")
  local_mocked_bindings(removeModal = function(...) NULL, .package = "shiny")
  .copy_mocks()
  said_for <- function(ok) {
    said <- character()
    shiny::testServer(function(input, output, session) {
      ai_list_server(input, output, session, function() tempdir(), shiny::reactiveVal(0L),
                     function(...) ok, notify = function(msg, ...) said <<- c(said, msg),
                     guarded = function(x) x, t = function(x) x)
    }, {
      session$setInputs(adopt = 1)
      session$setInputs(adopt_fresh = 1)
    })
    paste(said, collapse = " ")
  }
  expect_no_match(said_for(TRUE), "saved")
  expect_match(said_for(FALSE), "but the study was not saved", fixed = TRUE)
  x <- said_for(structure(FALSE, held = "A"))
  expect_match(x, "The study was saved, but not report A:", fixed = TRUE)
  expect_match(x, "on the Report list", fixed = TRUE)
  expect_no_match(x, "the study was not saved", fixed = TRUE)
})

test_that("step 4: the adopt button is off while it adopts and on again after, on an error too", {
  sent <- list()
  fail <- FALSE
  local_mocked_bindings(
    tfl_ai_adopt = function(dir, outputs, overwrite = FALSE, ...) {
      # (the button is already off while the adopt runs)
      sent[[length(sent) + 1L]] <<- list(type = "running")
      if (fail) stop("adopt failed")
      invisible(data.frame(output_id = outputs))
    },
    .package = "tflplanner")
  local_mocked_bindings(removeModal = function(...) NULL, .package = "shiny")
  .copy_mocks()
  shiny::testServer(.copy_app, {
    session$sendCustomMessage <- function(type, message) {
      sent[[length(sent) + 1L]] <<- list(type = type, id = message$id, on = message$on)
    }
    states <- function() {
      vapply(sent, function(m) if (identical(m$type, "running")) "run" else
        if (isTRUE(m$on)) "off" else "on", "")[vapply(sent, function(m)
          identical(m$type, "running") || (identical(m$type, "ai-disable") && grepl("adopt$", m$id)), NA)]
    }
    session$setInputs(adopt = 1)
    session$setInputs(adopt_fresh = 1)
    expect_identical(states(), c("off", "run", "on"))
    sent <<- list()
    fail <<- TRUE
    # (an observer's error is a warning under testServer())
    expect_warning(session$setInputs(adopt_fresh = 2), "adopt failed", fixed = TRUE)
    expect_identical(states(), c("off", "run", "on"))
  })
})

test_that("no information or warning toast stays until closed: duration = NULL only where the user acts", {
  # (the toasts that stay: the language change, with its Reload link; the last
  # save that did not finish, whose changes the user makes or takes back again)
  root <- test_path("..", "..", "R")
  skip_if_not(dir.exists(root))
  found <- character()
  walk <- function(e, f) {
    if (missing(e) || is.null(e)) return(invisible())
    if (is.call(e)) {
      fn <- e[[1]]
      nm <- if (is.call(fn) && identical(fn[[1]], as.name("::"))) as.character(fn[[3]]) else if (is.name(fn)) as.character(fn)
      if (identical(nm, "showNotification")) {
        d <- e[["duration"]]
        if (!is.null(names(e)) && "duration" %in% names(e) && is.null(d)) found <<- c(found, f)
      }
      for (i in seq_along(e)) {
        walk(e[[i]], f)
      }
    } else if (is.pairlist(e) || is.expression(e)) {
      for (i in seq_along(e)) walk(e[[i]], f)
    }
  }
  src <- list.files(root, pattern = "[.]R$", full.names = TRUE)
  # (an installed package's R/ holds no sources, as under covr: nothing to read)
  skip_if(length(src) == 0L, "no R sources here")
  for (f in src) {
    for (e in parse(f, keep.source = FALSE)) walk(e, basename(f))
  }
  # (an AI send that ended is told once: its message stays until closed, 6-6-1-18-3)
  expect_identical(sort(found), c("ai_job_notice.R", "srv_study.R", "srv_study.R"))
})

test_that("#1185: step 4's RTF is the latest official run's, else the build's, else none", {
  d <- withr::local_tempdir()
  run <- file.path(d, "runs", "20261219_1000_all")
  dir.create(file.path(run, "output", "tfl"), recursive = TRUE)
  dir.create(file.path(d, "output", "tfl"), recursive = TRUE)
  file.create(file.path(run, "output", "tfl", c("t-1.rtf", "T-3.rtf")))
  file.create(file.path(d, "output", "tfl", "t-2.rtf"))
  local_mocked_bindings(.latest_ok = function(study, ids, ...) {
    data.frame(output_id = ids, path = ifelse(ids %in% c("T-1", "T-3"), run, NA_character_))
  })
  got <- .ai_list_rtf(d, c("T-1", "T-2", "T-3", "T-4"),
                      c("output/tfl/t-1.rtf", "output/tfl/t-2.rtf", NA, "output/tfl/t-4.rtf"))
  expect_identical(got, c(file.path(run, "output/tfl/t-1.rtf"), "output/tfl/t-2.rtf",
                          file.path(run, "output", "tfl", "T-3.rtf"), NA_character_))
  # an opener that fails: why, for the notice
  expect_match(.ai_open_file("x.rtf", function(f) stop("no viewer")), "no viewer")
  expect_null(.ai_open_file("x.rtf", function(f) invisible(f)))
})

test_that("step 4's differences: under a map with some entries changed, the others are said to be the same", {
  skip_if_not("tfl_arg_defs" %in% getNamespaceExports("tflspec"))
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"))
  saveRDS(getExportedValue("tflspec", "adsl"), file.path(d, "adam", "adsl.rds"))
  invisible(suppressMessages(tfl_ai_study_init(d, adam = "adam", study_id = "GCX")))
  dir.create(file.path(d, "ai", "spec", "outputs"), recursive = TRUE)
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
  head <- "spec_version: 3\nid: T-X-1\nkind: table\ntemplate:\n  name: tflspec_v1/t_by_visit\n  by: TRT01A\n  cells:\n"
  rows <- "    n: '{N}'\n    Mean (SD): '%s'\n    Median: '{median}'\n    Min, Max: '{min}, {max}'\n"
  writeLines(paste0(head, sprintf(rows, "{mean} ({sd})"), "content: []\n"), file.path(d, "spec", "outputs", "T-X-1.yml"))
  writeLines(paste0(head, sprintf(rows, "{mean}"), "content: []\n"), file.path(d, "ai", "spec", "outputs", "T-X-1.yml"))
  x <- .ai_adopt_diff(d, "T-X-1")
  # (one difference: the same-line is not one of the table's rows)
  expect_identical(x$where, "template.cells.Mean (SD)")
  same <- attr(x, "same")
  expect_identical(same$where, "template.cells")
  # (the names are the map's: "Min, Max" is one row, its comma is its own)
  expect_identical(strsplit(same$names, "\n", fixed = TRUE)[[1L]], c("n", "Median", "Min, Max"))
  expect_identical(.ai_same_line(same$where, same$names, tr),
                   "template.cells: The other 3 rows are the same: \"n\", \"Median\", \"Min, Max\"")
  expect_identical(.ai_same_line("w", "n", tr), "w: The other row is the same: \"n\"")
  expect_identical(.ai_same_line("w", paste(letters[1:6], collapse = "\n"), tr), "w: The other 6 rows are the same")
  # (rows taken away only: the others are still said)
  writeLines(paste0(head, "    n: '{N}'\n    Median: '{median}'\n", "content: []\n"), file.path(d, "ai", "spec", "outputs", "T-X-1.yml"))
  y <- .ai_adopt_diff(d, "T-X-1")
  expect_true(all(y$change == "removed"))
  expect_identical(strsplit(attr(y, "same")$names, "\n", fixed = TRUE)[[1L]], c("n", "Median"))
  # (nothing differs: no table, no line)
  file.copy(file.path(d, "spec", "outputs", "T-X-1.yml"), file.path(d, "ai", "spec", "outputs", "T-X-1.yml"), overwrite = TRUE)
  expect_null(.ai_adopt_diff(d, "T-X-1"))
})

test_that("6-4-1-7 with the map's equal entries: step 4's dialog says what the copy adds and what stays the same, each in its own line", {
  # (what the copy will write into a draft: its widths, the overall row's over_variables)
  expect_identical(.ai_adds_lines(list(overall = character(), widths = character()), tr), NULL)
  l <- .ai_adds_lines(list(overall = "T-14-3-1", widths = c("T-1", "T-2")), tr)
  expect_identical(l, c("Column widths (the usual proportions, the draft has none): T-1, T-2",
                        "over_variables = TRUE for the overall row, which needs it: T-14-3-1"))
  expect_identical(.ai_adds_lines(list(overall = "T-9", widths = character()), tr),
                   "over_variables = TRUE for the overall row, which needs it: T-9")
})
