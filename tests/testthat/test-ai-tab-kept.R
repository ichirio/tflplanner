# What the AI tab shows is what is kept and what is sent (6-2-3-4-4, 6-2-3-1):
# each test does a thing on the tab, writes, opens the study anew, and compares
# the screen, the study's files and the body of a request (to the stand-in).

skip_on_cran()
skip_if_quick()
skip_if_not_installed("haven")

# The tab of the study `id` of a new session: `code` with `ai` (what was said),
# `ticked()` (the datasets the page was told to tick) and `listed()` (the
# documents in the list)
tab <- function(id, code, env = parent.frame()) {
  d <- file.path(studies_root(), id)
  said <- character()
  told <- list()
  local_mocked_bindings(
    showNotification = function(ui, ...) {
      said <<- c(said, as.character(ui))
      "n"
    },
    updateCheckboxGroupInput = function(session, inputId, ..., selected = NULL) told[[inputId]] <<- selected,
    .package = "shiny")
  withr::local_options(tflplanner.ai_drafts = TRUE)
  shiny::testServer(server_for(id), {
    session$setInputs(`ai-study_mode` = "open", `ai-toc_path` = file.path(d, "docs", "onco_toc_shell.xlsx"),
                      `ai-adam_dir` = ai_adam, `ai-language` = "English", `ai-max_levels` = 15, `ai-agent_max_reads` = 3)
    n <- 0L
    press <- function(...) {
      n <<- n + 1L
      for (b in c(...)) do.call(session$setInputs, stats::setNames(list(n), paste0("ai-", b)))
    }
    html <- function() as.character(output$`ai-ref_list`$html)
    code(list(set = function(...) session$setInputs(...), press = press,
              said = function() paste(said, collapse = "\n"), ticked = function() told$datasets,
              listed = function() gsub("</?code>", "", unlist(regmatches(html(), gregexpr("<code>[^<]*</code>", html())))),
              take_off = function(name) {
                id <- sub("^data-id=\"(.*)\"$", "\\1", unlist(regmatches(html(), gregexpr("data-id=\"[^\"]*\"", html()))))
                session$setInputs(`ai-ref_remove` = list(id = id[basename(id) == name], n = 1))
              }))
  })
}
tab_study <- function(id, ...) {
  suppressMessages(.ai_new_study(id, ai_toc, "onco_toc_shell.xlsx", ai_adam, list(size = 1L, ...), series = test_series))$study$path
}
# The body of the study's first request, all its texts
tab_body <- function(d) {
  got <- NULL
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) {
    got <<- got %||% body
    api_reply("<questions></questions><summary>none</summary>")
  })
  try(suppressWarnings(suppressMessages(tfl_ai_api_run(d, requests = tfl_ai_requests(d)$request[1L], connection = "claude"))),
      silent = TRUE)
  texts <- function(x) if (is.list(x)) unlist(lapply(x, texts), use.names = FALSE) else if (is.character(x)) x
  paste(texts(got), collapse = "\n")
}
tab_sets <- function(d) sort(sub("^## ([A-Z0-9]+) .*$", "\\1", grep("^## AD", readLines(file.path(d, "ai", "adam_summary.md")), value = TRUE)))

test_that("a document taken off the list is not sent, added to the earlier requests or not, and stays off", {
  local_home()
  local_api_run_home()
  setup_tflplanner(studies_root = file.path(tflplanner_home(), "ws"), report_params = "minimal")
  f <- file.path(withr::local_tempdir(), c("sap-made-up.md", "guide-made-up.md"))
  writeLines("# SAP\nQKZSAP every subject once", f[1L])
  writeLines("# Guide\nQKZGUIDE", f[2L])
  d <- tab_study("DOC-1", docs = f)
  kept <- function() {
    list(sent = basename(.ai_agent_inputs_read(d)$docs), settings = basename(as.character(unlist(tfl_ai_prepare_settings(d)$docs))))
  }
  expect_identical(kept(), list(sent = basename(f), settings = basename(f)))
  expect_match(tab_body(d), "QKZSAP", fixed = TRUE)
  tab("DOC-1", function(ai) {
    expect_identical(ai$listed(), basename(f))
    ai$take_off("sap-made-up.md")
    ai$press("read")
    ai$set(`ai-add` = TRUE)
    # (its reports are asked for already: written again)
    ai$press("write", "write_overwrite")
    expect_match(ai$said(), "requests written in ai/requests", fixed = TRUE)
    expect_identical(ai$listed(), "guide-made-up.md")
  })
  expect_identical(kept(), list(sent = "guide-made-up.md", settings = "guide-made-up.md"))
  body <- tab_body(d)
  expect_match(body, "QKZGUIDE", fixed = TRUE)
  expect_no_match(body, "QKZSAP|sap-made-up")
  # opened anew: from step 1's own file, and from ai/prepare.yml
  tab("DOC-1", function(ai) expect_identical(ai$listed(), "guide-made-up.md"))
  unlink(file.path(d, "ai", "step1.yml"))
  tab("DOC-1", function(ai) {
    expect_identical(ai$listed(), "guide-made-up.md")
    # the last one off: none is sent
    ai$take_off("guide-made-up.md")
    ai$press("read")
    ai$set(`ai-add` = TRUE)
    ai$press("write", "write_overwrite")
  })
  expect_identical(kept(), list(sent = character(), settings = character()))
  expect_no_match(tab_body(d), "QKZ|made-up[.]md")
  tab("DOC-1", function(ai) expect_length(ai$listed(), 0L))
})

test_that("the datasets ticked are kept over writing and opening; none ticked: said, and no request written", {
  local_home()
  all <- c("ADAE", "ADLB", "ADRS", "ADSL", "ADTTE")
  d <- tab_study("DAT-1")
  tab("DAT-1", function(ai) {
    ai$press("read")
    expect_setequal(ai$ticked(), all)
    ai$set(`ai-datasets` = c("ADSL", "ADAE"), `ai-add` = FALSE)
    ai$press("write", "write_ok")
    expect_identical(tab_sets(d), c("ADAE", "ADSL"))
    # one ticked after the write is in the next
    ai$set(`ai-datasets` = c("ADSL", "ADAE", "ADLB"))
    ai$press("write", "write_ok")
    expect_identical(tab_sets(d), c("ADAE", "ADLB", "ADSL"))
    ai$set(`ai-datasets` = c("ADSL", "ADAE"))
    ai$press("write", "write_ok")
  })
  expect_identical(tab_sets(d), c("ADAE", "ADSL"))
  # opened, read and closed; opened again
  for (i in 1:3) tab("DAT-1", function(ai) {
    ai$press("read")
    expect_setequal(ai$ticked(), c("ADSL", "ADAE"))
    # (read twice: the choice stays)
    ai$press("read")
    expect_setequal(ai$ticked(), c("ADSL", "ADAE"))
  })
  # none: nothing is written, the study stays as it was
  state <- function() tools::md5sum(list.files(file.path(d, "ai", "requests"), full.names = TRUE))
  before <- state()
  tab("DAT-1", function(ai) {
    ai$press("read")
    ai$set(`ai-datasets` = c("ADSL", "ADAE"))
    ai$set(`ai-datasets` = NULL)
    for (add in c(TRUE, FALSE)) {
      ai$set(`ai-add` = add)
      ai$press("write", "write_ok")
    }
    expect_match(ai$said(), "No dataset is ticked", fixed = TRUE)
    expect_no_match(ai$said(), "requests written", fixed = TRUE)
  })
  expect_identical(state(), before)
  expect_identical(tab_sets(d), c("ADAE", "ADSL"))
  # all ticked again: all are sent, and all after opening
  tab("DAT-1", function(ai) {
    ai$press("read")
    ai$set(`ai-datasets` = c("ADSL", "ADAE"))
    ai$set(`ai-datasets` = all, `ai-add` = TRUE)
    ai$press("write", "write_overwrite")
  })
  expect_identical(tab_sets(d), all)
  tab("DAT-1", function(ai) {
    ai$press("read")
    expect_setequal(ai$ticked(), all)
  })
})

test_that("a report edited in the study says so and is not ticked; a draft written anew is", {
  local_home()
  d <- ai_study()
  for (id in c("T-14-1-1", "T-14-3-1", "T-14-2-1")) ai_draft(d, id)
  suppressMessages(tfl_ai_adopt(d))
  of_study <- function(id) file.path(d, "spec", "outputs", paste0(id, ".yml"))
  of_draft <- function(id) file.path(d, "ai", "spec", "outputs", paste0(id, ".yml"))
  edit <- function(f, label) {
    x <- readLines(f, encoding = "UTF-8")
    x[grep("^label:", x)] <- paste("label:", label)
    tflspec::.ai_write_text(x, f)
  }
  state <- function() {
    l <- .ai_list(d)
    st <- .ai_copy_state(l, .ai_adopt_plan(d, l$output_id))
    # (without the plan the list's own word says the same)
    expect_identical(.ai_copy_state(l, NULL), st)
    stats::setNames(st, l$output_id)[c("T-14-1-1", "T-14-2-1", "T-14-3-1")]
  }
  ver <- shiny::reactiveVal(0L)
  dialog <- table <- NULL
  local_mocked_bindings(showModal = function(ui, ...) dialog <<- as.character(ui), .package = "shiny")
  real <- DT::datatable
  local_mocked_bindings(datatable = function(data, ...) {
    table <<- data
    real(data, ...)
  }, .package = "DT")
  list_app <- function(input, output, session) {
    ai_list_server(input, output, session, function() d, ver, function(...) TRUE,
                   notify = function(...) NULL, guarded = function(x) x, t = function(x) x)
  }
  n_ticked <- function(output) sub("^.*>([0-9]+) ticked.*$", "\\1", as.character(output$list_ticked$html))
  shiny::testServer(list_app, {
    n <- function() n_ticked(output)
    expect_identical(unname(state()), rep("same", 3L))
    # a draft of a report not in the study: ticked, copied, edited there
    unlink(of_study("T-14-2-1"))
    ver(1L)
    session$flushReact()
    expect_identical(n(), "1")
    suppressMessages(tfl_ai_adopt(d, outputs = "T-14-2-1"))
    edit(of_study("T-14-2-1"), "My own words")
    edit(of_study("T-14-1-1"), "My own title")
    edit(of_draft("T-14-3-1"), "The AI wrote anew")
    expect_identical(unname(state()), c("changed", "changed", "replace"))
    expect_identical(tfl_ai_outputs(d)$adopted[match(c("T-14-1-1", "T-14-3-1"), tfl_ai_outputs(d)$output_id)],
                     c("yes, changed in the study", "yes, draft newer"))
    # (its tick was for the draft: gone)
    ver(2L)
    session$flushReact()
    expect_identical(n(), "0")
  })
  # opened anew: the draft written anew is ticked, the two reports edited are not
  shiny::testServer(list_app, {
    expect_identical(n_ticked(output), "1")
    # their drafts written anew too: still the person's files
    edit(of_draft("T-14-1-1"), "The AI wrote this anew")
    expect_identical(unname(state()[1L]), "changed")
    ver(3L)
    session$flushReact()
    expect_identical(n_ticked(output), "1")
    output$list_table
    expect_identical(sum(table[["Adopted (adopted)"]] == "Changed in the study (copying overwrites it)"), 2L)
    # ticked by hand: the dialog names it among those overwritten
    session$setInputs(ck_toggle = list(id = "T-14-1-1", on = TRUE))
    session$setInputs(adopt = 1)
    expect_match(dialog, "In the study already (2): ", fixed = TRUE)
    expect_match(dialog, "My own title", fixed = TRUE)
  })
  expect_match(paste(readLines(of_study("T-14-1-1")), collapse = "\n"), "My own title", fixed = TRUE)
  # a file of the study's own, never copied from a draft
  log <- .ai_adopted_read(d)
  tflspec::.csv_write(log[log$output_id != "T-14-1-1", ], .ai_adopted_file(d))
  expect_identical(unname(.ai_copy_state(l <- .ai_list(d), .ai_adopt_plan(d, l$output_id))[l$output_id == "T-14-1-1"]), "changed")
})

test_that("requests of another workbook: the dialog says how many go, and all are kept in ai/.backup/ first", {
  local_home()
  local_api_run_home()
  setup_tflplanner(studies_root = file.path(tflplanner_home(), "ws"), report_params = "minimal")
  d <- tab_study("REQ-1")
  # (another workbook's request, added before; a person's word in one of this one's)
  rq <- function(...) file.path(d, "ai", "requests", ...)
  cx <- readRDS(rq("_contexts.rds"))
  first <- names(cx)[1L]
  cx$`other-1` <- cx[[1L]]
  cx$`other-1`$ids <- "T-99-1"
  saveRDS(cx, rq("_contexts.rds"))
  writeLines("# another workbook's QKZOTHER", rq("other-1.md"))
  cat("QKZMINE\n", file = rq(paste0(first, ".md")), append = TRUE)
  before <- lapply(stats::setNames(nm = list.files(rq(), "[.]md$")), function(f) readLines(rq(f)))
  expect_true("other-1" %in% tfl_ai_requests(d)$request)
  dialog <- NULL
  local_mocked_bindings(showModal = function(ui, ...) dialog <<- as.character(ui), .package = "shiny")
  tab("REQ-1", function(ai) {
    ai$press("read")
    ai$set(`ai-add` = FALSE)
    ai$press("write")
    expect_match(dialog, "1 of them ask for reports that are not in this workbook, and go: other-1", fixed = TRUE)
    expect_match(dialog, "kept in ai/.backup/", fixed = TRUE)
    expect_true(file.exists(rq("other-1.md")))
    ai$press("write_ok")
  })
  expect_false("other-1" %in% tfl_ai_requests(d)$request)
  expect_false(file.exists(rq("other-1.md")))
  # (all of them in one folder; a file a person edited has a copy of its own besides)
  kept <- dirname(list.files(file.path(d, "ai", ".backup"), "^index[.]md$", recursive = TRUE, full.names = TRUE))
  expect_length(kept, 1L)
  expect_identical(lapply(stats::setNames(nm = list.files(kept)), function(f) readLines(file.path(kept, f))), before)
  # neither sent nor named to an agent
  expect_no_match(tab_body(d), "QKZOTHER|QKZMINE|other-1")
  now <- list.files(file.path(d, "ai"), "[.]md$", recursive = TRUE, full.names = TRUE)
  expect_false(any(grepl("QKZ|other-1", unlist(lapply(now, readLines, warn = FALSE)))))
  # none of another workbook: the dialog has no such line
  tab("REQ-1", function(ai) {
    ai$press("read")
    ai$set(`ai-add` = FALSE)
    ai$press("write")
    expect_no_match(dialog, "not in this workbook", fixed = TRUE)
  })
})

test_that("the study's connection is cleared by \"(choose)\"; what a send uses is what the select shows", {
  local_home()
  local_api_run_home()
  setup_tflplanner(studies_root = file.path(tflplanner_home(), "ws"), report_params = "minimal")
  d <- ai_study()
  tfl_ai_api_connection_save("made-up", "anthropic")
  file <- function() yaml::read_yaml(file.path(d, "study.yml"))
  uses <- function() tryCatch(tfl_ai_api_study_connection(d)$name, error = function(e) "none")
  was <- file()
  shown <- NULL
  local_mocked_bindings(updateSelectInput = function(session, inputId, ..., selected = NULL) {
    if (identical(inputId, "conn_study")) shown <<- selected
  }, .package = "shiny")
  withr::local_options(tflplanner.ai_drafts = TRUE)
  open <- function(code) shiny::testServer(server_for("XYZ-1"), {
    # (the page's own first value, before the study's is shown)
    session$setInputs(`ai-conn_study` = "")
    code(function(v) session$setInputs(`ai-conn_study` = v), session)
  })
  open(function(choose, session) {
    choose("claude")
    expect_identical(c(shown, uses()), c("claude", "claude"))
  })
  # opened anew: the empty select of a new page takes nothing away
  open(function(choose, session) {
    expect_identical(c(shown, uses()), c("claude", "claude"))
    choose("claude")
    choose("made-up")
    expect_identical(c(shown, uses()), c("made-up", "made-up"))
    choose("")
    expect_identical(c(shown, uses()), c("", "none"))
  })
  expect_identical(file(), was)
  open(function(choose, session) expect_identical(c(shown, uses()), c("", "none")))
  # a connection that is not among the person's: kept, as the note says
  tfl_ai_api_study_connection_set(d, "made-up")
  open(function(choose, session) {
    choose("made-up")
    # (deleted on the tab: the select goes empty by itself)
    session$setInputs(`ai-conn_pick` = "made-up")
    session$setInputs(`ai-conn_delete_ok` = 1)
    expect_identical(shown, "")
    choose("")
    expect_identical(file()$ai$connection, "made-up")
  })
  tfl_ai_api_study_connection_set(d, NULL)
  expect_identical(file(), was)
  expect_error(tfl_ai_api_study_connection_set(d, ""), "or NULL for none", fixed = TRUE)
})
