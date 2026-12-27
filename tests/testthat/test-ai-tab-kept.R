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
