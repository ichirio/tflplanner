# The requests ticked in step 2's send card (6-1-4-1, 6-1-4-5;
# R/ai_api_jobs_ui.R).  Nothing is sent: the start of a job is a stand-in.

pick_server <- function(dir) {
  function(input, output, session) {
    session$userData$jobs <- ai_api_jobs_server(input, output, session, path = function() dir, t = identity)
  }
}
pick_study <- function(env = parent.frame()) {
  local_api_run_home(env)
  d <- api_study(env)
  tfl_ai_api_study_connection_set(d, "claude")
  d
}

test_that("6-1-4-1, 6-1-4-5: every request is ticked at the start; the ticked ones go, the dialog names their number", {
  local_home()
  d <- pick_study()
  all <- tfl_ai_requests(d)$request
  expect_gt(length(all), 1L)
  sent <- list()
  dialog <- character()
  local_mocked_bindings(tfl_ai_api_start = function(study_dir, requests = NULL, rest = FALSE, ...) {
    sent[[length(sent) + 1L]] <<- list(requests = requests, rest = rest)
    invisible(NULL)
  })
  local_mocked_bindings(showModal = function(ui, session = NULL) dialog <<- as.character(ui), .package = "shiny")
  shiny::testServer(pick_server(d), {
    h <- as.character(output$api_jobs$html)
    expect_identical(lengths(regmatches(h, gregexpr("checked=\"checked\"", h))), length(all))
    # nothing touched: all go, as one call without `requests`
    session$setInputs(api_send = 1L)
    expect_match(dialog, sprintf("Requests: %d<", length(all)))
    session$setInputs(api_send_go = 1L)
    expect_identical(sent[[1L]], list(requests = NULL, rest = FALSE))
    # one request alone
    session$setInputs(api_pick = all)
    session$setInputs(api_pick = all[2L])
    session$setInputs(api_send = 2L)
    expect_match(dialog, sprintf("Requests: 1 of %d (%s)", length(all), all[2L]), fixed = TRUE)
    # (what the dialog said goes, also when a tick changes behind it)
    session$setInputs(api_pick = all[1L])
    session$setInputs(api_send_go = 2L)
    expect_identical(sent[[2L]], list(requests = all[2L], rest = FALSE))
    # none ticked: no dialog, nothing goes
    dialog <- "none"
    session$setInputs(api_pick = NULL)
    session$setInputs(api_send = 3L)
    session$setInputs(api_send_go = 3L)
    expect_identical(dialog, "none")
    expect_length(sent, 2L)
  })
})

test_that("6-1-4-1: the card drawn again keeps the ticks; another study starts with all", {
  local_home()
  d <- pick_study()
  all <- tfl_ai_requests(d)$request
  can <- .ai_jobs_can(d, NULL, identity, off = all[1L])
  expect_identical(can$pick, all[-1L])
  h <- as.character(.ai_jobs_pick(can, shiny::NS("ai"), identity))
  expect_identical(lengths(regmatches(h, gregexpr("checked=\"checked\"", h))), length(all) - 1L)
  # none ticked: the button is off, and the line says why
  can <- .ai_jobs_can(d, NULL, identity, off = all)
  expect_match(as.character(.ai_jobs_buttons(can, shiny::NS("ai"), identity)), "disabled", fixed = TRUE)
  expect_no_match(as.character(.ai_jobs_pick(can, shiny::NS("ai"), identity)), "hidden", fixed = TRUE)
  # (no request written: nothing to tick)
  expect_null(.ai_jobs_pick(list(n = 0L), shiny::NS("ai"), identity))
})

test_that("6-1-4-5: the dialog for some of the requests, sent before too", {
  can <- list(n = 6L, conn = list(name = "claude", model = "m-1"), before = TRUE, rest = "r-1", pick = c("r-2", "r-3"))
  h <- as.character(.ai_jobs_modal(can, FALSE, identity, identity))
  expect_match(h, "Requests: 2 of 6 (r-2, r-3)", fixed = TRUE)
  expect_match(h, "A request that was sent before is sent once more. It costs once more.", fixed = TRUE)
  expect_no_match(h, "Every request", fixed = TRUE)
  # the rest is the last send's, whatever is ticked
  expect_match(as.character(.ai_jobs_modal(can, TRUE, identity, identity)), "Requests: 1<")
})
