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
  own <- function(r, on) stats::setNames(rep(list(list(on = on, state = "new")), length(r)), r)
  can <- .ai_jobs_can(d, NULL, identity, own(all[1L], FALSE))
  expect_identical(can$pick, all[-1L])
  h <- as.character(.ai_jobs_pick(can, shiny::NS("ai"), identity))
  expect_identical(lengths(regmatches(h, gregexpr("checked=\"checked\"", h))), length(all) - 1L)
  # none ticked: the button is off, and the line says why
  can <- .ai_jobs_can(d, NULL, identity, own(all, FALSE))
  h <- as.character(.ai_jobs_buttons(can, shiny::NS("ai"), identity))
  expect_match(h, "disabled", fixed = TRUE)
  expect_match(h, "No request is ticked.", fixed = TRUE)
  expect_no_match(h, "hidden", fixed = TRUE)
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
  expect_match(as.character(.ai_jobs_modal(can, TRUE, identity, identity)), "Requests: 1 (r-1)", fixed = TRUE)
})

# A study with six requests, and jobs of them as their files stand: `done`
# those with an answer, `sent` all of the job's
rest_study <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  writeLines("study_id: DMY-001", file.path(d, "study.yml"))
  dir.create(file.path(d, "ai", "requests"), recursive = TRUE)
  rest_write(d, paste0("r-", 1:6))
  d
}
rest_write <- function(d, ids, text = "as first written") {
  saveRDS(stats::setNames(lapply(paste0("r-", 1:6), function(r) list(ids = paste0("T-", r), context = list(task = "table"))),
                          paste0("r-", 1:6)), file.path(d, "ai", "requests", "_contexts.rds"))
  for (r in ids) writeLines(c(r, text), file.path(d, "ai", "requests", paste0(r, ".md")))
}
rest_job <- function(d, job, sent, done, state = "cancelled", md5 = TRUE) {
  log <- file.path(d, "ai", "api", "logs", job)
  dir.create(log, recursive = TRUE)
  st <- list(job = job, state = state, started = "2026-12-25 10:00:00", ended = "2026-12-25 10:05:00", N = length(sent), requests = sent)
  if (md5) st$request_md5 <- as.list(.ai_api_request_md5(d, tfl_ai_requests(d))[sent])
  .ai_api_job_write(log, .ai_api_job_fill(st, ifelse(sent %in% done, "ok", NA)))
}

test_that("6-6-1-17: the rest stays until it is sent: six, stopped after two, one sent on its own: three are left, also in an app opened again", {
  local_home()
  local_api_run_home()
  d <- rest_study()
  r <- paste0("r-", 1:6)
  rest_job(d, "20261225-100000", r, r[1:2])
  expect_identical(.ai_api_left(d), r[3:6])
  # one on its own, with its answer: it drops out, the others stay
  rest_job(d, "20261225-110000", "r-5", "r-5", state = "done")
  expect_identical(.ai_api_left(d), c("r-3", "r-4", "r-6"))
  tfl_ai_api_study_connection_set(d, "claude")
  for (opened in 1:2) {
    shiny::testServer(pick_server(d), {
      h <- as.character(output$api_jobs$html)
      expect_match(h, "Send the rest (rest = TRUE)", fixed = TRUE)
      expect_match(h, "No answer yet: r-3, r-4, r-6", fixed = TRUE)
    })
  }
  # what a script sends is the same
  local_mocked_bindings(.ai_api_job_spawn = function(log, study_dir) list(get_pid = function() NA_integer_),
                        .record_run = function(...) NULL, .ai_api_first_bodies = function(...) list(), .ai_kit_remake = function(...) NULL,
                        .ai_api_estimate = function(...) data.frame(tokens = 1L),
                        # (this study is its requests only)
                        .ai_subject_ids = function(...) list(subject = character(), all = character(), n = 1L, unread = character()))
  j <- suppressMessages(tfl_ai_api_start(d, rest = TRUE))
  expect_identical(j$requests, c("r-3", "r-4", "r-6"))
})

test_that("6-6-1-17: what ends a rest: its answer, a send of every request, a request written anew; one stopped on its own is left again", {
  local_home()
  d <- rest_study()
  r <- paste0("r-", 1:6)
  rest_job(d, "20261225-100000", r, r[1:2])
  # sent on its own and stopped, or had its answer before: left
  rest_job(d, "20261225-110000", c("r-1", "r-5"), character())
  expect_identical(.ai_api_left(d), r[c(1, 3:6)])
  # step 1 writes two of them anew: with another text no rest any more, with the same text still one
  rest_write(d, "r-3", "another text")
  rest_write(d, "r-4")
  expect_identical(.ai_api_left(d), c("r-1", "r-4", "r-5", "r-6"))
  # a send of every request: only what it leaves
  rest_job(d, "20261225-120000", r, r[-6L])
  expect_identical(.ai_api_left(d), "r-6")
  rest_job(d, "20261225-130000", r, r, state = "done")
  expect_length(.ai_api_left(d), 0L)
})

test_that("6-6-1-17: a job.json without the texts' checksums (0.0.2.9286.5): the last send's rest, as that version had it", {
  local_home()
  local_api_run_home()
  d <- rest_study()
  tfl_ai_api_study_connection_set(d, "claude")
  log <- file.path(d, "ai", "api", "logs", "20261225-100000")
  dir.create(log, recursive = TRUE)
  writeLines('{
  "job": "20261225-100000", "study_id": "DMY-001", "state": "cancelled",
  "started": "2026-12-25 10:00:00", "ended": "2026-12-25 10:05:00", "N": 6,
  "requests": ["r-1", "r-2", "r-3", "r-4", "r-5", "r-6"], "after": null, "connection": "claude", "input_tokens": 60000,
  "status": {"r-1": "ok", "r-2": "warning", "r-3": "stopped", "r-4": null, "r-5": null, "r-6": null},
  "n": 3, "counts": {"ok": 1, "warning": 1, "could_not_fix": 0, "stopped": 1}, "questions": 0, "cost_usd": 0.42,
  "current": null, "pid": 4242, "created": "1798160400"
}', file.path(log, "job.json"))
  expect_identical(.ai_api_left(d), paste0("r-", 3:6))
  shiny::testServer(pick_server(d), {
    expect_match(as.character(output$api_jobs$html), "No answer yet: r-3, r-4, r-5, r-6", fixed = TRUE)
  })
  # a send with this version after it: what the older one left cannot be told from requests written anew, so it is no rest
  rest_job(d, "20261225-110000", c("r-5", "r-6"), "r-5")
  expect_identical(.ai_api_left(d), "r-6")
})

test_that("6-6-1-17: a request answered or left, then written anew with another text, stands as not sent yet in the send card's list", {
  local_home()
  local_api_run_home()
  d <- rest_study()
  tfl_ai_api_study_connection_set(d, "claude")
  said <- function() {
    shiny::testServer(pick_server(d), h <<- as.character(output$api_jobs$html))
    x <- regmatches(h, gregexpr("value=\"r-[0-9]\"[^>]*>.*?</tr>", gsub("\n", " ", h), perl = TRUE))[[1L]]
    stats::setNames(trimws(gsub("\\s+", " ", gsub("<[^>]*>", " ", sub("^[^>]*>", "", x)))), substr(x, 8L, 10L))
  }
  h <- NULL
  expect_match(said()[["r-1"]], "not sent yet$")
  rest_job(d, "20261225-100000", paste0("r-", 1:6), c("r-1", "r-2"))
  x <- said()
  expect_match(x[["r-1"]], "OK$")
  expect_match(x[["r-3"]], "no answer yet$")
  rest_write(d, c("r-1", "r-3"), "another text")
  x <- said()
  for (r in c("r-1", "r-3")) expect_match(x[[r]], "not sent yet$", info = r)
  expect_match(x[["r-2"]], "OK$")
  expect_match(x[["r-4"]], "no answer yet$")
  expect_match(h, "No answer yet: r-4, r-5, r-6", fixed = TRUE)
  # sent as it is written now: its new answer
  rest_job(d, "20261225-110000", "r-1", "r-1", state = "done")
  expect_match(said()[["r-1"]], "OK$")
  # an older version's job, without the texts' checksums: its answer is none once the request is written anew
  d <- rest_study()
  rest_job(d, "20261225-100000", paste0("r-", 1:6), paste0("r-", 1:6), md5 = FALSE)
  Sys.setFileTime(file.path(d, "ai", "requests", paste0("r-", 1:6, ".md")), as.POSIXct("2026-12-25 09:00:00"))
  Sys.setFileTime(file.path(d, "ai", "requests", "r-2.md"), as.POSIXct("2026-12-25 11:00:00"))
  expect_identical(unname(.ai_api_request_states(d)), c("ok", "new", "ok", "ok", "ok", "ok"))
})

test_that("6-6-1-16-3: a press while another send has just started opens no dialog, though the card does not show it yet", {
  local_home()
  local_api_run_home()
  d <- rest_study()
  tfl_ai_api_study_connection_set(d, "claude")
  rest_job(d, "20261225-100000", paste0("r-", 1:6), "r-1")
  opened <- 0L
  local_mocked_bindings(showModal = function(ui, session = NULL) opened <<- opened + 1L, .package = "shiny")
  shiny::testServer(pick_server(d), {
    invisible(output$api_jobs)
    session$setInputs(api_rest = 1L)
    expect_identical(opened, 1L)
    # (a job of this R's process: alive)
    log <- file.path(d, "ai", "api", "logs", "20261225-110000")
    dir.create(log)
    .ai_api_job_write(log, .ai_api_job_fill(list(job = basename(log), state = "running", N = 1L, requests = "r-2", pid = Sys.getpid(),
                                                 created = format(.proc_created(Sys.getpid()), digits = 15)), NA))
    session$setInputs(api_rest = 2L, api_send = 1L)
    expect_identical(opened, 1L)
  })
})

test_that("6-1-4-1-1: ticked are the requests without an answer; one answered loses its tick, \"could not be fixed\" too", {
  # (each kind of state; the user's own tick holds while the request stands as it did)
  state <- c(a = "new", b = "open", c = "ok", d = "warning", e = "could_not_fix")
  expect_identical(.ai_jobs_ticked(state), c(TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_identical(.ai_jobs_ticked(state, list(a = list(on = FALSE, state = "new"), c = list(on = TRUE, state = "ok"),
                                               d = list(on = TRUE, state = "new"))),
                   c(FALSE, TRUE, TRUE, FALSE, FALSE))
  local_home()
  local_api_run_home()
  d <- rest_study()
  tfl_ai_api_study_connection_set(d, "claude")
  r <- paste0("r-", 1:6)
  h <- NULL
  ticked <- function() {
    x <- regmatches(h, gregexpr("<input[^>]*checked=\"checked\"[^>]*>", h))[[1L]]
    sub(".*value=\"([^\"]*)\".*", "\\1", x)
  }
  # the card as an app just opened shows it
  opened <- function() {
    shiny::testServer(pick_server(d), h <<- as.character(output$api_jobs$html))
    ticked()
  }
  expect_identical(opened(), r)
  # broken off after two answers, one of them an error the mend did not take away
  rest_job(d, "20261225-100000", r, r[1:2])
  log <- file.path(d, "ai", "api", "logs", "20261225-100000")
  st <- .ai_api_job_read(log)
  .ai_api_job_write(log, .ai_api_job_fill(st, c("ok", "could_not_fix", rep(NA, 4L))))
  expect_identical(opened(), r[3:6])
  # one written anew is ticked again
  rest_write(d, "r-1", "another text")
  expect_identical(opened(), r[c(1L, 3:6)])
  # all answered: none ticked, the button is off and says what to do
  rest_job(d, "20261225-110000", r[-2L], r[-2L], state = "done")
  expect_length(opened(), 0L)
  expect_match(h, "<button(?=[^>]*api_send\")[^>]* disabled", perl = TRUE)
  expect_match(h, "Every request has its answer. Tick the ones to send once more.", fixed = TRUE)
  expect_no_match(h, "No request is ticked.", fixed = TRUE)
})

test_that("6-1-4-1-1: an answered request the user ticks anew goes, and its tick is gone when the next answer is there", {
  local_home()
  local_api_run_home()
  d <- rest_study()
  tfl_ai_api_study_connection_set(d, "claude")
  r <- paste0("r-", 1:6)
  rest_job(d, "20261225-100000", r, r, state = "done")
  sent <- list()
  local_mocked_bindings(tfl_ai_api_start = function(study_dir, requests = NULL, rest = FALSE, ...) {
    sent[[length(sent) + 1L]] <<- requests
    rest_job(d, sprintf("20261225-11000%d", length(sent)), requests, requests, state = "done")
  })
  local_mocked_bindings(showModal = function(ui, session = NULL) NULL, .package = "shiny")
  shiny::testServer(pick_server(d), {
    n <- function() lengths(regmatches(output$api_jobs$html, gregexpr("checked=\"checked\"", output$api_jobs$html)))
    expect_identical(n(), 0L)
    session$setInputs(api_pick = NULL)
    session$setInputs(api_send = 1L)
    session$setInputs(api_send_go = 1L)
    expect_length(sent, 0L)
    session$setInputs(api_pick = "r-2")
    session$setInputs(api_send = 2L)
    session$setInputs(api_send_go = 2L)
    expect_identical(sent, list("r-2"))
    # answered once more: the same state as before, and still no tick left over
    expect_identical(n(), 0L)
    session$setInputs(api_send = 3L)
    session$setInputs(api_send_go = 3L)
    expect_length(sent, 1L)
  })
})

test_that("6-1-4-1: the requests stand one a line, with their reports and their state in columns of their own", {
  can <- list(n = 2L, pick = "r-1", all = data.frame(request = c("r-1", "r-2"), outputs = c("T-1, T-2", "T-3")),
              state = c(`r-1` = "new", `r-2` = "could_not_fix"))
  h <- gsub("\\s+", " ", as.character(.ai_jobs_pick(can, shiny::NS("ai"), identity)))
  expect_identical(lengths(regmatches(h, gregexpr("<tr>", h, fixed = TRUE))), 3L)
  # (shiny's container is 300 px wide: the states would be cut off)
  expect_no_match(h, "shiny-input-container", fixed = TRUE)
  expect_match(h, "r-2</label> </td> <td class=\"text-muted\">T-3</td> <td> <span[^>]*>ERROR remains: go on in step 3</span>")
})

test_that("6-5-1-8: a request left unmended says the draft's state: WARNING (no program yet) where its drafts read, ERROR where one cannot be copied", {
  can <- list(n = 3L, pick = character(), all = data.frame(request = c("r-1", "r-2", "r-3"), outputs = c("T-1", "T-2", "T-3")),
              state = c(`r-1` = "could_not_fix", `r-2` = "could_not_fix", `r-3` = "ok"),
              nofix = c(`r-1` = "warn", `r-2` = "error"))
  h <- gsub("\\s+", " ", as.character(.ai_jobs_pick(can, shiny::NS("ai"), identity)))
  expect_match(h, "r-1</label> </td> <td class=\"text-muted\">T-1</td> <td> <span[^>]*>WARNING \\(no program yet\\): go on in step 3</span>")
  expect_match(h, "r-2</label> </td> <td class=\"text-muted\">T-2</td> <td> <span[^>]*>ERROR remains: go on in step 3</span>")
})
