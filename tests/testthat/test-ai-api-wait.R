# A send that waits for the network or new keys (R/ai_api_wait.R; spec 6-6-1-17-1
# to 6-6-1-17-6, 6-6-1-13-1).  The transport is a script of outcomes, the clock
# and the sleep are the options tflplanner.ai_api_now and tflplanner.ai_api_sleep
# (a test jumps hours at once).  No request leaves the PC; the key is fictional.

# The clock: starts at one moment, a sleep moves it; `hook` runs at each sleep
wait_clock <- function(hook = NULL, env = parent.frame()) {
  clock <- new.env()
  clock$t <- as.POSIXct("2026-12-26 22:00:00")
  clock$sleeps <- numeric()
  withr::local_options(
    tflplanner.ai_api_now = function() clock$t,
    tflplanner.ai_api_sleep = function(s) {
      clock$sleeps <- c(clock$sleeps, s)
      clock$t <- clock$t + s
      if (is.function(hook)) hook(clock)
    }, .local_envir = env)
  clock
}

# A job's context: what the process's on_wait writes, kept here
wait_job <- function(d, env = parent.frame()) {
  job <- new.env()
  job$waits <- list()
  withr::local_options(tflplanner.ai_api_job = list(
    log_dir = .ai_api_log_dir(d),
    on_wait = function(w, resent) job$waits[[length(job$waits) + 1L]] <- list(w = w, resent = resent)),
    .local_envir = env)
  job
}

# The transport: `steps` one outcome per call of the Messages API ("ok" the next
# reply of the request, "net" no network, "timeout", "expired" the AWS keys), the
# last one for ever when `steps` has run out (`repeat_last`)
steps_transport <- function(steps, replies, repeat_last = FALSE, env = parent.frame()) {
  seen <- new.env()
  seen$calls <- 0L
  seen$n <- list()
  withr::local_options(tflplanner.ai_api_transport = function(connection, body) {
    if (identical(connection$call, "count_tokens")) return(list(status = 200L, body = list(input_tokens = 100L)))
    seen$calls <- seen$calls + 1L
    st <- if (seen$calls <= length(steps)) steps[[seen$calls]] else if (repeat_last) steps[[length(steps)]] else "ok"
    u1 <- body$messages[[1L]]$content[[1L]]$text
    req <- sub("^.*This run's batch is this one request: ([^ ]+)[.] .*$", "\\1", u1)
    switch(st,
           net = list(status = NA_integer_, error = "Could not connect to server"),
           net_late = list(status = NA_integer_, error = "Recv failure: Connection reset by peer"),
           timeout = list(status = NA_integer_, timeout = TRUE, error = "Timeout was reached"),
           expired = list(status = 403L, body = list(message = "The security token included in the request is expired",
                                                     `__type` = "ExpiredTokenException")),
           ok = {
             k <- (seen$n[[req]] %||% 0L) + 1L
             seen$n[[req]] <- k
             r <- replies[[req]]
             r[[min(k, length(r))]]
           })
  }, .local_envir = env)
  seen
}

wait_replies <- function() {
  list(`demographics-1` = list(api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]]))),
       `ae-1` = list(api_reply(draft_reply("T-14-3-1", api_study_cache$good[["T-14-3-1"]]))))
}

run2 <- function(d, conn = "claude") {
  msgs <- character()
  res <- withCallingHandlers(
    tfl_ai_api_run(d, requests = c("demographics-1", "ae-1"), connection = conn),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  list(res = res, msgs = msgs)
}

local_aws_wait_home <- function(env = parent.frame()) {
  withr::local_options(tflplanner.home = withr::local_tempdir(.local_envir = env), .local_envir = env)
  withr::local_envvar(c(AWS_ACCESS_KEY_ID = "AKIAFICTIONAL0000TEST", AWS_SECRET_ACCESS_KEY = "fictional-secret-0000",
                        AWS_SESSION_TOKEN = "fictional-token-0000", ANTHROPIC_API_KEY = NA), .local_envir = env)
  testthat::local_mocked_bindings(.ai_api_keyring_get = function(name) NULL, .env = env)
  tfl_ai_api_connection_save("aws", "bedrock_runtime", model = "jp.anthropic.claude-sonnet-5-5",
                             region = "ap-northeast-1", auth = "sigv4")
}

test_that("6-6-1-17-1, 6-6-1-17-2, 6-6-1-17-3: with a reply before, no network does not fail the request: it waits a minute at a time, the checks of what came go on, the round is sent again and counted", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  job <- wait_job(d)
  first_check <- NULL
  clock <- wait_clock(function(clock) {
    # (the first request's draft was written and checked before this wait)
    if (is.null(first_check)) first_check <<- file.exists(file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml"))
  })
  seen <- steps_transport(c("ok", "net", "net", "ok"), wait_replies())
  r <- run2(d)
  expect_identical(r$res$status, c("ok", "ok"))
  # two looks, a minute each, and the same body sent three times in all
  expect_identical(clock$sleeps, c(60, 60))
  expect_identical(seen$calls, 4L)
  expect_true(first_check)
  # job.json's waiting: set at each look (what for, since when), then cleared; the count of rounds sent again
  w <- Filter(function(x) !is.null(x$w), job$waits)
  expect_length(w, 2L)
  expect_identical(w[[1L]]$w$kind, "network")
  expect_identical(w[[1L]]$w$since, "2026-12-26 22:00:00")
  last <- job$waits[[length(job$waits)]]
  expect_null(last$w)
  # (no connection at all: the first send never went out, so nothing is billed twice: not counted)
  expect_identical(last$resent, 0L)
  # said once when the wait starts, once when it ends with how long: nothing every minute
  expect_identical(sum(grepl("Waiting for the network (since 2026-12-26 22:00)", r$msgs, fixed = TRUE)), 1L)
  expect_identical(sum(grepl("Waited 2 min for the network. Round 1 was sent again (the first send never went out", r$msgs, fixed = TRUE)), 1L)
  expect_false(any(grepl("may be billed twice", r$msgs, fixed = TRUE)))
})

test_that("6-6-1-17-3: a send that may have reached the service (a connection that broke, a time-out) counts the round sent again once for the whole wait, however many minutes it took", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  job <- wait_job(d)
  clock <- wait_clock()
  steps_transport(c("ok", "net_late", "net", "net", "net", "net", "ok"), wait_replies())
  r <- run2(d)
  expect_identical(r$res$status, c("ok", "ok"))
  expect_identical(length(clock$sleeps), 5L)
  last <- job$waits[[length(job$waits)]]
  expect_identical(last$resent, 1L)
  expect_identical(sum(grepl("may be billed twice", r$msgs, fixed = TRUE)), 1L)
  expect_identical(sum(grepl("Waited 5 min for the network. Round 1 was sent again: the first send may have reached", r$msgs, fixed = TRUE)), 1L)
  # keys refused as expired never reached the service: not counted
  d2 <- api_study()
  local_aws_wait_home()
  job2 <- wait_job(d2)
  wait_clock()
  steps_transport(c("ok", "expired", "expired", "ok"), wait_replies())
  r2 <- run2(d2, "aws")
  expect_identical(job2$waits[[length(job2$waits)]]$resent, 0L)
  expect_false(any(grepl("may be billed twice", r2$msgs, fixed = TRUE)))
})

test_that("6-6-1-17-5: two outages in one job are two waits, each with its own 24 hours", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  wait_job(d)
  # each outage lasts 23 hours and one look; together 46 hours
  clock <- wait_clock(function(clock) clock$t <- clock$t + 23 * 3600)
  replies <- wait_replies()
  replies[["demographics-1"]] <- list(api_reply(draft_reply("T-14-1-1", bad_yml("T-14-1-1"))),
                                      api_reply(draft_reply("T-14-1-1", api_study_cache$good[["T-14-1-1"]])))
  steps_transport(c("ok", "net", "ok", "net", "ok"), replies)
  r <- run2(d)
  expect_identical(r$res$status, c("ok", "ok"))
  expect_identical(length(clock$sleeps), 2L)
  expect_gt(as.numeric(difftime(clock$t, as.POSIXct("2026-12-26 22:00:00"), units = "hours")), 24)
  expect_identical(sum(grepl("^  Waiting for the network", r$msgs)), 2L)
})

test_that("6-6-1-17-2: stopping (中止) while it waits ends the send: what was received stays, the rest is stopped", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  wait_job(d)
  wait_clock(function(clock) rlang::interrupt())
  steps_transport(c("ok", "net"), wait_replies(), repeat_last = TRUE)
  r <- run2(d)
  expect_identical(r$res$status[[1L]], "ok")
  expect_identical(r$res$status[[2L]], "stopped")
  expect_true(file.exists(file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")))
  expect_true(any(grepl("Stopped (interrupt)", r$msgs, fixed = TRUE)))
})

test_that("6-6-1-17-4: a job that has had no reply yet fails at once: no waiting", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  job <- wait_job(d)
  clock <- wait_clock()
  seen <- steps_transport(c("net"), wait_replies(), repeat_last = TRUE)
  r <- run2(d)
  expect_identical(r$res$status[[1L]], "stopped")
  expect_match(r$res$reason[[1L]], "no network", fixed = TRUE)
  expect_identical(clock$sleeps, numeric())
  expect_length(job$waits, 0L)
  # (the second request is tried once, as before: nothing came back yet either)
  expect_identical(seen$calls, 2L)
})

test_that("6-6-1-17-4, 6-6-1-13-1: keys expired from the start: the job fails at once, with the sentence on new keys", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_aws_wait_home()
  wait_job(d)
  clock <- wait_clock()
  seen <- steps_transport(c("expired"), wait_replies(), repeat_last = TRUE)
  r <- run2(d, "aws")
  expect_identical(r$res$status, c("stopped", "stopped"))
  expect_match(r$res$reason[[1L]], "the AWS keys have expired", fixed = TRUE)
  expect_identical(clock$sleeps, numeric())
  expect_identical(seen$calls, 1L)
})

test_that("6-6-1-13-1, 6-6-1-17-1: keys that expire while the job runs: it waits for new ones and goes on by itself", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_aws_wait_home()
  job <- wait_job(d)
  clock <- wait_clock()
  steps_transport(c("ok", "expired", "expired", "ok"), wait_replies())
  r <- run2(d, "aws")
  expect_identical(r$res$status, c("ok", "ok"))
  expect_identical(clock$sleeps, c(60, 60))
  w <- Filter(function(x) !is.null(x$w), job$waits)
  expect_identical(w[[1L]]$w$kind, "keys")
  expect_true(any(grepl("Waiting for new AWS keys", r$msgs, fixed = TRUE)))
})

test_that("6-6-1-17-5: it waits at most 24 hours, for the network and for keys, then stops as before", {
  skip_on_cran()
  skip_if_not_installed("haven")
  for (kind in c("net", "expired")) {
    d <- api_study()
    if (kind == "net") local_api_run_home() else local_aws_wait_home()
    wait_job(d)
    clock <- wait_clock()
    steps_transport(c("ok", kind), wait_replies(), repeat_last = TRUE)
    r <- run2(d, if (kind == "net") "claude" else "aws")
    expect_identical(r$res$status, c("ok", "stopped"), info = kind)
    # (24 hours of minutes, the wall clock: also what a night of sleep adds)
    expect_gte(sum(clock$sleeps), 24 * 3600)
    expect_lte(sum(clock$sleeps), 24 * 3600 + 60)
    expect_match(r$res$reason[[2L]], "after 24 hours of waiting", fixed = TRUE)
  }
})

test_that("6-6-1-17-5: a night of sleep counts as time waited (the clock jumps at once)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  wait_job(d)
  clock <- wait_clock(function(clock) clock$t <- clock$t + 25 * 3600)
  steps_transport(c("ok", "net"), wait_replies(), repeat_last = TRUE)
  r <- run2(d)
  expect_identical(r$res$status, c("ok", "stopped"))
  expect_identical(length(clock$sleeps), 1L)
})

test_that("6-6-1-17-6: the same request timing out twice in a row, with the network there, stops the send; one time-out waits and goes again", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  wait_job(d)
  clock <- wait_clock()
  steps_transport(c("ok", "timeout", "ok"), wait_replies())
  r <- run2(d)
  expect_identical(r$res$status, c("ok", "ok"))
  expect_identical(clock$sleeps, 60)
  # twice in a row: stopped, said so
  d2 <- api_study()
  local_api_run_home()
  wait_job(d2)
  clock <- wait_clock()
  steps_transport(c("ok", "timeout", "timeout"), wait_replies())
  r <- run2(d2)
  expect_identical(r$res$status, c("ok", "stopped"))
  expect_identical(clock$sleeps, 60)
  expect_match(r$res$reason[[2L]], "timed out again after the wait", fixed = TRUE)
  # a time-out, no network, a time-out: not twice in a row
  d3 <- api_study()
  local_api_run_home()
  wait_job(d3)
  clock <- wait_clock()
  steps_transport(c("ok", "timeout", "net", "timeout", "ok"), wait_replies())
  expect_identical(run2(d3)$res$status, c("ok", "ok"))
})

test_that("6-6-1-17: a run in the foreground (no job) fails at once as before", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- api_study()
  local_api_run_home()
  clock <- wait_clock()
  steps_transport(c("ok", "net"), wait_replies(), repeat_last = TRUE)
  r <- run2(d)
  expect_identical(r$res$status, c("ok", "stopped"))
  expect_identical(clock$sleeps, numeric())
})

# ---- the jobs table: a waiting job, also in an app opened again ---------------

wait_view_study <- function(waiting, alive = TRUE, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  writeLines("study_id: DMY-001", file.path(d, "study.yml"))
  log <- file.path(d, "ai", "api", "logs", "20261226-220000")
  dir.create(log, recursive = TRUE)
  st <- .ai_api_job_fill(list(job = basename(log), study_id = "DMY-001", state = "running",
                              started = "2026-12-26 22:00:00", ended = NA_character_,
                              N = 2L, requests = c("r-1", "r-2"), after = NA_character_),
                         c("ok", NA_character_), questions = 0L, cost = 0.1, current = "r-2")
  if (alive) {
    st$pid <- Sys.getpid()
    st$created <- format(.proc_created(Sys.getpid()), digits = 15)
  }
  st$waiting <- waiting
  st$resent <- 2L
  .ai_api_job_write(log, st)
  d
}

test_that("6-6-1-17-2: a waiting job shows what it waits for and since when (the date too after midnight), in a table read by an app opened again; the send button says why it is off", {
  local_home()
  today <- format(Sys.time() - 120, "%Y-%m-%d %H:%M:%S")
  d <- wait_view_study(list(kind = "network", since = today))
  j <- tfl_ai_api_jobs(d)
  expect_identical(c(j$state, j$waiting, j$resent), c("running", "network", "2"))
  shiny::testServer(function(input, output, session) {
    p <- shiny::reactiveVal(d)
    session$userData$jobs <- ai_api_jobs_server(input, output, session, path = p, t = identity)
  }, {
    h <- as.character(output$api_jobs$html)
    expect_match(h, sprintf("Waiting for the network (since %s)", substr(today, 12L, 16L)), fixed = TRUE)
    expect_match(h, "Sent again: 2 times (what was sent first may have cost money too)", fixed = TRUE)
    expect_match(h, "Waiting for the network. The send goes on by itself when it is connected. To stop it, press", fixed = TRUE)
    expect_match(h, "Stop the send", fixed = TRUE)
    expect_no_match(h, ">stopped<", fixed = TRUE)
    # the badge: Waiting in the warning colour, not the blue running (the state stays "running")
    expect_match(h, "badge text-bg-warning\">Waiting<", fixed = TRUE)
    expect_no_match(h, ">running<", fixed = TRUE)
  })
  # another day (never today): the date shows
  d2 <- wait_view_study(list(kind = "keys", since = "2020-01-15 18:05:00"))
  shiny::testServer(function(input, output, session) {
    p <- shiny::reactiveVal(d2)
    session$userData$jobs <- ai_api_jobs_server(input, output, session, path = p, t = identity)
  }, {
    expect_match(as.character(output$api_jobs$html), "Waiting for new keys (since 01/15 18:05). Put new keys in at", fixed = TRUE)
  })
  # (its process gone: stopped, never waiting)
  d3 <- wait_view_study(list(kind = "network", since = today), alive = FALSE)
  j3 <- tfl_ai_api_jobs(d3)
  expect_identical(j3$state, "stopped")
  expect_true(is.na(j3$waiting))
})

test_that("6-6-1-17-2: the Japanese words of the waiting row and of the send button's reason", {
  expect_identical(tr("Waiting", "ja"), "待機中")
  expect_identical(sprintf(tr("Waiting for the network (since %s)", "ja"), "18:05"), "ネットワークを待っています（18:05 から）")
  expect_identical(sprintf(tr("Waiting for new keys (since %s). Put new keys in at \"0 AI settings\"; the send goes on by itself.", "ja"), "18:05"),
                   "新しいキーを待っています（18:05 から）。「0 AI の設定」で新しいキーを入れると、自動で再開します。")
  expect_identical(sprintf(tr("Sent again: %d times (what was sent first may have cost money too)", "ja"), 2L),
                   "再送 2 回（先に送った分にも、費用がかかっている場合があります）")
  expect_identical(tr("Waiting for the network. The send goes on by itself when it is connected. To stop it, press \"Stop the send\".", "ja"),
                   "ネットワークを待っています。つながると自動で再開します。止めるには「中止」を押してください。")
  expect_identical(tr("Waiting for new keys. Put them in at \"0 AI settings\"; the send goes on by itself. To stop it, press \"Stop the send\".", "ja"),
                   "新しいキーを待っています。「0 AI の設定」で入れると、自動で再開します。止めるには「中止」を押してください。")
})

test_that("6-6-1-17-5: a job stopped after 24 hours of waiting says why in its row, for the network and for keys, in both languages; 'Send the rest' is the filled button", {
  local_home()
  for (kind in c("network", "keys")) {
    d <- withr::local_tempdir()
    writeLines("study_id: DMY-001", file.path(d, "study.yml"))
    log <- file.path(d, "ai", "api", "logs", "20261226-100000")
    dir.create(log, recursive = TRUE)
    reason <- if (kind == "keys") "the AWS keys have expired (HTTP 403). Stopped: no new AWS keys after 24 hours of waiting." else
      "Could not connect. Stopped: the network was not back after 24 hours of waiting."
    status <- c("ok", "stopped")
    st <- .ai_api_job_fill(list(job = "20261226-100000", study_id = "DMY-001", state = "done", started = "2026-12-26 10:00:00",
                                ended = "2026-12-27 10:01:00", N = 2L, requests = c("r-1", "r-2"), after = NA_character_), status)
    st$why <- .ai_api_job_why(data.frame(status = status, reason = c("", reason)))
    .ai_api_job_write(log, st)
    j <- tfl_ai_api_jobs(d)
    expect_identical(j$why, paste0("waited_", kind))
    for (lang in c("en", "ja")) {
      h <- as.character(.ai_jobs_table(j, d, shiny::NS("ai"), function(x) tr(x, lang)))
      expect_match(h, "ai-jobs-why-row", fixed = TRUE)
      expect_match(h, if (lang == "en") "24 hours" else "24 時間", fixed = TRUE)
      expect_match(h, if (kind == "keys") (if (lang == "en") "Put new keys in" else "新しいキー") else
        (if (lang == "en") "network was not back" else "ネットワーク"), fixed = TRUE)
      expect_match(h, if (lang == "en") "Send the rest" else "残りを送る", fixed = TRUE)
    }
    can <- .ai_jobs_can(d, j, identity)
    expect_identical(length(can$rest), 1L)
    b <- as.character(.ai_jobs_buttons(can, shiny::NS("ai"), identity))
    expect_match(b, "btn-outline-primary", fixed = TRUE)   # Send to the AI: outline
    expect_match(b, "api_rest[^>]*btn-primary|btn btn-sm btn-primary[^>]*api_rest|btn-primary", perl = TRUE)
  }
})
