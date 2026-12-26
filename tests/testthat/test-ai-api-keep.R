# A draft written anew by a send (R/ai_api_keep.R; spec 6-6-1-2-5, 6-6-1-2-6,
# 6-6-1-2-7): the copy before, the changes that go along, and whether they
# are still there after it.  Every reply comes from the mock transport.

kp_draft <- function(d, id = "T-14-1-1") file.path(d, "ai", "spec", "outputs", paste0(id, ".yml"))
kp_good <- function() api_study_cache$good[["T-14-1-1"]]
kp_mock <- function(..., env = parent.frame()) {
  local_api_mock(list(`demographics-1` = lapply(list(...), function(y) api_reply(draft_reply("T-14-1-1", y)))), env = env)
}
# demographics-1 drafted by a send, then its label changed by hand
kp_study <- function(env = parent.frame()) {
  d <- api_study(env)
  local_api_run_home(env)
  tfl_ai_api_study_connection_set(d, "claude")
  testthat::local_mocked_bindings(.ai_api_job_spawn = function(log, study_dir) list(get_pid = function() NA_integer_),
                                  .record_run = function(...) NULL, .env = env)
  kp_mock(kp_good(), env = env)
  kp_send(d)
  d
}
kp_send <- function(d, ...) {
  j <- suppressMessages(tfl_ai_api_start(d, requests = "demographics-1", ...))
  suppressMessages(.ai_api_job_main(j$log_dir))
  j
}
kp_label <- function(d, to) {
  x <- readLines(kp_draft(d))
  k <- grep("^label:", x)[1L]
  x[k] <- paste0("label: ", to)
  writeLines(x, kp_draft(d))
}
kp_copies <- function(d) list.files(file.path(d, "ai", ".backup"), "T-14-1-1[.]yml$", recursive = TRUE)
kp_copies_draft <- function(d) grep("ai/spec/outputs/", kp_copies(d), value = TRUE)

test_that("6-6-1-2-5, 6-6-1-2-7: a mend the new draft does not have: the copy, the places, and one press back", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- kp_study()
  # the first draft of all: nothing to keep
  expect_length(kp_copies(d), 0L)
  expect_identical(nrow(tfl_ai_api_rewritten(d)), 0L)
  kp_label(d, "My own title")
  mine <- readLines(kp_draft(d))
  expect_identical(.ai_api_again_list(d, "demographics-1")[c("output_id", "changes")],
                   data.frame(output_id = "T-14-1-1", changes = 1L))
  # the AI writes its own again
  seen <- kp_mock(kp_good())
  kp_send(d)
  # 6-6-1-2-6: the draft went along, with what was changed named
  said <- paste(vapply(seen$bodies[[1L]]$messages[[1L]]$content, function(b) b$text, ""), collapse = "\n")
  expect_match(said, "=== THE PRESENT DRAFTS ===", fixed = TRUE)
  expect_match(said, "KEEP ===\n- T-14-1-1, label: My own title", fixed = TRUE)
  # one folder a send, with its request's name
  k <- kp_copies_draft(d)
  expect_length(k, 1L)
  expect_match(k, "^[0-9]{8}-[0-9]{6}-demographics-1/ai/spec/outputs/T-14-1-1[.]yml$")
  expect_identical(readLines(file.path(d, "ai", ".backup", k)), mine)
  x <- tfl_ai_api_rewritten(d)
  expect_identical(x[c("output_id", "where", "change", "mine")],
                   data.frame(output_id = "T-14-1-1", where = "label", change = "changed", mine = "My own title"))
  expect_false(identical(x$now, "My own title"))
  h <- as.character(.ai_rewritten_note(x, identity, identity))
  expect_match(h, "1 of the places changed before the send are not in the new draft", fixed = TRUE)
  # back: the draft of before, the new one kept, nothing listed; the change
  # is known as one again
  expect_identical(suppressMessages(tfl_ai_api_draft_back(d, "T-14-1-1")), "OK")
  expect_match(readLines(kp_draft(d)), "My own title", fixed = TRUE, all = FALSE)
  expect_length(kp_copies_draft(d), 2L)
  expect_identical(nrow(tfl_ai_api_rewritten(d)), 0L)
  expect_identical(.ai_api_again_list(d, "demographics-1")$changes, 1L)
})

test_that("6-6-1-2-7: a change that is kept, or is back however it came, is not told; the new draft taken as it is", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- kp_study()
  kp_label(d, "My own title")
  # the AI keeps it, and changes another place
  yml <- sub("(?m)^label:.*$", "label: My own title", kp_good(), perl = TRUE)
  kp_mock(yml)
  kp_send(d)
  expect_identical(nrow(tfl_ai_api_rewritten(d)), 0L)
  kp_mock(kp_good())
  kp_label(d, "Another title")
  kp_send(d)
  expect_identical(tfl_ai_api_rewritten(d)$mine, "Another title")
  # by hand
  kp_label(d, "Another title")
  expect_identical(nrow(tfl_ai_api_rewritten(d)), 0L)
  kp_label(d, "The AI's")
  expect_identical(nrow(tfl_ai_api_rewritten(d)), 1L)
  tfl_ai_api_draft_back(d, "T-14-1-1", back = FALSE)
  expect_identical(nrow(tfl_ai_api_rewritten(d)), 0L)
  expect_error(tfl_ai_api_draft_back(d, "T-14-1-1"), "No send left out")
})

test_that("6-6-1-2-7: a send that never came to its end (the PC off): the changes are looked for all the same", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- kp_study()
  kp_label(d, "My own title")
  kp_mock(kp_good())
  local_mocked_bindings(.ai_api_drafts_after = function(...) NULL)
  j <- kp_send(d)
  expect_identical(tfl_ai_api_rewritten(d)$mine, "My own title")
  # (not while the send is going on)
  local_mocked_bindings(tfl_ai_api_jobs = function(...) data.frame(state = "running"))
  expect_identical(nrow(tfl_ai_api_rewritten(d)), 0L)
})

test_that("6-6-1-2-5: no copy where the reply gives the draft as it is, and none of what the send wrote itself", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- kp_study()
  same <- readLines(kp_draft(d))
  kp_mock(paste(same, collapse = "\n"))
  kp_send(d)
  expect_length(kp_copies(d), 0L)
  # two rounds, the first at ERROR: one copy, of the draft before the send
  kp_mock(bad_yml("T-14-1-1"), kp_good())
  kp_send(d)
  expect_length(kp_copies_draft(d), 1L)
  expect_identical(readLines(file.path(d, "ai", ".backup", kp_copies_draft(d))), same)
})

test_that("6-6-1-2-7: with no state kept, the last reply in the logs says what the AI wrote; its notes are no change", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- kp_study()
  unlink(file.path(d, "ai", "api", "written"), recursive = TRUE)
  kp_label(d, "My own title")
  expect_true("label" %in% .ai_api_mends(d, "T-14-1-1", "demographics-1")$where)
  expect_null(.ai_api_written(d, "T-99", "demographics-1"))
})

test_that("6-6-1-2-6: the dialog names the drafts written anew, those with changes first", {
  local_mocked_bindings(.ai_api_again_list = function(...) data.frame(
    output_id = c("T-2", "T-1"), request = "a", changes = c(2L, 0L)))
  h <- as.character(.ai_questions_modal("a", list(name = "c", model = "m"), identity, identity, "study"))
  expect_match(h, "Drafts written anew: T-2 (2 places changed since the AI wrote it), T-1.", fixed = TRUE)
  expect_match(h, "step 3 says what is not there any more", fixed = TRUE)
})
