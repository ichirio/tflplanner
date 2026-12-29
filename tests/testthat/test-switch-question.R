# The question before another report is opened: it stands for the report chosen
# last, and an answer counts only for the question it was given to.

test_that("an answer to a question another has replaced saves, discards and opens nothing", {
  local_home()
  p <- new_planner()
  for (id in c("T-1", "T-2", "T-3")) p <- add_output(p, id)
  s <- new_study("SWQ", planner = p)
  shown <- list()
  removed <- 0L
  local_mocked_bindings(
    showModal = function(ui, session = NULL) shown[[length(shown) + 1L]] <<- as.character(ui),
    removeModal = function(session = NULL) removed <<- removed + 1L, .package = "shiny")
  number <- function(k) as.integer(sub(".*, ([0-9]+)$", "\\1", regmatches(shown[[k]], regexpr("switch_n(&#39;|'), [0-9]+", shown[[k]]))))
  shiny::testServer(server_for("SWQ"), {
    rv <- session$userData$rv
    cur <- function() shiny::isolate(session$userData$current())
    label <- function() rv$p$outputs$description[rv$p$outputs$output_id == "T-1"]
    session$setInputs(nav = "make", target = "T-1")
    q <- rv$p
    q$outputs$description[q$outputs$output_id == "T-1"] <- "My words"
    rv$p <- q
    session$flushReact()
    saved <- rv$saved
    session$setInputs(target = "T-2")
    session$setInputs(target = "T-3")
    expect_length(shown, 2L)
    expect_match(gsub("\\s+", " ", shown[[2L]]), "before opening T-3", fixed = TRUE)
    expect_false(number(1L) == number(2L))
    # the first one's buttons, pressed as the second came
    session$setInputs(switch_n = number(1L), switch_save = 1)
    session$setInputs(switch_n = number(1L), switch_discard = 1)
    session$setInputs(switch_n = number(1L), switch_cancel = 1)
    expect_identical(removed, 0L)
    expect_identical(cur(), "T-1")
    expect_identical(rv$saved, saved)
    expect_identical(label(), "My words")
    # the second one's: Cancel leaves all as it is; asked again, Save saves and opens the last one
    session$setInputs(switch_n = number(2L), switch_cancel = 2)
    expect_identical(removed, 1L)
    expect_identical(cur(), "T-1")
    expect_identical(label(), "My words")
    session$setInputs(target = "T-1")
    session$setInputs(target = "T-2")
    session$setInputs(target = "T-3")
    expect_length(shown, 4L)
    session$setInputs(switch_n = number(4L), switch_save = 2)
    expect_identical(cur(), "T-3")
    expect_identical(rv$saved$outputs$description[rv$saved$outputs$output_id == "T-1"], "My words")
    # back to the open one while asked: the question goes, nothing is opened
    q <- rv$p
    q$outputs$description[q$outputs$output_id == "T-3"] <- "More"
    rv$p <- q
    session$flushReact()
    session$setInputs(target = "T-2")
    n <- removed
    session$setInputs(target = "T-3")
    expect_identical(removed, n + 1L)
    expect_identical(cur(), "T-3")
  })
})
