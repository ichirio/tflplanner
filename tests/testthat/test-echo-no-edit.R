# The page says a field back after the server filled it, late: that echo is no
# edit, also when a report is chosen, left and chosen again before it came.

test_that("reports chosen quickly, there and back: a filled field's late echo is no edit of the one open", {
  local_home()
  two_studies()
  s <- open_study("S1")
  for (id in c("C", "D")) s$planner <- add_output(s$planner, id, process_code = paste(id, "<- 1"), description = paste("text of", id))
  save_study(s)
  shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    session$setInputs(target = "A", nav = "make")
    session$setInputs(description = "first", process_code = "a <- 1")
    before <- rv$p
    for (id in c("C", "A", "D")) session$setInputs(target = id)
    # (the page says them back only now)
    for (x in c("text of C", "first", "text of D")) session$setInputs(description = x)
    expect_identical(rv$p, before)
    # (a report's own code is filled the same way)
    for (x in c("C <- 1", "a <- 1", "D <- 1")) session$setInputs(process_code = x)
    expect_identical(rv$p, before)
    # an edit is one still
    session$setInputs(description = "mine", process_code = "D <- 2")
    d <- rv$p$outputs[rv$p$outputs$output_id == "D", ]
    expect_identical(c(d$description, d$process_code), c("mine", "D <- 2"))
  })
})
