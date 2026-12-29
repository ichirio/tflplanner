# A report's preview is kept with what it was made from (R/kept_preview.R),
# shown for exactly that, and made only while it is looked at

test_that("a preview is kept whole or not at all, and read back only for what it was made from", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  id <- "T-14-1-2"
  made <- list(pages = list(list(data = data.frame(a = "\u00e9 1", b = NA_character_))), note = "said")
  from <- list("definition", 1)
  expect_null(.preview_kept(s, id, from))
  expect_true(.preview_keep(s, id, made, from))
  expect_identical(.preview_kept(s, id, from), made)
  expect_null(.preview_kept(s, id, list("definition", 2)))
  expect_null(.preview_kept(s, "T-14-1-1", from))
  # what it was made from is not known: neither kept nor found
  expect_false(.preview_keep(s, id, made, NULL))
  expect_null(.preview_kept(s, id, NULL))
  # that it has parts, not the function that finds them (with the plan, its data)
  big <- stats::runif(1e5)
  parts <- list(pages = structure(made$pages, part_first = function() big))
  expect_true(.preview_keep(s, id, parts, from))
  expect_identical(.preview_kept(s, id, from)$pages, structure(made$pages, part_first = TRUE))
  expect_lt(file.size(.preview_file(s, id)), 1e4)
  expect_true(.preview_keep(s, id, made, from))
  # beside the ARD in tflplanner's home, nothing of it in the study, nothing half written
  f <- .preview_file(s, id)
  expect_true(startsWith(normalizePath(f, "/"), normalizePath(tflplanner_home(), "/")))
  expect_length(list.files(s$path, "_preview", recursive = TRUE), 0L)
  expect_length(list.files(dirname(f), "[.]tmp-"), 0L)
  # one slower to read than to make goes; one that does not read is none
  expect_false(.preview_keep(s, id, made, from, seconds = -1))
  expect_false(file.exists(f))
  writeBin(as.raw(1:9), f)
  expect_null(.preview_kept(s, id, from))
  expect_true(.preview_keep(s, id, made, from))
  expect_identical(.preview_kept(s, id, from), made)
})

test_that("what a preview is made from: another at each thing the table is made of, else the same", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  id <- "T-14-1-2"
  was <- .preview_print(s, id)
  expect_identical(.preview_print(s, id), was)
  # another report's definition is none of it
  other <- s
  other$planner$spec$outputs[["T-14-1-1"]]$label <- "Another"
  expect_identical(.preview_print(other, id), was)
  same <- function(change) identical(.preview_print(change(s), id), was)
  expect_false(same(function(s) { s$planner$spec$outputs[[id]]$label <- "Another"; s }))
  expect_false(same(function(s) { s$planner$spec$study$analysis_sets[["ZZ"]] <- "SAFFL == 'Y'"; s }))
  # the version of a package the table is made with
  now <- .installed_now
  for (p in c("tflplanner", "tflspec", "rtfreporter")) {
    local({
      local_mocked_bindings(.installed_now = function(pkgs) {
        x <- now(pkgs)
        x$version[x$package == p] <- "99.0"
        x
      })
      expect_false(same(identity))
    })
  }
  # a data file written again
  ds <- s$planner$ard$datasets$path
  f <- .data_file(s$path, ds[!is.na(ds) & nzchar(ds)][1L])
  Sys.setFileTime(f, Sys.time() + 60)
  expect_false(same(identity))
})

# the app on a study whose tables' ARDs are there; `at$made` counts the tables made,
# `at$sent` the drawings of whole tables, `at$open`: the column header's designer is unfolded
kept_app <- function(s, at, expr) {
  one <- .preview_spec_pages
  two <- .preview_content_pages
  html <- preview_html
  seen <- function() at$made <- (if (is.null(at$made)) 0L else at$made) + 1L
  local_mocked_bindings(
    .preview_spec_pages = function(...) { seen(); one(...) },
    .preview_content_pages = function(...) { seen(); two(...) },
    preview_html = function(pages, max_pages = 3L, ...) {
      # (the page step's picture has the first page alone)
      if (max_pages > 1L) at$sent <- (if (is.null(at$sent)) 0L else at$sent) + 1L
      html(pages, max_pages = max_pages, ...)
    },
    .out_seen = function(session, id) isTRUE(at$open))
  suppressWarnings(suppressMessages(shiny::testServer(
    function(input, output, session) app_server(input, output, session, s), {{ expr }})))
}
settled <- function(session, output) {
  until <- Sys.time() + 60
  for (i in 1:3) session$elapse(600)
  while (grepl("Loading", output$builder_preview$html, fixed = TRUE) && Sys.time() < until) {
    Sys.sleep(0.05)
    session$elapse(100)
  }
  session$elapse(600)
  output$builder_preview$html
}

test_that("a table is made only while it is looked at, once, and shown again without making it", {
  skip_on_cran()
  s <- header_study(local_home())
  ids <- c("T-HDR", "T-14-1-1")
  for (id in ids) suppressMessages(fetch_ard(s, id))
  s <- open_study(s$meta$study_id)
  at <- new.env()
  press <- "Update preview draws the table."
  title <- function(rv, id, v) rv$p <- set_page_cell(rv$p, "report", "title", id, v)
  kept_app(s, at, {
    rv <- session$userData$rv
    session$setInputs(target = ids[1L], nav = "make", step = "data", content_nav = "content")
    session$elapse(1000)
    # the data step: none is made, not after an edit either; a report just added neither
    rv$p <- copy_output(rv$p, ids[1L], "T-NEW")
    session$setInputs(target = "T-NEW")
    session$elapse(1000)
    expect_null(at$made)
    # (nothing left to ask about)
    rv$saved <- rv$p
    session$setInputs(target = ids[1L])
    expect_identical(session$userData$current(), ids[1L])
    # its place says what to press
    session$setInputs(step = "content")
    expect_match(settled(session, output), press, fixed = TRUE)
    expect_null(at$made)
    # the column header's designer unfolded: made, once
    at$open <- TRUE
    session$setInputs(step = "data")
    session$setInputs(step = "content")
    expect_match(settled(session, output), "<table", fixed = TRUE)
    expect_identical(at$made, 1L)
    at$open <- FALSE
    # to another and back: shown, not made
    session$setInputs(target = ids[2L])
    expect_match(settled(session, output), press, fixed = TRUE)
    session$setInputs(target = ids[1L])
    expect_match(settled(session, output), "<table", fixed = TRUE)
    expect_identical(at$made, 1L)
  })
  # another session: the kept one, whole, and nothing made
  at$made <- NULL
  s <- open_study(s$meta$study_id)
  kept_app(s, at, {
    session$setInputs(target = ids[1L], nav = "make", step = "content", content_nav = "content")
    expect_match(settled(session, output), "<table", fixed = TRUE)
    expect_null(at$made)
    # an edit beside the table on the screen: the new one, made once and drawn
    # once (in the pane and in its dialog at full size)
    rv <- session$userData$rv
    a <- .tpl_of(rv$p, ids[1L])$args
    a$col_header <- lapply(.header_arg_read(rv$p, ids[1L], NULL)$auto, function(x) {
      if (identical(x$text, "Characteristic")) x$text <- "Said anew"
      x
    })
    at$sent <- NULL
    rv$p <- .write_report_population(rv$p, ids[1L], NULL, output = .tpl_output(rv$p, ids[1L], a))
    expect_match(settled(session, output), "Said anew", fixed = TRUE)
    expect_identical(at$made, 1L)
    expect_identical(at$sent, 2L)
    # (nothing left to ask about)
    rv$saved <- rv$p
    at$made <- NULL
    # the page step of one with none kept: made, once
    session$setInputs(step = "page", target = ids[2L])
    settled(session, output)
    expect_identical(at$made, 1L)
  })
})
