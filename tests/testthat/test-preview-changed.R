# "Changed: preview again" over a figure's and a listing's preview: whatever
# it is made from has changed since, not the report's own definition only
# (.preview_print(), R/assist.R)

skip_if_quick()  # slow: it draws previews in the app's server (helper.R)

panes <- list(list(id = "F-14-2-3", out = "tpl_fig_out", button = "tpl_fig_preview", drawn = "data:image/png;base64,"),
              list(id = "L-16-2-7", out = "lf_preview_out", button = "lf_preview", drawn = "pages"))
for (x in panes) test_that(paste(x$id, "the note comes with the study's settings, a set, the setup and the data; not with a save or another report"), {
  id <- sample_for_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    # (the preview stays on the screen; is the note over it?)
    said <- function() {
      h <- add_html(output[[x$out]]$html)
      expect_match(h, x$drawn, fixed = TRUE)
      grepl("Changed: preview again", h, fixed = TRUE)
    }
    # an edit, as the app takes one in
    edit <- function(p) {
      rv$p <- p
      rv$ver <- rv$ver + 1L
      session$flushReact()
    }
    session$setInputs(target = x$id, nav = "make", step = "content", content_nav = "content")
    suppressWarnings(suppressMessages(do.call(session$setInputs, stats::setNames(list(1), x$button))))
    expect_false(said())

    # another report's title, and a save: no note
    edit(set_sheet_rows(rv$p, "titles", "T-14-1-3", data.frame(line = "1", center = "Another title")))
    expect_false(said())
    suppressWarnings(suppressMessages(session$setInputs(save = 1)))
    expect_identical(sheet_rows(open_study(id)$planner, "titles", "T-14-1-3")$center, "Another title")
    session$flushReact()
    expect_false(said())

    was <- rv$p
    pop <- was
    n <- which(nzchar(pop$ard$populations$where %||% ""))[1L]
    pop$ard$populations$where[n] <- paste0("(", pop$ard$populations$where[n], ") & AGE > 1")
    setup <- was
    setup$setup <- "x <- 1"
    for (p in list(pop, .spec_set_rounding(was, "r"), setup)) {
      edit(p)
      expect_true(said())
      # (put back: as it was drawn)
      edit(was)
      expect_false(said())
    }
    # the data file put in anew, seen when the tab is come back to
    ds <- rv$p$ard$datasets$path
    f <- .data_file(rv$study$path, ds[!is.na(ds) & nzchar(ds)])[1L]
    Sys.setFileTime(f, Sys.time() - 86400)
    edit(pop)
    edit(was)
    expect_true(said())
  })
})

test_that("a figure that reads a table's ARD: the table's analyses are what it is made from", {
  s <- suppressMessages(sample_study_copy(local_home()))
  p <- s$planner
  tab <- p$ard$analyses$output_id[1L]
  fig <- "F-14-2-3"
  r <- sheet_rows(p, "report", fig)
  r$output_id <- NULL
  r$ard_source <- paste0("table:", tab)
  p <- set_sheet_rows(p, "report", fig, r)
  s$planner <- p
  expect_identical(.fig_ard_source(p, fig), list(kind = "table", id = tab))
  a <- .preview_print(s, fig)
  expect_identical(.preview_print(s, fig), a)
  s$planner$ard$analyses$label[1L] <- "Another label"
  expect_false(identical(.preview_print(s, fig), a))
})
