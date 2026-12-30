# A report's header or footer left out as a whole on the page form, and taken back

test_that("a report's footer left out on its page form: said there, saved, opened again, taken back", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  id <- "T-14-1-1"
  f <- file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
  before <- readLines(f)
  lines <- nrow(.pgs_lines(s$planner$spec, id, "footer"))
  expect_gt(lines, 0L)
  suppressWarnings(suppressMessages(shiny::testServer(
    function(input, output, session) app_server(input, output, session, s), {
      press <- function(act) {
        session$setInputs(pg_act = list(act = act, target = id, band = "footer"))
        session$elapse(3000)
        output$page_form$html
      }
      session$setInputs(target = id, nav = "make", step = "page")
      session$elapse(3000)
      invisible(output$page_form$html)
      # taken back at once: the report's own line of it too
      press("bandoff")
      form <- press("bandon")
      expect_match(form, 'data-act="bandoff"[^>]*data-band="footer"')
      session$setInputs(save = 1L)
      expect_identical(readLines(f), before)
      form <- press("bandoff")
      expect_match(form, 'data-act="bandon"[^>]*data-band="footer"')
      # the header is as it was
      expect_match(form, 'data-act="bandoff"[^>]*data-band="header"')
      session$setInputs(save = 2L)
    })))
  expect_match(paste(readLines(f), collapse = "\n"), "footer: !unset", fixed = TRUE)
  p <- suppressMessages(open_study(s$meta$study_id, home = home))$planner
  expect_identical(nrow(.pgs_lines(p$spec, id, "footer")), 0L)
  expect_gt(nrow(.pgs_lines(p$spec, id, "header")), 0L)
})
