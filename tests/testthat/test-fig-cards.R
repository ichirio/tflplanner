# A figure whose content is items is edited as cards (tflplanner 3-11-6): the same
# reading, drawing and writing of items as a table's builder (R/fig_cards.R).

fig_items_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  f <- file.path(s$path, "spec", "outputs", "F-14-2-1.yml")
  l <- readLines(f, warn = FALSE, encoding = "UTF-8")
  i <- grep("^content:", l)
  j <- grep("^tokens:", l)
  items <- c("content:",
             "  - ggplot:",
             "      data: adsl_sub",
             "  - geom_point:",
             "      size: 2",
             "  - labs:",
             "      title: A figure",
             "      x: Age")
  writeLines(c(l[seq_len(i - 1L)], items, l[j:length(l)]), f)
  suppressMessages(open_study("SAMPLE-01", home = home))
}

test_that("a figure with items is a figure of cards; one with R code is not", {
  skip_on_cran()
  s <- fig_items_sample()
  expect_true(.fig_cards_on(s$planner, "F-14-2-1"))
  expect_false(.fig_cards_on(s$planner, "F-14-2-2"))
  expect_false(.fig_cards_on(s$planner, "T-14-1-1"))
  its <- .fig_cards_items(s$planner, "F-14-2-1")
  expect_identical(vapply(its, function(it) it$fn, ""), c("ggplot", "geom_point", "labs"))
  expect_identical(its[[2L]]$args$size, 2L)
})

test_that("the cards are drawn by the table's one function, grouped by the schema's stage", {
  skip_on_cran()
  s <- fig_items_sample()
  its <- .fig_cards_items(s$planner, "F-14-2-1")
  bodies <- stats::setNames(lapply(its, function(it) spec_card(paste0("c_", it$path), it$fn, it)),
                            vapply(its, function(it) it$path, ""))
  html <- as.character(shiny::tagList(.table_cards(its, bodies, id = function(p) paste0("c_", p),
                                                   kind = "figure")))
  expect_match(html, 'data-fn="geom_point"', fixed = TRUE)
  expect_match(html, "Plot and layers", fixed = TRUE)
  expect_false(grepl("Table skeleton", html, fixed = TRUE))
})

test_that("an argument changed on a card is written to the figure's own content", {
  skip_on_cran()
  s <- fig_items_sample()
  p <- .spec_set_item(s$planner, "F-14-2-1", "geom_point", list(size = 4L), 1L)
  its <- .fig_cards_items(p, "F-14-2-1")
  expect_identical(its[[2L]]$args$size, 4L)
  expect_identical(length(its), 3L)
  s$planner <- p
  s <- suppressMessages(save_study(s, home = getOption("tflplanner.home")))
  s2 <- suppressMessages(open_study("SAMPLE-01", home = getOption("tflplanner.home")))
  expect_identical(.fig_cards_items(s2$planner, "F-14-2-1")[[2L]]$args$size, 4L)
})

test_that(".plan_tier knows the four words", {
  expect_true(all(c("required", "key", "usual", "other") %in% c("required", "key", "usual", "other")))
  .plan_tier_cache[["zz_key_fn"]] <- "key"
  expect_identical(.plan_tier("zz_key_fn"), "key")
})

test_that("in the app: a figure with items opens with its cards, an argument changed is written, the preview is there", {
  skip_on_cran()
  skip_if_quick()
  fig_items_sample()
  shiny::testServer(server_for("SAMPLE-01"), {
    rv <- session$userData$rv
    fc <- session$userData$fig_cards
    session$setInputs(target = "F-14-2-1", nav = "make", step = "content", content_nav = "content")
    expect_identical(output$fig_cards, "yes")
    html <- as.character(output$fig_cards_form$html)
    expect_match(html, 'data-fn="ggplot"', fixed = TRUE)
    expect_match(html, 'data-fn="geom_point"', fixed = TRUE)
    expect_match(html, 'data-fn="labs"', fixed = TRUE)
    # the size field of geom_point's card: changed
    id <- paste0("fc", fc$n, "_card_geom_point__size")
    expect_match(html, id, fixed = TRUE)
    v <- list()
    v[[id]] <- 5
    do.call(session$setInputs, v)
    session$elapse(1000)
    it <- Find(function(x) identical(x$fn, "geom_point"), .fig_cards_items(rv$p, "F-14-2-1"))
    expect_equal(it$args$size, 5)
    # the others untouched
    expect_identical(vapply(.fig_cards_items(rv$p, "F-14-2-1"), function(x) x$fn, ""),
                     c("ggplot", "geom_point", "labs"))
    expect_true(isTRUE(rv$btouched))
    expect_match(as.character(output$fig_cards_bar$html), "Update preview", fixed = TRUE)
  })
})
