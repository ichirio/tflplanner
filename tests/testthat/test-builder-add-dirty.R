# Adding a card is a change of the report (#827): the card is written to
# its SPEC at once, even with no argument (`plan_filter()`), the top bar
# says "Unsaved changes", Discard (or the card's Remove, then Undo) takes it
# back, Save writes it and it is there when the study is opened again.
# The rule is the same for every card "+ Add a card" offers.

# a study with one table and its ARD read (as the builder sees it)
add_dirty_study <- function(id) {
  ard <- cards::ard_stack(cards::ADSL, .by = TRT01A,
                          cards::ard_continuous(variables = AGE),
                          cards::ard_categorical(variables = SEX), .overall = TRUE)
  p <- add_standard_defaults(add_output(new_planner(), id, type = "table"), "BS")
  s <- create_study("BS", series = test_series, planner = p)
  data <- rtfreporter::normalize_ard(ard)
  m <- ard_meta(ard, data)
  f <- .meta_file(s, id)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  saveRDS(m, f)
  saveRDS(data, sub("[.]rds$", "_data.rds", f))
  s
}
add_dirty_open <- function(session, id) {
  session$setInputs(target = id, nav = "make", step = "content", content_nav = "content",
                    table_nav = "builder")
  bf <- session$userData$bform
  b <- function(x) paste0("b", bf$n, "_", x)
  v <- list()
  v[[b("key")]] <- "TRT01A"
  v[[b("vars")]] <- bf$st$variables$variable
  v[[b("value")]] <- "stat"
  v[[b("cat")]] <- bf$st$cat_format
  do.call(session$setInputs, v)
  session$elapse(1000)
}
# the verbs of the report's own content (its SPEC file's items), and of
# its content as the program has it (the study's defaults under it)
own_fns <- function(p, id) .content_fns(.spec_output(p, id)$content)
item_fns <- function(p, id) vapply(builder_items(p, id), function(it) it$fn, "")

test_that("adding a card with no argument is an unsaved change; Discard takes it back (#827)", {
  skip_on_cran()
  local_home()
  add_dirty_study("T-AD")
  shiny::testServer(server_for("BS"), {
    add_dirty_open(session, "T-AD")
    rv <- session$userData$rv
    dirty <- session$userData$dirty
    # (the form's first edits written: the study saved as it is now)
    session$setInputs(save = 1)
    session$elapse(1000)
    expect_false(dirty())
    # every card "+ Add a card" offers: added, it is in the SPEC and the
    # study unsaved; Discard: the SPEC and the cards as saved
    addable <- .plan_addable(session$userData$bform$items)
    expect_true("plan_filter" %in% addable)
    for (fn in addable) {
      session$setInputs(b_add_pick = fn)
      session$elapse(1000)
      # (a verb whose call would stop with nothing: a card on the screen
      # saying what it needs, nothing written)
      if (!is.null(.card_missing(fn, list())) &&
          is.null(.plan_starter_args(fn, session$userData$bform$st))) {
        expect_false(fn %in% own_fns(rv$p, "T-AD"), info = fn)
        expect_false(dirty(), info = fn)
        expect_false(is.null(.builder_item_at(session$userData$bform$items, fn)), info = fn)
        expect_match(output$builder_form$html, "Not written yet", fixed = TRUE, info = fn)
        session$setInputs(discard_ok = fn)
        session$elapse(1000)
        expect_null(.builder_item_at(session$userData$bform$items, fn), label = fn)
        next
      }
      # (in the report's SPEC; the first one added is the edit that ends the
      # form's first drawing held as no change, #417 -- its cards read from
      # the sheets till the save)
      expect_true(fn %in% own_fns(rv$p, "T-AD"), info = fn)
      expect_true(dirty(), info = fn)
      expect_match(output$save_state$html, "Unsaved changes", fixed = TRUE, info = fn)
      session$setInputs(discard_ok = fn)
      session$elapse(1000)
      expect_false(dirty(), info = fn)
      expect_false(fn %in% own_fns(rv$p, "T-AD"), info = fn)
      expect_null(.builder_item_at(session$userData$bform$items, fn), label = fn)
    }
  })
})

test_that("an added empty card: Remove then Undo; Save writes it, there when opened again (#827)", {
  skip_on_cran()
  local_home()
  add_dirty_study("T-AD")
  shiny::testServer(server_for("BS"), {
    add_dirty_open(session, "T-AD")
    rv <- session$userData$rv
    dirty <- session$userData$dirty
    session$setInputs(save = 1)
    session$elapse(1000)
    expect_false(dirty())
    expect_false("plan_hide" %in% own_fns(rv$p, "T-AD"))
    # (the cards before; the form's first drawing is held -- no change till
    # an edit, #417 -- and written with the first one)
    before <- item_fns(rv$p, "T-AD")
    # added: plan_hide() of no argument, in the SPEC and the program
    session$setInputs(b_add_pick = "plan_hide")
    session$elapse(1000)
    expect_true(dirty())
    expect_true("plan_hide" %in% own_fns(rv$p, "T-AD"))
    cf <- .builder_item_at(session$userData$bform$items, "plan_hide")
    expect_true(isTRUE(cf$present))
    expect_length(cf$args %||% list(), 0L)
    # the card's Remove: the item taken away, the report's other cards
    # kept; its Undo puts the card back (unsaved)
    session$setInputs(b_card_remove = list(path = "plan_hide", t = 1))
    session$elapse(1000)
    expect_false("plan_hide" %in% own_fns(rv$p, "T-AD"))
    expect_true(all(before %in% item_fns(rv$p, "T-AD")))
    session$setInputs(b_card_undo = 1)
    session$elapse(1000)
    expect_true("plan_hide" %in% own_fns(rv$p, "T-AD"))
    expect_true(dirty())
    # Save: written; the study opened again has the card
    session$setInputs(save = 2)
    session$elapse(1000)
    expect_false(dirty())
  })
  again <- open_study("BS")$planner
  expect_true("plan_hide" %in% own_fns(again, "T-AD"))
  expect_true("plan_hide" %in% item_fns(again, "T-AD"))
  shiny::testServer(server_for("BS"), {
    add_dirty_open(session, "T-AD")
    expect_false(session$userData$dirty())
    cf <- .builder_item_at(session$userData$bform$items, "plan_hide")
    expect_false(is.null(cf))
    expect_true(isTRUE(cf$present))
  })
})

test_that("plan_filter()'s condition: an edit made just before a save, Close or another report is not lost", {
  skip_on_cran()
  local_home()
  s <- add_dirty_study("T-AD")
  # (a second report, and the first one's card, saved)
  p <- add_output(s$planner, "L1", type = "listing")
  p <- .builder_item_write(p, "T-AD", "plan_filter", list(where = tflspec::tfl_r("n > 1")))
  s$planner <- p
  save_study(s)
  where <- function(p) {
    .filter_where_text(.builder_args(builder_items(p, "T-AD"), "plan_filter")$where)
  }
  frame <- environment()
  shiny::testServer(server_for("BS"), {
    add_dirty_open(session, "T-AD")
    rv <- session$userData$rv
    # (the form's first edits written: saved as it is now)
    session$setInputs(save = 1)
    session$elapse(1000)
    expect_false(session$userData$dirty())
    expect_identical(where(rv$p), "n > 1")
    expect_true(length(session$userData$bform$filter_where) == 1L)
    session$setInputs(`b_filter_cond-to_raw` = 1)
    session$elapse(1000)
    # saved within the pause: in the save
    session$setInputs(`b_filter_cond-raw` = "n > 22")
    session$setInputs(save = 2)
    expect_identical(where(rv$p), "n > 22")
    expect_identical(where(open_study("BS")$planner), "n > 22")
    session$elapse(1000)
    expect_false(session$userData$dirty())
    # Close within the pause: asked about
    seen <- NULL
    local_mocked_bindings(showModal = function(ui, ...) seen <<- as.character(ui), .package = "shiny", .env = frame)
    session$setInputs(`b_filter_cond-raw` = "n > 33")
    session$setInputs(close_app = 1)
    expect_match(seen, "close_save", fixed = TRUE)
    session$setInputs(save = 3)
    # another report within the pause: asked about, this report's own
    session$setInputs(`b_filter_cond-raw` = "n > 44")
    session$setInputs(target = "L1")
    expect_match(seen, "switch_save", fixed = TRUE)
    expect_identical(session$userData$current(), "T-AD")
    expect_identical(where(rv$p), "n > 44")
  })
})

test_that("plan_filter()'s condition written as R is kept as it is typed: != and !( %in% ) keep other records", {
  skip_on_cran()
  local_home()
  s <- add_dirty_study("T-AD")
  one <- "!(TRT01A %in% \"Placebo\")"
  two <- "TRT01A != \"Placebo\""
  where <- function(p) {
    .filter_where_text(.builder_args(builder_items(p, "T-AD"), "plan_filter")$where)
  }
  for (had in c(one, two)) {
    typed <- setdiff(c(one, two), had)
    s$planner <- .builder_item_write(s$planner, "T-AD", "plan_filter", list(where = tflspec::tfl_r(had)))
    save_study(s)
    shiny::testServer(server_for("BS"), {
      add_dirty_open(session, "T-AD")
      rv <- session$userData$rv
      session$elapse(1000)
      # opened, and its text looked at: nothing changed
      expect_identical(where(rv$p), had)
      session$setInputs(`b_filter_cond-to_raw` = 1)
      session$elapse(1000)
      html <- as.character(output[["b_filter_cond-body"]]$html)
      shown <- gsub("&quot;", "\"", sub("(?s).*<textarea[^>]*>(.*?)</textarea>.*", "\\1", html, perl = TRUE), fixed = TRUE)
      expect_identical(shown, had)
      session$setInputs(`b_filter_cond-raw` = shown)
      session$elapse(1000)
      expect_identical(where(rv$p), had)
      # typed in the other form: written
      session$setInputs(`b_filter_cond-raw` = typed)
      session$elapse(1000)
      expect_identical(where(rv$p), typed)
    })
  }
})

test_that("plan_filter()'s condition typed while its form is drawn again is in a save pressed at once; a revert's first values are not", {
  skip_on_cran()
  local_home()
  s <- add_dirty_study("T-AD")
  s$planner <- .builder_item_write(s$planner, "T-AD", "plan_filter", list(where = tflspec::tfl_r("n > 1")))
  save_study(s)
  where <- function(p) .filter_where_text(.builder_args(builder_items(p, "T-AD"), "plan_filter")$where)
  shiny::testServer(server_for("BS"), {
    add_dirty_open(session, "T-AD")
    rv <- session$userData$rv
    session$setInputs(save = 1)
    session$elapse(1000)
    session$setInputs(`b_filter_cond-to_raw` = 1)
    session$setInputs(`b_filter_cond-raw` = "n > 22")
    session$elapse(1000)
    expect_identical(where(rv$p), "n > 22")
    # the same report's form drawn again, the text typed on, saved at once
    n <- session$userData$bform$n
    rv$bver <- rv$bver + 1L
    session$flushReact()
    expect_gt(session$userData$bform$n, n)
    session$setInputs(`b_filter_cond-raw` = "n > 22 & n < 90")
    session$setInputs(save = 2)
    expect_identical(where(open_study("BS")$planner), "n > 22 & n < 90")
    session$elapse(1000)
    expect_false(session$userData$dirty())
    # another condition read into the form (the changes discarded, a revert):
    # saved at once, it is the one read, not the one typed before
    rv$p <- .builder_item_write(rv$p, "T-AD", "plan_filter", list(where = tflspec::tfl_r("n > 5")))
    rv$bver <- rv$bver + 1L
    session$flushReact()
    session$setInputs(save = 3)
    expect_identical(where(open_study("BS")$planner), "n > 5")
    session$elapse(1000)
    expect_identical(where(rv$p), "n > 5")
  })
})

test_that("an edit made just before a card is added, reverted or removed is not lost, and brings no removed card back", {
  skip_on_cran()
  local_home()
  s <- add_dirty_study("T-AD")
  s$planner <- .builder_item_write(s$planner, "T-AD", "plan_filter", list(where = tflspec::tfl_r("n > 1")))
  save_study(s)
  shiny::testServer(server_for("BS"), {
    rv <- session$userData$rv
    where <- function() {
      .filter_where_text(.builder_args(builder_items(rv$p, "T-AD"), "plan_filter")$where)
    }
    raw <- function(v) {
      session$setInputs(`b_filter_cond-to_raw` = v)
      session$elapse(1000)
      session$setInputs(`b_filter_cond-raw` = v)
    }
    add_dirty_open(session, "T-AD")
    session$setInputs(save = 1)
    session$elapse(1000)
    # another card added within the pause
    fn <- setdiff(.plan_addable(session$userData$bform$items), "plan_filter")[1L]
    raw("n > 22")
    session$setInputs(b_add_pick = fn)
    session$elapse(1000)
    expect_true(fn %in% own_fns(rv$p, "T-AD"))
    expect_identical(where(), "n > 22")
    # another card removed
    raw("n > 33")
    session$setInputs(b_card_remove = list(path = fn, t = 1))
    session$elapse(1000)
    expect_false(fn %in% own_fns(rv$p, "T-AD"))
    expect_identical(where(), "n > 33")
    # the filter itself removed right after its edit: it stays away
    raw("n > 44")
    session$setInputs(b_card_remove = list(path = "plan_filter", t = 2))
    session$elapse(1000)
    expect_false("plan_filter" %in% own_fns(rv$p, "T-AD"))
  })
})

test_that("a report's content merged item by item: a card only the SPEC has is kept (#827)", {
  it <- function(fn, ...) tflspec::tfl_item(fn, list(...))
  was <- list(it("table_plan", cols = "TRT01A"), it("plan_cells"))
  # the edit changes table_plan and adds plan_levels; the spec has an empty
  # plan_filter() and its own plan_cells argument
  now <- list(it("table_plan", cols = "ARM"), it("plan_cells"), it("plan_levels"))
  spec <- list(it("table_plan", cols = "TRT01A"), it("plan_filter"), it("plan_cells", na = "-"))
  m <- .merge3(spec, was, now)
  expect_identical(vapply(m, function(i) i$fn, ""),
                   c("table_plan", "plan_filter", "plan_cells", "plan_levels"))
  expect_identical(m[[1L]]$args$cols, "ARM")
  expect_identical(m[[3L]]$args$na, "-")
  # an item the edit takes away goes; one the spec took away stays away
  expect_identical(vapply(.merge3(spec, was, list(it("table_plan", cols = "ARM"))),
                          function(i) i$fn, ""), c("table_plan", "plan_filter"))
  expect_identical(vapply(.merge3(list(it("table_plan", cols = "TRT01A")), was,
                                  list(it("table_plan", cols = "ARM"), it("plan_cells"))),
                          function(i) i$fn, ""), "table_plan")
  # the same verbs in the same order: as before, item by item
  expect_identical(.merge3(was, was, now), now)
  expect_identical(.merge3(list(it("table_plan", cols = "TRT01A"), it("plan_cells", na = "-")),
                           was, list(it("table_plan", cols = "ARM"), it("plan_cells")))[[2L]]$args$na,
                   "-")
})

test_that("an empty card added stays when the report is edited after it (#827)", {
  skip_on_cran()
  local_home()
  p <- add_standard_defaults(add_output(new_planner(), "T-AD", type = "table"), "BS")
  p <- with_plan(p, "T-AD", cols = "TRT01A")
  p <- .spec_set_item(p, "T-AD", "table_plan", list(cols = "TRT01A", rows = list(group = "variable")))
  for (fn in c("plan_filter", "plan_digits", "plan_hide")) {
    q <- .builder_item_write(p, "T-AD", fn, list())
    # (one argument of another item changed after it)
    q <- .spec_set_item(q, "T-AD", "table_plan", list(cols = "ARM", rows = list(group = "variable")))
    expect_true(fn %in% .content_fns(q$spec$outputs[["T-AD"]]$content), info = fn)
  }
})

test_that("a second cell look is added, written beside the first and taken back (tflplanner#1513)", {
  skip_on_cran()
  local_home()
  s <- add_dirty_study("T-AD")
  s$planner <- .builder_item_write(s$planner, "T-AD", "plan_cell_style", list(cols = "row_label", bold = TRUE))
  save_study(s)
  f <- file.path(s$path, "spec", "outputs", "T-AD.yml")
  looks <- function(p) Filter(function(it) it$fn == "plan_cell_style", builder_items(p, "T-AD"))
  shiny::testServer(server_for("BS"), {
    add_dirty_open(session, "T-AD")
    rv <- session$userData$rv
    session$setInputs(save = 1)
    session$elapse(1000)
    expect_true("plan_cell_style" %in% .plan_addable(session$userData$bform$items))
    session$setInputs(b_add_pick = "plan_cell_style")
    session$elapse(1000)
    expect_false(is.null(.builder_item_at(session$userData$bform$items, "plan_cell_style#2")))
    # (the first one is as it was)
    expect_true(isTRUE(looks(rv$p)[[1L]]$args$bold))
    # taken away again: gone
    session$setInputs(b_card_remove = list(path = "plan_cell_style#2", t = 1))
    session$elapse(1000)
    expect_null(.builder_item_at(session$userData$bform$items, "plan_cell_style#2"))
    session$setInputs(b_add_pick = "plan_cell_style")
    session$elapse(1000)
    # (nothing written till the call can be made: the card says what it needs,
    # and keeps what was typed when the form is drawn again)
    expect_length(looks(rv$p), 1L)
    expect_match(output$builder_form$html, "Not written yet: give a look", fixed = TRUE)
    field <- function(x) paste0("b", session$userData$bform$n, "_card_plan_cell_style_2", x)
    do.call(session$setInputs, stats::setNames(list("row_label"), field("__cols")))
    session$elapse(1000)
    expect_length(looks(rv$p), 1L)
    session$setInputs(b_add_pick = "plan_hide")
    session$elapse(1000)
    expect_identical(.builder_item_at(session$userData$bform$items, "plan_cell_style#2")$args,
                     list(cols = "row_label"))
    v <- stats::setNames(list("row_label", "TRUE"),
                         paste0("b", session$userData$bform$n, "_card_plan_cell_style_2", c("__cols", "__italic")))
    do.call(session$setInputs, v)
    session$elapse(1000)
    expect_length(looks(rv$p), 2L)
    session$setInputs(save = 2)
    session$elapse(1000)
  })
  again <- open_study("BS")$planner
  expect_length(looks(again), 2L)
  expect_true(isTRUE(looks(again)[[1L]]$args$bold))
  expect_true(isTRUE(looks(again)[[2L]]$args$italic))
  shiny::testServer(server_for("BS"), {
    add_dirty_open(session, "T-AD")
    session$setInputs(b_card_remove = list(path = "plan_cell_style#2", t = 2))
    session$elapse(1000)
    session$setInputs(save = 3)
  })
  one <- looks(open_study("BS")$planner)
  expect_length(one, 1L)
  expect_identical(one[[1L]]$args, looks(s$planner)[[1L]]$args)
  expect_false(any(grepl("italic", readLines(f), fixed = TRUE)))
})

test_that("a named set of cell rows chosen on the plan_cells() card is written, and taken back", {
  skip_on_cran()
  local_home()
  s <- add_dirty_study("T-AD")
  save_study(s)
  f <- file.path(s$path, "spec", "outputs", "T-AD.yml")
  cells <- function(p) .builder_args(builder_items(p, "T-AD"), "plan_cells")
  preset <- names(cell_presets())[1L]
  # (the preset's part: the continuous rows)
  want <- cells(add_preset(s$planner, "T-AD", preset))$continuous
  expect_false(identical(want, cells(s$planner)$continuous))
  shiny::testServer(server_for("BS"), {
    add_dirty_open(session, "T-AD")
    rv <- session$userData$rv
    session$setInputs(save = 1)
    session$elapse(1000)
    session$setInputs(b_cell_set = preset)
    session$elapse(1000)
    expect_identical(cells(rv$p)$continuous, want)
    session$setInputs(save = 2)
    session$elapse(1000)
  })
  expect_identical(cells(open_study("BS")$planner)$continuous, want)
})
