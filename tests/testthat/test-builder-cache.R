# The table builder's form kept by report (tflplanner#1203 G2): drawn again
# from the cache while the report is the same, drawn anew after any change

test_that("the cache key: an edit, a study-level row, the ARD and the language each make another", {
  p <- add_standard_defaults(add_output(add_output(new_planner(), "T-A", type = "table"),
                                        "T-B", type = "table"), "BS")
  k <- function(p, m = list(by = "TRT01A"), lang = "en", ...) .bform_cache_key(p, "T-A", m, lang, ...)
  k0 <- k(p)
  expect_false(is.null(k0))
  expect_identical(k(p), k0)
  # an edit of the report
  p1 <- p
  p1$outputs$description[p1$outputs$output_id == "T-A"] <- "Another title"
  expect_false(identical(k(p1), k0))
  # a study-level row (no report's own: read by every report)
  sh <- names(Filter(function(d) is.data.frame(d) && "output_id" %in% names(d) && nrow(d), p$sheets))
  expect_true(length(sh) > 0L)
  p2 <- p
  d <- p2$sheets[[sh[[1L]]]]
  row <- d[1L, , drop = FALSE]
  row$output_id <- NA_character_
  p2$sheets[[sh[[1L]]]] <- rbind(d, row)
  expect_false(identical(k(p2), k0))
  # the ARD, the language, the cards added or switched off here
  expect_false(identical(k(p, m = list(by = "SEX")), k0))
  expect_false(identical(k(p, lang = "ja"), k0))
  expect_false(identical(k(p, added = "plan_compare"), k0))
  expect_false(identical(k(p, off = "plan_total"), k0))
  # (another report's edit: the outputs are read by every report -- drawn anew)
  p3 <- p
  p3$outputs$description[p3$outputs$output_id == "T-B"] <- "B"
  expect_false(identical(k(p3), k0))
})

test_that("a field under 'More settings' goes with Discard, and does not come back with a form kept", {
  skip_on_cran()
  skip_if_not_installed("cards")
  local_home()
  p <- new_planner()
  for (id in c("T-1", "T-2")) p <- add_output(p, id, type = "table")
  s <- suppressMessages(create_study("KF1", series = "tflspec_v1", planner = add_standard_defaults(p, "KF1")))
  ard <- cards::ard_stack(cards::ADSL, .by = TRT01A,
                          cards::ard_continuous(variables = c(AGE, BMIBL)),
                          cards::ard_categorical(variables = SEX), .overall = TRUE)
  data <- rtfreporter::normalize_ard(ard)
  for (id in c("T-1", "T-2")) {
    f <- .meta_file(s, id)
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    saveRDS(ard_meta(ard, data), f)
    saveRDS(data, sub("[.]rds$", "_data.rds", f))
  }
  shiny::testServer(server_for("KF1"), {
    rv <- session$userData$rv
    bf <- session$userData$bform
    set <- function(...) {
      v <- list(...)
      names(v) <- paste0("b", bf$n, "_", names(v))
      do.call(session$setInputs, v)
      session$elapse(1000)
      session$flushReact()
    }
    # (what the page sends for a form drawn: the fields on it, as drawn; one
    # under the fold is not on it)
    drawn <- function() {
      session$elapse(1000)
      session$flushReact()
      set(key = "TRT01A", vars = bf$st$variables$variable, value = "stat", cat = bf$st$cat_format,
          card_plan_style__align_count_pct = TRUE, card_plan_blanks__where = "between_groups",
          card_plan_blanks__first = TRUE, card_plan_blanks__last = FALSE, card_plan_blanks__counted = TRUE)
    }
    style <- function() .builder_args(builder_items(rv$p, "T-1"), "plan_style")$cell_valign
    session$setInputs(target = "T-1", nav = "make", step = "content", content_nav = "content",
                      table_nav = "builder")
    drawn()
    session$setInputs(save = 1)
    session$setInputs(target = "T-2")
    drawn()
    session$setInputs(save = 2)
    session$setInputs(target = "T-1")
    drawn()
    session$setInputs(save = 3)
    expect_null(style())
    n <- bf$n
    # another report and back, nothing touched: the form kept, drawn again
    session$setInputs(target = "T-2")
    drawn()
    session$setInputs(target = "T-1")
    drawn()
    expect_identical(bf$n, n)
    # set, then discarded: it stays away
    set(card_plan_style__cell_valign = "top")
    expect_identical(style(), "top")
    session$setInputs(discard = 1)
    session$setInputs(discard_ok = 1)
    drawn()
    expect_null(style())
    expect_false(session$userData$dirty())
    # set and saved, then cleared in a form drawn since: the report is what
    # it was at the first drawing, whose form must not bring the value back
    set(card_plan_style__cell_valign = "top")
    session$setInputs(save = 4)
    session$setInputs(target = "T-2")
    drawn()
    session$setInputs(target = "T-1")
    drawn()
    set(card_plan_style__cell_valign = "top")
    set(card_plan_style__cell_valign = "")
    expect_null(style())
    session$setInputs(save = 5)
    session$setInputs(target = "T-2")
    drawn()
    session$setInputs(target = "T-1")
    drawn()
    expect_null(style())
  })
})
