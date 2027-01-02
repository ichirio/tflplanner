# The study's definition replaced by another state of it (its files read
# again, a question answered): what the screens keep of the one before goes

skip_on_cran()

test_that("the files read again: an open card's next edit does not write back what the card held before", {
  skip_if_not_installed("cards")
  ard <- cards::ard_stack(cards::ADSL, .by = TRT01A,
                          cards::ard_continuous(variables = c(AGE, BMIBL)),
                          cards::ard_categorical(variables = SEX), .overall = TRUE)
  data <- rtfreporter::normalize_ard(ard)
  for (way in c("reload", "files")) {
    local_home()
    s <- suppressMessages(create_study("RP1", series = "tflspec_v1", planner = add_standard_defaults(
      add_output(new_planner(), "T-1", type = "table"), "RP1")))
    f <- .meta_file(s, "T-1")
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    saveRDS(ard_meta(ard, data), f)
    saveRDS(data, sub("[.]rds$", "_data.rds", f))
    shiny::testServer(server_for("RP1"), {
      rv <- session$userData$rv
      bf <- session$userData$bform
      set <- function(...) {
        v <- list(...)
        names(v) <- paste0("b", bf$n, "_", names(v))
        do.call(session$setInputs, v)
        session$elapse(1000)
        session$flushReact()
      }
      drawn <- function(align) {
        session$elapse(1000)
        session$flushReact()
        # (an argument the card was drawn with has its field on the page)
        v <- .builder_args(bf$items, "plan_style")["cell_valign"]
        v <- Filter(Negate(is.null), list(card_plan_style__cell_valign = unlist(v)))
        do.call(set, c(v, list(
          key = "TRT01A", vars = bf$st$variables$variable, value = "stat", cat = bf$st$cat_format,
          card_plan_style__align_count_pct = align, card_plan_blanks__where = "between_groups",
          card_plan_blanks__first = TRUE, card_plan_blanks__last = FALSE, card_plan_blanks__counted = TRUE)))
      }
      style <- function() .builder_args(builder_items(rv$p, "T-1"), "plan_style")
      session$setInputs(target = "T-1", nav = "make", step = "content", content_nav = "content",
                        table_nav = "builder")
      drawn(TRUE)
      set(card_plan_style__align_count_pct = FALSE)
      session$setInputs(save = 1)
      expect_false(session$userData$dirty())
      expect_null(style()$cell_valign)
      # the card's argument and the title written in the report's file by hand
      y <- file.path(rv$study$path, "spec", "outputs", "T-1.yml")
      o <- tflspec::tfl_read_output(y)
      k <- which(vapply(o$content, function(it) identical(it$fn, "plan_style"), NA))
      o$content[[k]]$args$cell_valign <- "top"
      tflspec::tfl_write_output(o, y)
      if (way == "files") {
        # (the same report changed here too: asked, the files' version kept)
        rv$p <- .pgs_set_line(rv$p, "T-1", "titles", "1", center = "Mine")
        o$page$titles[["1"]]$center <- "Theirs"
        tflspec::tfl_write_output(o, y)
      }
      n <- bf$n
      session$setInputs(spec_reload = 1)
      if (way == "files") {
        expect_false(is.null(rv$spec_merge))
        session$setInputs(merge_files = 1)
      }
      expect_identical(style()$cell_valign, "top", info = way)
      # another field of the open card (drawn again: sent as drawn)
      if (bf$n > n) drawn(FALSE)
      set(card_plan_style__align_count_pct = TRUE)
      expect_true(session$userData$dirty(), info = way)
      expect_identical(style()$cell_valign, "top", info = way)
    })
  }
})

test_that("the result of 'Run the code' goes with the code, the data it reads and the study", {
  local_home()
  p <- add_output(new_planner(), "F-1", type = "figure")
  p <- set_step_code(p, "F-1", "content", "content <- 1")
  s1 <- new_study("RC1", planner = p)
  new_study("RC2", planner = p)
  local_mocked_bindings(preview_code = function(study, output_id, ...) list(error = NULL, content = NULL, log = ""))
  shiny::testServer(server_for("RC1"), {
    rv <- session$userData$rv
    session$setInputs(target = "F-1", nav = "make", step = "content", content_nav = "content")
    html <- function() output$cc_result$html
    session$setInputs(cc_run = 1)
    expect_match(html(), "It ran", fixed = TRUE)
    # an edit of something else leaves it
    rv$p <- .set_report_label(rv$p, "F-1", "another")
    session$flushReact()
    expect_match(html(), "It ran", fixed = TRUE)
    # the code changed
    session$setInputs(cc_code = "content <- stop('no')")
    expect_identical(step_code(rv$p, "F-1", "content"), "content <- stop('no')")
    expect_no_match(html(), "It ran", fixed = TRUE)
    # the same report's ID in another study
    session$setInputs(cc_run = 2)
    expect_match(html(), "It ran", fixed = TRUE)
    session$setInputs(save = 1)
    k <- match("RC2", list_studies()$study_id)
    session$setInputs(studies_rows_selected = k, studies_dbl = k)
    expect_identical(rv$study$meta$study_id, "RC2")
    expect_identical(session$userData$current(), "F-1")
    expect_no_match(html(), "It ran", fixed = TRUE)
  })
})

test_that("the result of 'Run the code' goes with the setup the code reads, not with the widths a save fills", {
  local_home()
  p <- add_output(new_planner(), "T-1", type = "table")
  p <- set_step_code(p, "T-1", "data", "data <- 1")
  new_study("RC3", planner = p)
  local_mocked_bindings(preview_code = function(study, output_id, ...) list(error = NULL, content = NULL, log = ""))
  shiny::testServer(server_for("RC3"), {
    rv <- session$userData$rv
    session$setInputs(target = "T-1", nav = "make", step = "content", content_nav = "content")
    html <- function() output$dc_result$html
    session$setInputs(dc_run = 1)
    expect_match(html(), "It ran", fixed = TRUE)
    p <- rv$p
    k <- length(p$spec$outputs[["T-1"]]$content) + 1L
    p$spec$outputs[["T-1"]]$content[[k]] <- list(fn = "plan_columns", args = list(widths = c(3, 2)))
    rv$p <- p
    session$flushReact()
    expect_match(html(), "It ran", fixed = TRUE)
    # a line more in the setup the code starts with
    session$setInputs(save = 1)
    session$setInputs(dc_run = 2)
    expect_match(html(), "It ran", fixed = TRUE)
    session$setInputs(pf_open = 1)
    session$setInputs(pf_do = list(do = "save", shown = .study_user_path(), text = "cutoff <- 1"))
    expect_no_match(html(), "It ran", fixed = TRUE)
  })
})
