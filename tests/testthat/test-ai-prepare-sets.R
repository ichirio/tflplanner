# The TOC's analysis sets the study does not define (spec: tflplanner
# 6-2-3-6): added to spec/data.yml when ADSL has their flag, else a question

test_that("prepare adds the TOC's ITT to a Start empty study's data.yml (ADSL has ITTFL)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  local_home()
  s <- new_study("ONCO-EMPTY")
  d <- s$path
  expect_false("ITT" %in% tflspec::.study_set_ids(tflspec::tfl_read_study_spec(d)$data))
  dir.create(file.path(d, "adam_onco"))
  for (x in c("adsl", "adae", "adrs", "adlb", "adtte")) {
    df <- getExportedValue("tflspec", x)
    for (v in names(df)) if (is.factor(df[[v]])) df[[v]] <- as.character(df[[v]])
    haven::write_xpt(df, file.path(d, "adam_onco", paste0(x, ".xpt")))
  }
  book <- system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner")
  r <- suppressWarnings(suppressMessages(tfl_ai_prepare(d, book, adam = "adam_onco")))
  expect_identical(r$populations$id, "ITT")
  expect_identical(r$populations$action, "added")
  pops <- tflspec::tfl_read_study_spec(d)$data$populations
  itt <- pops[[match("ITT", vapply(pops, `[[`, "", "id"))]]
  expect_identical(as.character(itt$where), "ITTFL == \"Y\"")
  # again: defined now, not added twice
  r2 <- suppressWarnings(suppressMessages(tfl_ai_prepare(d, book, adam = "adam_onco")))
  expect_identical(nrow(r2$populations), 0L)
})

test_that("a TOC's set with no flag in ADSL becomes a question in its request", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"))
  saveRDS(tflspec::adsl, file.path(d, "adam", "adsl.rds"))
  tfl_ai_study_init(d, adam = "adam", study_id = "ONCO-01")
  toc <- data.frame(output_id = c("T-14-2-1", "T-14-2-2"),
                    population = c("mITT Population", "Safety Population"))
  vars <- data.frame(dataset = "ADSL", variable = c("SAFFL", "ITTFL"), label = NA_character_)
  sets <- .ai_toc_sets(d, toc, vars)
  expect_identical(sets$text, "mITT Population")
  expect_identical(sets$action, "ask")
  b <- .ai_toc_sets_block(sets, "T-14-2-1")
  expect_match(paste(b, collapse = "\n"), "\"mITT Population\" (T-14-2-1): no `MITTFL` in ADSL",
               fixed = TRUE)
  expect_length(.ai_toc_sets_block(sets, "T-14-2-2"), 0L)
})
