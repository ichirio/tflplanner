# The study's figure style: defaults.yml `figure_style:`, the study's copy
# of the company's (tflspec#1051 step 1)

fs_dflt <- function(s) file.path(s$path, "spec", "defaults.yml")

test_that("a new study gets the company's figure style in its defaults.yml; tflspec reads it", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_study("FS1", planner = add_output(new_planner(), "T1", description = "a table")))
  txt <- readLines(fs_dflt(s), encoding = "UTF-8")
  expect_true(any(grepl("^figure_style:", txt)))
  expect_true(.has_fig_style(s$planner))
  # tflspec reads the block as the study's figure style
  st <- .study_spec_read(s$path)
  expect_true(length(st$figure_style$settings) > 0L)
  # the study's tables are the company's
  co <- .std_fig_style()
  fs <- .study_fig_style(s$planner)
  for (k in c("settings", "colors", "markers")) {
    cols <- setdiff(names(fs[[k]]), "note")
    a <- as.data.frame(lapply(co[[k]][cols], as.character), stringsAsFactors = FALSE)
    a[is.na(a)] <- NA_character_
    b <- fs[[k]][cols]
    a[] <- lapply(a, function(v) ifelse(!is.na(v) & !nzchar(v), NA_character_, v))
    rownames(a) <- rownames(b) <- NULL
    expect_identical(b, a, label = k)
  }
  # the study opened again: nothing copied again, nothing said
  expect_no_message(s2 <- open_study("FS1"))
  expect_identical(readLines(fs_dflt(s2), encoding = "UTF-8"), txt)
})

test_that("a study with no figure style gets the company's at its open, once; its own copy is what its figures take", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(create_study("FS2", planner = add_output(new_planner(), "T1", description = "a table")))
  # a study made before #1051: no figure_style: in its defaults.yml
  p <- .spec_ensure(s$planner)
  dflt <- file.path("spec", "defaults.yml")
  p$spec$text[[dflt]] <- .set_study_block(p$spec$text[[dflt]], "figure_style")
  p$spec$study$figure_style <- list()
  s$planner <- p
  s <- suppressMessages(save_study(s))
  expect_false(any(grepl("^figure_style:", readLines(fs_dflt(s)))))
  expect_false(.has_fig_style(s$planner))
  # with none, the company's
  expect_identical(.study_fig_style(s$planner), .std_fig_style())
  # its open copies the company's, and says so
  expect_message(s <- open_study("FS2"), "figure style was copied", fixed = TRUE)
  expect_true(any(grepl("^figure_style:", readLines(fs_dflt(s)))))
  expect_true(.has_fig_style(s$planner))
  expect_true(isTRUE(attr(s, "fig_style_copied")))
  # the state was told: the next open finds no change made outside
  expect_no_message(s <- open_study("FS2"))
  expect_identical(s$spec$status, "same")

  # the study's own value: what fig_setup.R and the figures' size take
  p <- .spec_ensure(s$planner)
  txt <- p$spec$text[[dflt]]
  old <- .defaults_block_read(txt[.study_block_range(txt, "figure_style")])$figure_style
  own <- old
  own$settings <- c(own$settings, list(list(key = "width", value = "7.7")))
  block <- c("figure_style:", paste0("  ", strsplit(sub("\n$", "", yaml::as.yaml(own)), "\n", fixed = TRUE)[[1L]]))
  p$spec$text[[dflt]] <- .set_study_block(txt, "figure_style", block)
  p$spec$study$figure_style <- .defaults_block_read(block)$figure_style
  st <- .study_fig_style(p)$settings
  expect_true(any(st$key %in% "width" & st$value %in% "7.7"))
  # fig_setup.R is written from the study's style, not the company's
  expect_true(any(grepl('"7.7"', .fig_setup_code(p), fixed = TRUE)))
  expect_false(any(grepl('"7.7"', .fig_setup_code(s$planner), fixed = TRUE)))
})
