# Step 4's page sample: the lines the report will print, and an outdated
# ARD said as step 3 says it

test_that("the sample's header lines are those the program's spec gives, as step 4's form reads them", {
  skip_on_cran()
  home <- local_home()
  p <- suppressMessages(sample_study_copy(home))$planner
  # (the sheets hold reports only: the header comes from the study's page)
  d <- .page_sample_lines(p, "header", "T-14-1-1")
  expect_identical(d$left, .pgs_lines(.pgs_spec(p), "T-14-1-1", "header")$left)
  expect_true("{COMPANY}" %in% d$left)
  # (a report with no preview yet: the lines are there round "(the table)")
  h <- as.character(.page_sample_html(p, "T-14-1-1", "SAMPLE-01", htmltools::div("(the table)")))
  expect_match(h, "rp-page-line head", fixed = TRUE)
  expect_match(h, "(the table)", fixed = TRUE)
  # (the study's tokens filled, as the program fills them)
  expect_false(grepl("{COMPANY}", h, fixed = TRUE))
})

test_that("an outdated ARD's last table is shown dimmed under one line; with none, the line alone", {
  t <- identity
  h <- as.character(.stale_ui(htmltools::tags$table("T"), t))
  expect_match(h, "Changed since: the ARD is outdated", fixed = TRUE)
  expect_match(h, "opacity: .4", fixed = TRUE)
  h <- as.character(.stale_ui(NULL, t))
  expect_match(h, "Changed since: the ARD is outdated", fixed = TRUE)
  expect_false(grepl("opacity", h, fixed = TRUE))
})

test_that("step 4's page sample says an outdated ARD (in .stale_ui()'s line, step 3's)", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  o <- tflspec::tfl_output("T-DM1", "table", template = list(
    name = "tflspec_v1/t_dm_baseline", population = "SAF", by = "TRT01A",
    continuous = "AGE", categorical = "SEX"))
  s$planner <- suppressMessages(.spec_add_template(s$planner, o, population = "SAF"))
  s <- suppressMessages(save_study(s, home = home))
  testthat::local_mocked_bindings(ard_preview_state = function(...) "outdated")
  shiny::testServer(server_for(s$meta$study_id), {
    session$setInputs(target = "T-DM1", nav = "make", step = "page")
    session$elapse(1000)
    expect_match(output$page_sample$html, "Changed since: the ARD is outdated", fixed = TRUE)
  })
})

test_that("a count of the review reads as words with its number", {
  ja <- function(x) tr(x, "ja")
  expect_identical(.review_count(2L, "hand", ja), "\u624b\u3067\u8a2d\u5b9a 2")
  expect_identical(.review_count(2L, "hand", identity), "2 to set by hand")
})

test_that("a page's layers are read once for one drawing, and anew for the next (#1203)", {
  skip_on_cran()
  home <- local_home()
  p <- suppressMessages(sample_study_copy(home))$planner
  # (written before the reads are counted: the writer reads the layers itself)
  p2 <- .pgs_set_token(p, "T-14-1-1", "OUTPUT_TITLE", "A new title")
  reads <- 0L
  read <- .pgs_layers_read
  testthat::local_mocked_bindings(.pgs_layers_read = function(sp, target) {
    reads <<- reads + 1L
    read(sp, target)
  })
  h <- as.character(.page_form_ui(p, "T-14-1-1", identity))
  expect_identical(reads, 1L)
  # (the next drawing reads them again, and shows what changed: the title
  # and, in the other lines' grey texts, what it now prints)
  h2 <- as.character(.page_form_ui(p2, "T-14-1-1", identity))
  expect_identical(reads, 2L)
  expect_false(grepl("A new title", h, fixed = TRUE))
  expect_match(h2, "A new title", fixed = TRUE)
  # (a change taken back, and another report: their own)
  expect_identical(as.character(.page_form_ui(p, "T-14-1-1", identity)), h)
  expect_false(grepl("A new title", as.character(.page_form_ui(p2, "T-14-3-1", identity)), fixed = TRUE))
  # (nothing kept after a drawing, one that stops included)
  try(.pgs_keep_layers(stop("no")), silent = TRUE)
  expect_false(isTRUE(.pgs_layers_kept$on))
  expect_null(.pgs_layers_kept$kept)
})

test_that("a study's own token reaches the form and the sample of a report after it is changed", {
  skip_on_cran()
  home <- local_home()
  p <- suppressMessages(sample_study_copy(home))$planner
  sample <- function(p) as.character(.pgs_keep_layers(.page_sample_html(p, "T-14-1-1", "S", "body")))
  before <- sample(p)
  p2 <- .pgs_set_token(p, NA_character_, "COMPANY", "Another Company")
  expect_false(grepl("Another Company", before, fixed = TRUE))
  expect_match(sample(p2), "Another Company", fixed = TRUE)
  expect_match(as.character(.page_form_ui(p2, "T-14-1-1", identity)), "Another Company", fixed = TRUE)
  expect_identical(gsub("[0-9]{2}:[0-9]{2}", "", sample(p)), gsub("[0-9]{2}:[0-9]{2}", "", before))
})

test_that("a report's analysis set and section are its tokens unless a row says them", {
  x <- add_output(add_output(new_planner(), "T-1", type = "table"), "T-2", type = "table")
  x <- .set_toc_key(x, "section", list(`T-1` = "Safety", `T-2` = "Efficacy"))
  tk <- function(x) {
    d <- .with_population_tokens(x)$sheets$tokens
    d[d$name %in% "OUTPUT_SECTION", c("output_id", "value")]
  }
  expect_identical(tk(x)$value, c("Safety", "Efficacy"))
  # (T-2's own row wins; then one for every report)
  y <- .pgs_set_token(x, "T-2", "OUTPUT_SECTION", "Its own")
  expect_setequal(paste(tk(y)$output_id, tk(y)$value), c("T-1 Safety", "T-2 Its own"))
  y <- .pgs_set_token(x, NA_character_, "OUTPUT_SECTION", "All")
  expect_identical(tk(y)$value, "All")
})
