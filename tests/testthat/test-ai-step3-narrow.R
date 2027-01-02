# At 1024 px: step 3's buttons do not break inside, WARNING (no program yet)
# is WARNING and its bracket whole on a line of its own, in the darker warning
# colour; step 4's cell has the same two lines

test_that("the cell of a warning whose program cannot be made yet: WARNING, then the bracket whole", {
  for (x in c("WARNING (no program yet)", "WARNING（まだプログラムを作れません）")) {
    cell <- .ai_noprog_cell(x)
    html <- as.character(htmltools::tagList(cell))
    expect_match(html, "^WARNING\\s*<br\\s*/?>", info = x)
    expect_match(html, "<span class=\"text-break\">", fixed = TRUE, info = x)
    expect_match(html, sub("^WARNING\\s*", "", x), fixed = TRUE, info = x)
    # (step 4's HTML cell says the same)
    h4 <- .ai_status_cells(x, "warning", "T-1", NULL)
    expect_match(h4, "^WARNING<br><span class=\"text-break\">", info = x)
  }
  # a plain WARNING, ERROR and OK are left as they are
  expect_identical(.ai_status_cells(c("WARNING", "ERROR", "OK"), c("warning", "error", "ok"), c("a", "b", "c"), NULL),
                   c("WARNING", "ERROR", "OK"))
  expect_identical(.ai_noprog_cell("ERROR"), "ERROR")
})

test_that("step 3's table has its buttons in one column that does not break and its warning in the darker colour", {
  src <- test_path("..", "..", "R", "ai_draft_ui_server.R")
  skip_if_not(file.exists(src), "source not available (installed package)")
  code <- paste(readLines(src, encoding = "UTF-8"), collapse = "\n")
  expect_match(code, "WARNING = \"text-warning-emphasis\"", fixed = TRUE)
  expect_match(code, "shiny::tags$td(class = \"text-nowrap\", shiny::div(class = \"d-flex flex-column align-items-start gap-1\", fix_btn(i)))", fixed = TRUE)
  expect_match(code, "style = \"overflow-wrap: anywhere; min-width: 8rem;\"", fixed = TRUE)
  # step 4: the check column has room for the bracket
  w <- vapply(.ai_list_col_defs(), function(x) as.numeric(sub("%", "", x$width)), 0)
  expect_gte(w[[6L]], 17)
  expect_lte(sum(w), 100)
})

test_that("the word WARNING as text has one colour: text-warning-emphasis (dots keep the plain class)", {
  # (covr puts its counters into the functions this reads)
  skip_on_covr()
  # (each file's one function; an installed package has no R/ sources: the
  # function as the namespace has it, its lines joined)
  src <- function(f) {
    path <- testthat::test_path("..", "..", "R", f)
    if (file.exists(path)) return(paste(readLines(path, warn = FALSE), collapse = "\n"))
    fn <- get(paste0(".", sub("[.]R$", "", f)), envir = asNamespace("tflplanner"))
    gsub("\\s+", " ", paste(deparse(fn, width.cutoff = 500L), collapse = " "))
  }
  expect_match(src("srv_ard_own.R"), 'warning = "text-warning-emphasis"', fixed = TRUE)
  expect_match(src("srv_double.R"), '"text-danger" else "text-warning-emphasis"', fixed = TRUE)
  expect_match(src("srv_ard_data.R"), '"text-danger" else "text-warning-emphasis"', fixed = TRUE)
  expect_identical(unname(.review_level_text_class[["check"]]), "text-warning-emphasis")
  expect_identical(unname(.review_level_class[["check"]]), "text-warning")
})

test_that("step 3's header 'Check' does not stand one letter to a line, and step 4's bracket may break inside its column", {
  src <- test_path("..", "..", "R", "ai_draft_ui_server.R")
  skip_if_not(file.exists(src), "source not available (installed package)")
  code <- paste(readLines(src, encoding = "UTF-8"), collapse = "\n")
  expect_match(code, "function(h) shiny::tags$th(class = \"text-nowrap\", h)", fixed = TRUE)
  # (no space in a Japanese bracket: it breaks inside the column rather than run under the next one)
  expect_match(as.character(htmltools::tagList(.ai_noprog_cell("WARNING\uff08\u307e\u3060\uff09"))), "text-break", fixed = TRUE)
})
