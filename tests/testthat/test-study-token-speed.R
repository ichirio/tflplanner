# The study's tokens (COMPANY ...) are study.yml's and study_setup.R's: a
# change of one bridges no report and makes no program again (#749) -- and
# the files are those of the whole work.

test_that("a token set, changed, emptied and removed writes the files the whole work writes, and does no report's work", {
  skip_on_cran()
  skip_if_quick()
  local_home()
  steps <- list(set = "Fictional Pharma", changed = "Another Fictional Pharma", nothing = "''",
                back = "Fictional Pharma", removed = NA)
  bridge <- .spec_bridge
  prog <- program_code
  run <- function() {
    s <- suppressMessages(sample_study_copy())
    s <- suppressMessages(save_study(s))
    n <- c(bridge = 0L, prog = 0L)
    local_mocked_bindings(
      .spec_bridge = function(...) {
        n[["bridge"]] <<- n[["bridge"]] + 1L
        bridge(...)
      },
      program_code = function(...) {
        n[["prog"]] <<- n[["prog"]] + 1L
        prog(...)
      })
    out <- lapply(steps, function(v) {
      n[] <<- 0L
      s$planner <<- set_study_token(s$planner, "COMPANY", v)
      s <<- suppressMessages(save_study(s))
      f <- list.files(s$path, recursive = TRUE, all.files = TRUE)
      f <- f[grepl("^(spec|programs)/.*[.](yml|R)$", f) & !grepl("(^|/)[.]", f)]
      text <- lapply(stats::setNames(f, f), function(r) readLines(file.path(s$path, r), encoding = "UTF-8", warn = FALSE))
      yml <- readLines(file.path(s$path, "study.yml"), encoding = "UTF-8", warn = FALSE)
      list(n = n, text = c(text, list(study.yml = yml[!startsWith(yml, "updated:")])), setup = .report_setup_hash(s$path))
    })
    unregister_study(s$meta$study_id)
    unlink(s$path, recursive = TRUE)
    out
  }
  empty <- function() {
    for (e in .spec_base_cache$entries) unlink(e$was$dir, recursive = TRUE)
    .spec_base_cache$entries <- NULL
    rm(list = ls(.program_cache, all.names = TRUE), envir = .program_cache)
  }
  empty()
  fast <- run()
  empty()
  whole <- local({
    local_mocked_bindings(.own_token_rows = function(d) d, .program_key_tokens = function(tk) tk,
                          .code_hash_get = function(...) NULL)
    run()
  })
  for (k in names(steps)) {
    expect_identical(names(fast[[k]]$text), names(whole[[k]]$text), label = k)
    for (f in names(whole[[k]]$text)) expect_identical(fast[[k]]$text[[f]], whole[[k]]$text[[f]], label = paste(k, f))
    expect_identical(fast[[k]]$n[["bridge"]], 0L, label = paste(k, "bridges"))
  }
  # (the whole work was done there, so the comparison says something)
  # (a token is the object's: no bridge of the tables in either, which was the old writer's whole work)
  expect_identical(whole$changed$n[["bridge"]], 0L)
  expect_gt(whole$changed$n[["prog"]], 10L)
  expect_identical(fast$changed$n[["prog"]], 0L)
  # the new value is in the setup, which the reports made with the old one
  # are measured by: they are outdated
  has <- function(x, v) any(grepl(v, x$text[["programs/study_setup.R"]], fixed = TRUE))
  expect_true(has(fast$changed, "Another Fictional Pharma"))
  expect_false(has(fast$set, "Another Fictional Pharma"))
  expect_false(identical(fast$changed$setup, fast$set$setup))
})

test_that("a token whose value reaches a program stays in its key", {
  local_mocked_bindings(.code_context = list2env(list(opts = list(tflspec.study_setup = TRUE), root = NULL)))
  tk <- list(COMPANY = "Fictional Pharma", STATUS = "DRAFT", OUTPUT_KIND_TABLE = "Tabelle", EMPTY = "", BLANK = "' '",
             NONE = "(none)", BREAK = "\\n")
  k <- .program_key_tokens(tk)
  expect_identical(names(k), names(tk))
  expect_identical(k[3:7], tk[3:7])
  expect_identical(k$COMPANY, k$STATUS)
  expect_false(identical(k$COMPANY, tk$COMPANY))
  # the sheet's rows: the study's only
  d <- data.frame(output_id = c(NA, "T-1", NA), name = c("COMPANY", "COMPANY", "OUTPUT_KIND_TABLE"),
                  value = c("Fictional Pharma", "Own Pharma", "Tabelle"))
  r <- .program_key_token_rows(d)
  expect_identical(r$value, c("a value", "Own Pharma", "Tabelle"))
  # (a row whose name is not given yet stops nothing)
  d$name[1L] <- NA
  expect_identical(.program_key_token_rows(d)$value, d$value)
  # programs written without the study's setup say the values themselves
  .code_context$opts <- list(tflspec.study_setup = NULL)
  expect_identical(.program_key_tokens(tk), tk)
})

test_that("a kind's word set on the study is a new program", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  s <- suppressMessages(save_study(s))
  id <- "T-14-1-1"
  if (!id %in% output_ids(s$planner)) id <- output_ids(s$planner)[1L]
  a <- .program_def_md5(s$planner, id)
  expect_identical(.program_def_md5(set_study_token(s$planner, "COMPANY", "B"), id),
                   .program_def_md5(set_study_token(s$planner, "COMPANY", "C"), id))
  expect_false(identical(.program_def_md5(set_study_token(s$planner, "OUTPUT_KIND_TABLE", "B"), id), a))
  expect_false(identical(.program_def_md5(set_study_token(s$planner, "OUTPUT_KIND_TABLE", "B"), id),
                         .program_def_md5(set_study_token(s$planner, "OUTPUT_KIND_TABLE", "C"), id)))
})

test_that("the open report's page picture shows the company as it is typed", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  suppressMessages(save_study(s))
  id <- output_ids(s$planner)[1L]
  suppressWarnings(shiny::testServer(server_for(s$meta$study_id), {
    session$setInputs(nav = "make", target = id)
    session$setInputs(tok_COMPANY = "Fictional Pharma One")
    one <- paste(unlist(output$page_sample), collapse = "\n")
    session$setInputs(tok_COMPANY = "Fictional Pharma Two")
    two <- paste(unlist(output$page_sample), collapse = "\n")
    expect_match(one, "Fictional Pharma One", fixed = TRUE)
    expect_match(two, "Fictional Pharma Two", fixed = TRUE)
    expect_false(grepl("Fictional Pharma One", two, fixed = TRUE))
  }))
})
