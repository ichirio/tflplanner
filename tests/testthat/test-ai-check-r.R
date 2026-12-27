# The R functions an AI-written draft may use (spec 6-4-5 ... 6-4-5-13,
# 6-2-6-1, 6-4-1-4, 6-4-1-4-1, 6-4-3-1..2, 6-5-1-2..4): tfl_ai_check_r() on
# the drafts in ai/spec/outputs/, over tflspec's tfl_spec_r_exprs(), against
# inst/ai/r_allowlist.csv.  The drafts' code would write nothing if it ran:
# fictional, and it must not run.

test_that("6-4-1-4, 6-4-1-6, 6-4-3-1, 6-4-3-2: a draft calling Sys.getenv() is an error, not built, repaired", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- ra_study(withr::local_tempdir())
  res <- suppressMessages(tfl_ai_run(d, rtf = FALSE, requests = "demographics-1"))
  r <- res$reports[res$reports$output_id == "T-14-1-1", , drop = FALSE]
  expect_identical(r$status, "error")
  expect_match(r$problems_text, "`Sys.getenv()`", fixed = TRUE)
  expect_match(r$problems_text, "analysis$AGE$where", fixed = TRUE)
  # nothing built from it
  expect_true(is.na(r$built))
  # the repair names the function and the place, and points to the list
  rp <- paste(readLines(file.path(d, r$repair), encoding = "UTF-8"), collapse = "\n")
  expect_match(rp, "`Sys.getenv()`", fixed = TRUE)
  expect_match(rp, "T-14-1-1 R analysis$AGE$where", fixed = TRUE)
  expect_match(rp, "AGENTS.md` (*R functions a draft may use*)", fixed = TRUE)
})

test_that("6-5-1-2, 6-5-1-3, 6-5-1-4, 6-1-6-3: such a draft is refused by tfl_ai_adopt(), dry run too, and step 4 says so", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- ra_study(withr::local_tempdir())
  dr <- tfl_ai_adopt(d, "T-14-1-1", dry_run = TRUE)
  expect_identical(dr$status, "refused")
  res <- suppressMessages(tfl_ai_adopt(d, "T-14-1-1"))
  expect_identical(res$status, "refused")
  expect_match(res$problem, "`Sys.getenv()`", fixed = TRUE)
  expect_match(res$problem, "analysis$AGE$where", fixed = TRUE)
  expect_false(file.exists(file.path(d, "spec", "outputs", "T-14-1-1.yml")))
  # 6-1-6-3: step 4's list shows it not adoptable, the function named
  l <- .ai_list(d)
  i <- which(l$output_id == "T-14-1-1")
  expect_false(.ai_adoptable(l)[i])
  expect_match(l$problem[i], "`Sys.getenv()`", fixed = TRUE)
})

test_that("the refused drafts of a list are checked in one pass, each its own problem", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- ra_study(withr::local_tempdir())
  od <- file.path(d, "ai", "spec", "outputs")
  # two clean copies of the refused draft, under ids of their own
  y <- readLines(file.path(od, "T-14-1-1.yml"), encoding = "UTF-8")
  clean <- grep("Sys.getenv", y, fixed = TRUE, invert = TRUE, value = TRUE)
  for (id in c("T-14-1-1A", "T-14-1-1B")) {
    writeLines(sub("^id: .*$", paste("id:", id), clean), file.path(od, paste0(id, ".yml")), useBytes = TRUE)
  }
  ids <- c("T-14-1-1", "T-14-1-1A", "T-14-1-1B")
  n <- 0L
  rows <- .ai_r_allow_rows
  local_mocked_bindings(.ai_r_allow_rows = function(...) {
    n <<- n + 1L
    rows(...)
  })
  # (the results kept by the draft's md5, 6-5-1-6, are not what is looked at
  # here: the way the drafts are checked)
  forget <- function() rm(list = ls(.ai_check_cache, all.names = TRUE), envir = .ai_check_cache)
  forget()
  ref <- .ai_adopt_refused(d, file.path(od, paste0(ids, ".yml")), ids)
  expect_identical(n, 1L)
  expect_identical(names(ref), "T-14-1-1")
  expect_match(ref[["T-14-1-1"]], "`Sys.getenv()`", fixed = TRUE)
  # (a file whose id is not its name: each file on its own, as before)
  writeLines(sub("^id: .*$", "id: T-OTHER", clean), file.path(od, "T-14-1-1B.yml"), useBytes = TRUE)
  n <- 0L
  forget()
  expect_identical(names(.ai_adopt_refused(d, file.path(od, paste0(ids, ".yml")), ids)), "T-14-1-1")
  expect_identical(n, 3L)
})

test_that("6-2-6-1: ai/AGENTS.md and the prompt list the allowed functions; AGENTS.md says the order", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- ra_study(withr::local_tempdir())
  ag <- paste(readLines(file.path(d, "ai", "AGENTS.md"), encoding = "UTF-8"), collapse = "\n")
  expect_match(ag, "## R functions a draft may use", fixed = TRUE)
  expect_match(ag, "`dplyr::filter`", fixed = TRUE)
  expect_match(ag, "`is.na`", fixed = TRUE)
  expect_no_match(ag, "{{r_functions}}", fixed = TRUE)
  expect_match(ag, "embedded R (an analysis data's `code`, `content: !r`) -- only as the\n   very last resort",
               fixed = TRUE)
  p <- tfl_ai_prompt("table")
  expect_match(p$system, "## R functions a draft may use", fixed = TRUE)
  expect_match(p$system, "`dplyr::case_when`", fixed = TRUE)
})

test_that("6-4-1-4-1, 6-4-3-1: step 3's check does not build a draft the check refuses; its error comes first", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  # (the condition leaves a file if it runs: nothing of a refused draft is run, by the check or by the build)
  trace <- file.path(withr::local_tempdir(), "TRACE_RAN")
  d <- ra_study(withr::local_tempdir(), where = sprintf('file.create(\"%s\") & nlevels(AGE) > 0', trace))
  co <- suppressMessages(.ai_collect(d, build = TRUE))
  expect_false(file.exists(trace))
  pb <- co$checks$problems
  mine <- pb[pb$output_id == "T-14-1-1", , drop = FALSE]
  expect_false(any(mine$part == "build"))
  expect_identical(mine$level[1L], "error")
  expect_match(mine$message[1L], "`file.create()`", fixed = TRUE)
  expect_identical(co$checks$reports$level[co$checks$reports$output_id == "T-14-1-1"], "ERROR")
})

test_that("6-4-1-4: the kit's example drafts and the stored answers' drafts pass the check", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  r <- .ai_r_allow_rows(system.file("ai", "example", "drafts", package = "tflplanner"))
  expect_identical(nrow(r), 0L, info = paste(r$item, r$message, collapse = "\n"))
  d <- outs_study(withr::local_tempdir())
  r <- .ai_r_allow_rows(file.path(d, "ai", "spec", "outputs"), d)
  expect_identical(nrow(r), 0L, info = paste(r$item, r$message, collapse = "\n"))
})

test_that("6-4-1-4-1: the canary -- a draft passing a function as a value is not built", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- ra_study(withr::local_tempdir(), where = "is.na(dplyr::coalesce(AGE, cat))")
  co <- suppressMessages(.ai_collect(d, build = TRUE))
  mine <- co$checks$problems[co$checks$problems$output_id == "T-14-1-1", , drop = FALSE]
  expect_false(any(mine$part == "build"))
  expect_match(mine$message[1L], "`cat` is a function or an environment of base", fixed = TRUE)
  expect_identical(co$checks$reports$level[co$checks$reports$output_id == "T-14-1-1"], "ERROR")
})

test_that("6-4-5-6: tflspec's tfl_check_spec() does not run the check: a person's SPEC has no limit", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- ra_study(withr::local_tempdir())
  f <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  file.copy(f, file.path(tflspec::.spec_dir(d), "outputs", "T-14-1-1.yml"), overwrite = TRUE)
  p <- suppressMessages(tflspec::tfl_check_spec(d, output_id = "T-14-1-1"))
  expect_false(any(grepl("AI-written draft", p$message, fixed = TRUE)))
  # the same file as an AI draft: the check finds it
  expect_true(any(grepl("`Sys.getenv()`", tfl_ai_check_r(f)$message, fixed = TRUE)))
})

# ---- the check itself, on fictional draft files ---------------------------

# a fictional draft file of a table: its data rows, analyses and content as
# YAML lines
.allow_draft <- function(dir, id, lines) {
  writeLines(c(sprintf("id: %s", id), "kind: table",
               "template: {name: tflspec_v1/t_summary}", "label: Fictional table", lines),
             file.path(dir, paste0(id, ".yml")))
  file.path(dir, paste0(id, ".yml"))
}

test_that("6-4-5, 6-4-5-1, 6-4-5-3: a draft that uses allowed functions passes; the table's columns", {
  d <- withr::local_tempdir()
  .allow_draft(d, "T-1", c(
    "data:",
    "  - id: adsl_sub",
    "    from: ADSL",
    "    population: SAF",
    "    derive: 'AGEGR = ifelse(AGE >= 65, \">=65\", \"<65\")'",
    "  - id: adae_sub",
    "    from: ADAE",
    "    subjects_in: adsl_sub",
    "    where: !r TRTEMFL == \"Y\" & !is.na(AEDECOD)",
    "analysis:",
    "  - {id: A1, method: categorical, data: adae_sub, by: [TRT01A], variables: [AEDECOD]}",
    "  - {id: A2, method: continuous, data: adsl_sub, by: [TRT01A], variables: [AGE],",
    "     args: !r 'statistic = list(AGE = c(\"N\", \"mean\"))'}",
    "content:",
    "  - plan_filter: {where: !r 'dplyr::between(p, 0, 1)'}"))
  r <- tfl_ai_check_r(d)
  expect_identical(nrow(r), 0L, info = paste(r$item, r$message, collapse = "\n"))
  expect_named(r, c("output_id", "part", "item", "level", "message", "kind"))
  a <- .ai_r_allow_table()
  expect_named(a, c("package", "name", "match", "rule", "use", "note"))
  expect_true(all(a$rule %in% c("allow", "deny", "method")))
})

test_that("6-4-5-5, 6-4-5-7 ... 6-4-5-12: each kind of problem is an error row with the function and the place", {
  d <- withr::local_tempdir()
  .allow_draft(d, "T-2", c(
    "data:",
    "  - id: adae_sub",
    "    from: ADAE",
    "    where: !r TRTEMFL == \"Y\" & nchar(readLines(\"x.txt\")) > 0",
    "  - id: b",
    "    from: ADSL",
    "    derive: 'X = stats::filter(AGE) | Y = (f)(AGE) | Z = dplyr::coalesce(AGE, system)'",
    "  - id: c",
    "    from: ADSL",
    "    then: 'filter <- 3'",
    "  - id: e",
    "    from: ADSL",
    "    where: 'AGE >'",
    "  - id: g",
    "    from: ADSL",
    "    where: !r 'nchar(Sys.getenv(\"HOME\")) > 0'"))
  r <- tfl_ai_check_r(d)
  shown <- paste(r$item, r$message, sep = ": ", collapse = "\n")
  expect_true(all(r$level == "error"), info = shown)
  expect_true(all(r$output_id == "T-2"), info = shown)
  has <- function(item, text) any(r$item == item & grepl(text, r$message, fixed = TRUE))
  # a function the table denies, by name and place (6-4-5-7)
  expect_true(has("data$adae_sub$where", "`readLines()`"), info = shown)
  expect_true(has("data$adae_sub$where", "(data$adae_sub$where)"), info = shown)
  # deny over a prefix (Sys.*: 6-4-5-5)
  expect_true(has("data$g$where", "`Sys.getenv()` may not be used"), info = shown)
  # `pkg::fn` as the pair (6-4-5-8)
  expect_true(has("data$b$derive", "`stats::filter()`"), info = shown)
  # a call of something that is not a name (6-4-5-9)
  expect_true(has("data$b$derive", "`(f)(AGE)`"), info = shown)
  # a denied name as a value (6-4-5-10)
  expect_true(has("data$b$derive", "`system` is a function"), info = shown)
  # a value given to an allowed name (6-4-5-11)
  expect_true(has("data$c$then", "gives a value to `filter`"), info = shown)
  # R that does not read (6-4-5-12)
  expect_true(has("data$e$where", "does not read as R"), info = shown)
})

test_that("6-4-5-4: a field that names a function: registered ones pass, denied ones fail", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "demo_v1", "R"), recursive = TRUE)
  writeLines(c("name: demo_v1", "package: demoseries"), file.path(root, "demo_v1", "series.yml"))
  writeLines(c(
    "#' A fictional ARD of a series",
    "#' @param data The rows.",
    "#' @param variables The variables.",
    "#' @section tflspec:",
    "#' ```yaml",
    "#' description: \"A fictional ARD.\"",
    "#' stage: ard",
    "#' ```",
    "demo_ard <- function(data, variables) NULL"),
    file.path(root, "demo_v1", "R", "demo_ard.R"))
  withr::local_options(tflspec.series_dir = root)
  d <- withr::local_tempdir()
  one <- function(method) {
    writeLines(c("id: T-3", "kind: table", "template: {name: demo_v1/demo_table}", "label: Fictional",
                 "analysis:", sprintf("  - {id: A1, method: '%s', variables: [AGE]}", method)),
               file.path(d, "T-3.yml"))
    tfl_ai_check_r(d)
  }
  # the series' function: not in the table, registered
  expect_identical(nrow(one("demoseries::demo_ard")), 0L)
  # a method of the core series
  expect_identical(nrow(one("continuous")), 0L)
  # a denied function
  r <- one("base::system")
  expect_identical(r$item, "analysis$A1$method")
  expect_match(r$message, "`base::system()` may not be used", fixed = TRUE)
})

test_that("6-4-5-3: a draft the report reader refuses is still checked, as its YAML reads", {
  d <- withr::local_tempdir()
  writeLines(c("id: Table 1.1", "kind: table", "label: Fictional",
               "analysis:", "  - {id: A1, method: continuous, variables: [AGE], where: 'nchar(Sys.getenv(\"X\")) > 0'}"),
             file.path(d, "T-9.yml"))
  r <- tfl_ai_check_r(d)
  expect_identical(r$item, "analysis$A1$where")
  expect_match(r$message, "`Sys.getenv()`", fixed = TRUE)
})

test_that("6-4-5-10, 6-4-5-11, 6-4-5-13: a package's function or environment as a value is an error; the four shapes", {
  d <- withr::local_tempdir()
  # (`cat`, `rev`, `toupper`: stand-ins; nothing here runs)
  .allow_draft(d, "T-4", c(
    "data:",
    "  - id: a",
    "    from: ADRS",
    "    then: !r 'dplyr::mutate(dplyr::across(dplyr::all_of(\"AVALC\"), cat))'",
    "  - id: b",
    "    from: ADRS",
    "    then: !r 'dplyr::mutate(dplyr::across(dplyr::all_of(\"AVALC\"), .BaseNamespaceEnv$rev))'",
    "  - id: c",
    "    from: ADRS",
    "    then: !r 'dplyr::mutate(dplyr::across(dplyr::all_of(\"AVALC\"), function(x, paste = rev) paste(x)))'",
    "  - id: e",
    "    from: ADRS",
    "    code: !r '\"paste\" <- toupper'",
    "  - id: g",
    "    from: ADRS",
    "    then: !r 'dplyr::mutate(dplyr::across(X, base::cat), Y = asNamespace(\"base\")[[\"cat\"]])'"))
  r <- tfl_ai_check_r(d)
  shown <- paste(r$item, r$kind, r$message, sep = ": ", collapse = "\n")
  has <- function(item, kind, text) any(r$item == item & r$kind == kind & grepl(text, r$message, fixed = TRUE))
  expect_true(has("data$a$then", "value", "`cat` is a function or an environment of base"), info = shown)
  expect_true(has("data$b$then", "denied", "`.BaseNamespaceEnv`"), info = shown)
  expect_true(has("data$c$then", "assign", "the formal `paste`"), info = shown)
  expect_true(has("data$e$code", "assign", "gives a value to `paste`"), info = shown)
  expect_true(has("data$g$then", "pkg", "`base::cat`"), info = shown)
  expect_true(has("data$g$then", "denied", "`asNamespace()`"), info = shown)
  # columns and the R's own names are no values of a package
  .allow_draft(d, "T-4", c(
    "data:",
    "  - id: a",
    "    from: ADRS",
    "    then: !r 'f <- function(data, t) subset(data, t > 1); dplyr::mutate(f(data, AVAL), I = AVAL)'"))
  r <- tfl_ai_check_r(d)
  expect_false(any(r$kind == "value"), info = paste(r$message, collapse = "\n"))
})

test_that("6-4-5-3: a figure card's text the program writes as code is checked", {
  d <- withr::local_tempdir()
  writeLines(c("id: F-1", "kind: figure", "label: Fictional figure",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
               "data: [{id: adsl_sub, from: ADSL}]",
               "content:",
               "  - scale_y_continuous: {labels: 'function(x) cat(x)'}",
               "  - stat_summary: {fun: cat, geom: point}"),
             file.path(d, "F-1.yml"))
  r <- tfl_ai_check_r(d)
  expect_true(any(r$item == "content$scale_y_continuous$args$labels" & r$kind == "call"))
  expect_true(any(r$item == "content$stat_summary$args$fun" & r$kind == "value"))
})

test_that("6-4-5-3: a list of strings in a field of R is checked string by string; a short-form card of a refused file too", {
  d <- withr::local_tempdir()
  .allow_draft(d, "T-5", c("data:", "  - id: a", "    from: ADSL", "    then: ['x <- nlevels(AGE)', 'x']"))
  r <- tfl_ai_check_r(d)
  expect_true(any(r$item == "data$a$then" & r$kind == "call" & grepl("`nlevels()`", r$message, fixed = TRUE)))
  unlink(file.path(d, "T-5.yml"))
  writeLines(c("id: Table 14.1.1", "kind: table", "label: Fictional", "content:", "  - readLines: {con: a}"),
             file.path(d, "T-6.yml"))
  r <- tfl_ai_check_r(d)
  expect_true(any(r$item == "content$readLines" & r$kind == "denied"))
})

test_that("6-4-5-12: the check fails closed: R it cannot go through is an error row", {
  d <- withr::local_tempdir()
  .allow_draft(d, "T-7", c("data:", "  - id: a", "    from: ADSL", "    where: 'AGE > 1'"))
  local_mocked_bindings(.r_entry_leaves = function(...) stop("a fictional failure"), .package = "tflspec")
  r <- tfl_ai_check_r(d)
  expect_true(any(r$kind == "walk" & grepl("could not be checked", r$message, fixed = TRUE)))
})

test_that("6-4-5-4, 6-4-5-5: a method's package must be its own; a whole-package row only denies", {
  d <- withr::local_tempdir()
  writeLines(c("id: T-8", "kind: table", "template: {name: tflspec_v1/t_summary}", "label: Fictional",
               "analysis:", "  - {id: A1, method: 'tools::continuous', variables: [AGE]}"),
             file.path(d, "T-8.yml"))
  r <- tfl_ai_check_r(d)
  expect_identical(r$kind, "unknown")
  # the operator row `*` written with match `name`: still no package allowed whole
  t <- .ai_r_allow_table()
  t$match[t$package == "base" & t$name == "*"] <- "name"
  old <- .ai_r_allow_store$table
  withr::defer(.ai_r_allow_store$table <- old)
  .ai_r_allow_store$table <- t
  expect_identical(.ai_r_allow_rule("cat"), "none")
  expect_identical(.ai_r_allow_rule("cat", "base"), "none")
  expect_identical(.ai_r_allow_rule("*"), "allow")
})

test_that("functions named in a text, models with their formula as a text, and the study's own functions", {
  skip_on_cran()
  root <- withr::local_tempdir()
  dir.create(file.path(root, "demo_v1", "R"), recursive = TRUE)
  writeLines(c("name: demo_v1", "package: demoseries"), file.path(root, "demo_v1", "series.yml"))
  own <- function(name, doc) {
    writeLines(c(if (doc) c("#' A fictional function of a study", "#' @section tflspec:", "#' ```yaml",
                            "#' description: \"A fictional function.\"", "#' stage: mapping", "#' ```"),
                 paste(name, "<- function(x) x")), file.path(root, "demo_v1", "R", paste0(name, ".R")))
  }
  own("own_mean", TRUE)
  own("own_fmt", FALSE)
  withr::local_options(tflspec.series_dir = root)
  d <- withr::local_tempdir()
  said <- function(...) {
    writeLines(c("id: F-1", "kind: figure", "label: Fictional figure", "template: {name: demo_v1/demo_figure}",
                 "data: [{id: adlb_sub, from: ADLB}]",
                 "content:", "  - ggplot: {data: adlb_sub, mapping: {x: AVISITN, y: AVAL}}", ...), file.path(d, "F-1.yml"))
    tfl_ai_check_r(d)$message
  }
  none <- character()
  # a listed one passes, by its name in a text or bare
  expect_identical(said("  - stat_summary: {geom: point, fun: median}"), none)
  expect_identical(said("  - geom_smooth: {method: glm, method.args: {family: binomial}}"), none)
  expect_identical(said("  - scale_y_continuous: {labels: percent}", "  - labs: {title: '{n} subjects ({p:.1f%})'}"), none)
  # one nobody listed does not, nor one in a formula or in braces
  for (x in c("stat_summary: {geom: point, fun: zz_fn}", "geom_smooth: {method: glm, method.args: {family: zz_fn}}",
              "geom_smooth: {method: lm, formula: 'y ~ zz_fn(x)'}", "facet_wrap: {facets: 'zz_fn(PARAMCD)'}",
              "labs: {title: 'by {zz_fn()}'}", "geom_vline: {xintercept: !r 'coef(lm(\"AVAL ~ zz_fn(AGE)\", adlb_sub))'}")) {
    expect_true(any(grepl("`zz_fn()` is not a function an AI-written draft may call", said(paste("  -", x)), fixed = TRUE)), info = x)
  }
  # the study's own: described, where a function's name is taken; else in plain words
  expect_identical(said("  - stat_summary: {geom: point, fun: own_mean}"), none)
  expect_identical(said("  - scale_x_continuous: {labels: !r own_mean}"), none)
  # and in R by its bare name, its arguments judged as any other's
  expect_identical(said("  - geom_hline: {yintercept: !r own_mean(3)}"), none)
  expect_match(said("  - geom_hline: {yintercept: !r own_mean(zz_fn(3))}"), "`zz_fn()` is not a function an AI-written draft may call", fixed = TRUE)
  # (in a table's data row too; its description is whole: title, arguments, section)
  writeLines(c("#' The age in decades", "#'", "#' @param age The age, in years.", "#' @param digits Decimals.", "#' @section tflspec:", "#' ```yaml",
               "#' label: {en: Decades}", "#' description: \"The age in decades.\"", "#' stage: mapping", "#' args:", "#'   digits: {type: integer}", "#' ```",
               "own_decades <- function(age, digits = 1L) round(age / 10, digits)"), file.path(root, "demo_v1", "R", "own_decades.R"))
  table <- function(derive) {
    writeLines(c("id: T-1", "kind: table", "template: {name: demo_v1/demo_table}", "label: Fictional table",
                 sprintf("data: [{id: adsl_sub, from: ADSL, derive: '%s'}]", derive)), file.path(d, "T-1.yml"))
    on.exit(unlink(file.path(d, "T-1.yml")))
    tfl_ai_check_r(file.path(d, "T-1.yml"))$message
  }
  expect_identical(table("AGE10 = own_decades(AGE, digits = 0L)"), none)
  expect_match(table("AGE10 = own_decades(zz_fn(AGE))"), "`zz_fn()` is not a function", fixed = TRUE)
  # not another package's of that name, nor one the draft makes itself
  expect_match(said("  - geom_hline: {yintercept: !r 'otherpkg::own_mean(3)'}"), "`otherpkg::own_mean()` is not a function", fixed = TRUE)
  expect_true(any(grepl("gives a value to `own_mean`, the name of a function of the study's own: use another name",
                        said("  - layer_code: {code: 'own_mean <- zz; p <- p + own_mean(3)'}"), fixed = TRUE)))
  # one without a description: in plain words, in R, by its name, as a card
  words <- "is a function of the study's own without a description: describe it, or adopt this part yourself"
  # (one whose file in the series cannot be used: that file's own words)
  expect_identical(.ai_r_own_words("own_two", structure(c(own_two = FALSE), wrong = c(own_two = "it defines 2 functions"))),
                   "is a function of the study's own, and its file cannot be used: it defines 2 functions")
  for (x in c("geom_hline: {yintercept: !r own_fmt(3)}", "stat_summary: {geom: point, fun: own_fmt}", "own_fmt: {x: 1}")) {
    expect_true(any(grepl(paste("`own_fmt()`", words), said(paste("  -", x)), fixed = TRUE)), info = x)
  }
  # a function that reads a text as code is called with its formula, not given as a value
  value <- "a function that reads a text as code is given as a value: write it as function(x) ... with the formula written out"
  for (x in c("scale_y_continuous: {labels: !r stats::lm}", "stat_summary: {geom: point, fun: lm}",
              "layer_code: {code: 'p <- p + geom_line(data = dplyr::mutate(adlb_sub, m = dplyr::across(AVAL, stats::lm)))'}")) {
    expect_true(any(grepl(value, said(paste("  -", x)), fixed = TRUE)), info = x)
  }
  # nor is a data row or an object named as a listed function, or the study's own
  named <- function(id) {
    writeLines(c("id: F-1", "kind: figure", "label: Fictional figure", "template: {name: demo_v1/demo_figure}",
                 sprintf("data: [{id: %s, from: ADLB}]", id), "content:", "  - ggplot: {data: adlb_sub, mapping: {x: AVISITN, y: AVAL}}"),
               file.path(d, "F-1.yml"))
    tfl_ai_check_r(d)$message
  }
  expect_identical(named("adlb_sub"), none)
  expect_match(named("mutate"), "`mutate` is the name of a function of the list: give this data row or object another name", fixed = TRUE, all = FALSE)
  expect_match(named("own_mean"), "`own_mean` is the name of a function of the study's own", fixed = TRUE, all = FALSE)
})

<<<<<<< ours
test_that("the exports of base, which has no index, are asked for without a warning", {
  expect_no_warning(r <- .ai_r_exports("base"))
  expect_null(r)
  expect_no_warning(.ai_r_exports("stats"))
=======
test_that("the functions the manual names as content cards and verbs pass", {
  skip_on_cran()
  m <- readLines(system.file("ai", "tflspec-ai-user-manual.md", package = "tflplanner"), encoding = "UTF-8")
  # (its section of names that do not exist aside)
  not <- cumsum(grepl("^## ", m))
  not <- not == not[grep("^## .*Names that do NOT exist", m)[1L]]
  gone <- m[not]
  m <- m[!not]
  named <- function(re, x = m) unique(unlist(lapply(regmatches(x, gregexpr(re, x, perl = TRUE)), as.character)))
  # `- plan_cells: {...}`, `plan_cells()`, and the line of the content functions
  cards <- sub(":$", "", sub("^- ", "", named("(?<![A-Za-z])- [a-z][A-Za-z0-9._]*(?=: *[{])")))
  verbs <- named("(?<=`)(?:plan_[a-z_]+|table_plan|normalize_ard|rtfplot)(?=\\(\\)`)")
  fns <- named("(?<=`)[a-z_]+(?=`)", grep("^[*]{2}Figure content functions", m, value = TRUE))
  expect_true(all(c("km_curves", "forest_hr", "rate_plot") %in% fns))
  # (`rework:` is a setting of a table's data; plan_apply() runs a plan)
  names <- setdiff(c(cards, verbs, fns), c("rework", "plan_apply"))
  expect_gt(length(names), 25L)
  d <- withr::local_tempdir()
  for (n in names) {
    writeLines(c("id: X-1", sprintf("kind: %s", if (n %in% fns || !grepl("^(plan|table|normalize)", n)) "figure" else "table"),
                 "label: Fictional report", "template: {name: tflspec_v1/page_standard}", "content:", sprintf("  - %s: {}", n)),
               file.path(d, "X-1.yml"))
    expect_identical(tfl_ai_check_r(d)$message, character(), info = n)
  }
  # a content function with its arguments, as the manual shows them, and with a text that is code
  one <- function(card) {
    writeLines(c("id: X-1", "kind: figure", "label: Fictional report", "template: {name: tflspec_v1/page_standard}", "content:", paste("  -", card)),
               file.path(d, "X-1.yml"))
    tfl_ai_check_r(d)$message
  }
  expect_identical(one("km_curves: {time: AVAL, censor: CNSR, by: TRT01A, time_unit: months, x_label: 'Time ({time_unit})'}"), character())
  expect_identical(one("forest_hr: {compare: Drug X, favours: [Drug X, Placebo], hr_cell: '{estimate:.2f} ({conf.low:.2f}, {conf.high:.2f})'}"), character())
  expect_identical(one("rate_plot: {row_var: AEDECOD, ref_group: Placebo, risk_diff_cell: '{estimate:.1f}'}"), character())
  # (one that does not exist is refused)
  expect_true(any(grepl("plan_fmt()", gone, fixed = TRUE)))
  expect_match(one("plan_fmt: {}"), "`plan_fmt()` is not a function an AI-written draft may call", fixed = TRUE)
  expect_match(one("km_curves: {time: 'zz_fn(AVAL)', by: TRT01A}"), "`time` holds `zz_fn(AVAL)`", fixed = TRUE)
  expect_match(one("km_curves: {censor: 'zz_fn()', by: TRT01A}"), "`censor` holds", fixed = TRUE)
  expect_match(one("km_curves: {by: 'x; zz_fn()'}"), "`by` holds", fixed = TRUE)
  expect_match(one("forest_hr: {x_label: 'HR {zz_fn()}'}"), "`zz_fn()` is not a function", fixed = TRUE)
  expect_match(one("rate_plot: {empty_text: '{zz_fn()}'}"), "`zz_fn()` is not a function", fixed = TRUE)
>>>>>>> theirs
})
