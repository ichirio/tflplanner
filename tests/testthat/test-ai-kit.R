# The AI kit (tflplanner_ai_manual(dir)), the answer it asks for (one Markdown
# text of the study's spec files: tfl_ai_unpack()) and the review of it
# (tfl_ai_review() of the study folder).

kit_dir <- function() {
  d <- file.path(tempdir(), "ai-kit-test")
  if (!dir.exists(d) || length(list.files(d)) < 7L) {
    unlink(d, recursive = TRUE)
    suppressMessages(tflplanner_ai_manual(d))
  }
  d
}
kit_file <- function(name) file.path(kit_dir(), name)

kit_toc <- function() {
  tflspec::tfl_read_toc(kit_file("05_example_toc_shell.xlsx"), sheet = "TOC", skip = 1L,
               map = list(output_id = "Shell Number", title = c("Title1", "Title2"),
                          population = "Population",
                          footnote = c("Footnote1", "Footnote2")))
}

# a study folder with its copy of the package's series
# (tflplanner::tfl_copy_templates()'s work in a real study), which an
# answer's style files are written over
kit_series_study <- function(d) {
  unlink(d, recursive = TRUE)
  root <- tflspec:::.study_series_root(d)
  dir.create(root, recursive = TRUE)
  file.copy(tflspec::tfl_series_dir("tflspec_v1"), root, recursive = TRUE)
  d
}

# the example's answer, unpacked into a study folder of its own
kit_study <- function(name = "ai-kit-study") {
  d <- kit_series_study(file.path(tempdir(), name))
  tfl_ai_unpack(kit_file("06_example_spec.md"), d, overwrite = TRUE)
  d
}

test_that("the kit is eight flat files, small enough to attach", {
  d <- file.path(tempdir(), "ai-kit-files")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  expect_message(kit <- tflplanner_ai_manual(d), "Attach all files in")
  files <- unname(.ai_kit_files[names(.ai_kit_files) != "metadata"])
  expect_identical(basename(kit), files)       # 07_adam_metadata.csv only when given
  expect_identical(list.files(d), sort(files))
  expect_false(any(dir.exists(file.path(d, list.files(d)))))
  expect_lt(sum(file.size(kit)), 1024^2)
  # the schema is the installed one
  expect_identical(readLines(file.path(d, "03_spec_schema.yml")),
                   readLines(system.file("spec", "schema.yml", package = "tflspec")))
})

test_that("the blank study unpacks, reads, and its items are what the schema takes", {
  d <- kit_series_study(withr::local_tempdir())
  files <- tfl_ai_unpack(kit_file("04_blank_spec.md"), d, overwrite = TRUE)
  # (the study's page and default cards: its copy of the series' styles)
  expect_true(all(c("study.yml", "spec/data.yml", "spec/toc.yml",
                    "spec/series/tflspec_v1/templates/page_standard.yml",
                    "spec/series/tflspec_v1/templates/style_table.yml",
                    "spec/_assumptions.yml") %in%
                    sub(paste0("^", normalizePath(d, "/"), "/"), "", files)))
  st <- tflspec::tfl_read_study_spec(d)
  outs <- tflspec::tfl_read_outputs(d)
  expect_setequal(names(outs), c("T-1", "L-1", "F-1"))
  for (o in outs) {
    if (inherits(o$content, "tfl_r")) next
    for (it in o$content) {
      p <- tflspec::tfl_schema_check(it)
      expect_identical(nrow(p[p$level == "error", ]), 0L, info = paste(o$id, it$fn))
    }
  }
})

test_that("the example's answer reads, reviews clean, and is the example TOC's", {
  # about 10 s or more; CI runs it on every configuration
  skip_on_cran()
  d <- kit_study()
  outs <- tflspec::tfl_read_outputs(d)
  expect_setequal(names(outs), c("T-1", "T-2", "L-1", "F-1"))
  r <- tfl_ai_review(d, toc = kit_toc(), write = FALSE)
  expect_s3_class(r, "tfl_ai_review")
  expect_identical(sum(r$who == "ai"), 0L)
  # (T09/T10, the table rules, also fire on the example's figure F-1 now that
  # its summary is an analysis item: tflplanner#1295)
  expect_setequal(setdiff(unique(r$rule), c("T09", "T10")), c("K09", "K10", "K11", "K13"))
  expect_identical(sum(r$rule == "K09"), nrow(attr(r, "assumptions")))
  # a finding names the file and the key it is in
  expect_true(all(grepl("[.]yml", r$sheet[r$rule != "K09"])))
  # the titles printed are the TOC's (the series' header prints them: the
  # label is the title, no page: titles -- #1196)
  st <- tflspec::tfl_read_study_spec(d)
  t2 <- tflspec::tfl_resolve_output(outs[["T-2"]], st)
  toc <- kit_toc()
  expect_null(outs[["T-2"]]$page$titles)
  expect_identical(t2$label, toc$titles$center[toc$titles$output_id == "T-2" & toc$titles$line == 2])
})

test_that("the example runs on the sample data: the ARD, the tables, the listing, the figure", {
  skip_on_cran()
  skip_if_not_installed("rtfreporter")
  d <- kit_study("ai-kit-run")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  dir.create(file.path(d, "data", "adam"), recursive = TRUE, showWarnings = FALSE)
  for (x in c("adsl", "adae", "advs")) {
    saveRDS(getExportedValue("tflspec", x), file.path(d, "data", "adam", paste0(x, ".rds")))
  }
  st <- tflspec::tfl_read_study_spec(d)
  ard <- suppressMessages(tflspec::tfl_build_ard(st, dir = d, save = FALSE))
  # the code list's codes and order are the ARD's; the labels are the table's
  sex <- ard[ard$output_id == "T-1" & ard$variable == "SEX", ]
  expect_identical(levels(unlist(sex$variable_level)), c("M", "F"))
  outs <- tflspec::tfl_read_outputs(d)
  for (id in c("T-1", "T-2")) {
    o <- tflspec::tfl_resolve_output(outs[[id]], st)
    plan <- suppressMessages(tflspec::tfl_content_run(o, ard[ard$output_id == id, ]))
    out <- file.path(d, paste0(id, ".rtf"))
    expect_no_warning(suppressMessages(
      rtfreporter::generate_rtfreport(tflspec::tfl_report(o, content = plan, study = st), out, overwrite = TRUE)))
    txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
    expect_match(txt, "(N=80)", fixed = TRUE)          # Drug X, safety set
    if (id == "T-1") expect_match(txt, "Female", fixed = TRUE)
    if (id == "T-2") expect_match(txt, "Subjects with at least one TEAE", fixed = TRUE)
  }
  skip_if_not_installed("ggplot2")
  # the figure is its template's: the template's content, rtfplot last,
  # drawn from its ARD (the template's analysis, in the study's ARD)
  f1 <- tflspec::tfl_resolve_output(outs[["F-1"]], st)
  expect_identical(outs[["F-1"]]$template$name, "tflspec_v1/f_trend")
  expect_identical(utils::tail(vapply(f1$content, `[[`, "", "fn"), 1L), "rtfplot")
  expect_true("F-1" %in% ard$output_id)
  # (its analysis set SAF: the study makes its subjects, as the program does)
  p <- suppressMessages(tflspec::tfl_content_run(f1,
                                        list(advs = readRDS(file.path(d, "data", "adam", "advs.rds")),
                                             ard = ard[ard$output_id == "F-1", ]),
                                        study = st))
  expect_s3_class(p, "ggplot")
})

test_that("#1196: K05 compares the printed titles, from the header or from page: titles", {
  skip_on_cran()
  d <- kit_study("ai-kit-k05")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  # tflspec_v1's header prints them: the example has no page: titles, and
  # its label, OUTPUT_LABEL and analysis set are the TOC's
  t1 <- yaml::read_yaml(file.path(d, "spec", "outputs", "T-1.yml"))
  expect_null(t1$page$titles)
  expect_identical(.ai_printed_titles(d)[["T-1"]],
                   c("Table 14.1.1", "Demographic Characteristics", "Safety Analysis Set"))
  # (tflspec's rule, #1208: its bare values; the combined RTF's TOC line
  # prints each of them, in the header's lines)
  expect_identical(.ai_printed_titles(d)[["T-1"]],
                   tflspec::tfl_report_printed_titles(d, "T-1", fill = FALSE))
  toc <- paste(tflspec::tfl_report_printed_titles(d, "T-1", fill = TRUE), collapse = " ")
  for (v in .ai_printed_titles(d)[["T-1"]]) expect_true(grepl(v, toc, fixed = TRUE))
  r <- NULL
  out <- utils::capture.output(r <- tfl_ai_review(d, toc = kit_toc(), write = FALSE))
  expect_false(any(r$rule == "K05"))
  # a header that prints no titles: the page's titles are the printed ones
  local_mocked_bindings(.ai_prompt_titles_in_header = function(study_dir) character())
  expect_identical(.ai_printed_titles(d), list())
  f <- file.path(d, "spec", "outputs", "T-1.yml")
  o <- tflspec::tfl_read_output(f)
  o$page$titles <- list("1" = list(center = "Table 14.1.1"), "2" = list(center = "Demographic Characteristics"),
                        "3" = list(center = "Safety Analysis Set"))
  tflspec::tfl_write_output(o, f)
  out <- utils::capture.output(r <- tfl_ai_review(d, toc = kit_toc(), write = FALSE))
  expect_false(any(r$rule == "K05" & r$output_id == "T-1"))
  expect_true(any(r$rule == "K05" & r$output_id == "T-2"))
})

test_that("tfl_ai_review(): a flawed answer gives the AI its fixes and writes the two prompts", {
  # about 10 s or more; CI runs it on every configuration
  skip_on_cran()
  d <- kit_study("ai-kit-flawed")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  t1 <- file.path(d, "spec", "outputs", "T-1.yml")
  x <- readLines(t1)
  x <- sub("label: Demographic Characteristics", "label: Demographics", x, fixed = TRUE)
  x <- sub("      name: row_label", "      nmae: row_label", x, fixed = TRUE)
  writeLines(x, t1)
  t9 <- file.path(d, "spec", "outputs", "T-9.yml")
  writeLines(c("id: T-9", "kind: table", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}", "content:",
               "  - table_plan: {cols: TRT01A}"), t9)
  unlink(file.path(d, "spec", "_assumptions.yml"))
  r <- NULL
  out <- utils::capture.output(r <- tfl_ai_review(d, toc = kit_toc()))
  ai <- r[r$who == "ai", ]
  expect_true(all(c("K03", "K05", "K08", "K17") %in% ai$rule))
  expect_true("T-9" %in% ai$output_id[ai$rule == "K03"])
  expect_match(ai$message[ai$rule == "K05"], "the TOC has \"Demographic Characteristics\"", fixed = TRUE)
  expect_match(ai$message[ai$rule == "K17"], "nmae", fixed = TRUE)
  p <- attr(r, "paths")
  expect_true(all(file.exists(p)))
  expect_identical(dirname(normalizePath(p[["repair"]], "/")), normalizePath(d, "/"))
  rep_txt <- readLines(p[["repair"]])
  expect_true(any(grepl("spec/outputs/T-1.yml", rep_txt, fixed = TRUE)))
  expect_true(any(grepl("For the AI", out)))
  expect_error(tfl_ai_review(d, toc = kit_toc()), "overwrite")
})

test_that("tfl_ai_review(): a spec/codelists.yml left in the study is ignored, no finding (#649, #659)", {
  skip_on_cran()
  d <- kit_study("ai-kit-codelists")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  without <- tfl_ai_review(d, toc = kit_toc(), write = FALSE)
  writeLines("ANRIND: [{value: LOW, label: Low}, {value: HIGH, label: High}]",
             file.path(d, "spec", "codelists.yml"))
  r <- tfl_ai_review(d, toc = kit_toc(), write = FALSE)
  expect_false("S01" %in% r$rule)
  expect_identical(sort(r$rule), sort(without$rule))
  expect_identical(r$message, without$message)
  # the code lists the K13 findings list are the reports' own
  k13 <- r[r$rule == "K13" & r$sheet == "codelists", ]
  expect_false(anyNA(k13$output_id))
  expect_false(any(grepl("ANRIND", r$message, fixed = TRUE)))
})
