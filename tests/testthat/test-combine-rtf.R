# The file part of combining a run's reports (spec 5-7, moved from
# tflspec's tfl_combine_rtf()): the RTFs matched to the study's reports
# (tflspec::tfl_combine_rows()) and the combined file written with
# rtfreporter::assemble_rtf().  A fictional study of three reports,
# made-up titles only.

skip_on_cran()

crt_study <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  d <- file.path(root, "study")
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c("spec_version: 3", "study_id: CRT-1",
               "settings: {file: '{output_id}.rtf'}"), file.path(d, "study.yml"))
  # (the TOC's order is not the files' order)
  writeLines(c("outputs:",
               "  - {id: T-14-2-1, kind: table, sets: [Topline]}",
               "  - {id: T-14-1-1, kind: table}",
               "  - {id: T-14-3-1, kind: table, sets: [Topline]}"),
             file.path(d, "spec", "toc.yml"))
  # (the series' header prints the report's label, title and analysis set:
  # T-14-1-1's set by its own token, T-14-2-1 with a title line of its own)
  copy_series_templates(d, series = "tflspec_v1")
  own <- list("T-14-1-1" = c("label: Demographics", "tokens: {OUTPUT_POPULATION: Safety Population}"),
              "T-14-2-1" = c("label: Disposition", "page:", "  titles:",
                             "    '1': {center: All Randomized Subjects}"),
              "T-14-3-1" = "label: Adverse Events")
  for (id in names(own)) {
    writeLines(c(paste0("id: ", id), "kind: table", "template: {name: tflspec_v1/page_standard}",
                 own[[id]]),
               file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  rtf <- file.path(root, "output")
  dir.create(rtf)
  list(dir = d, rtf = rtf, root = root)
}

crt_rtf <- function(dir, ids, slot = TRUE) {
  for (id in ids) {
    doc <- rtfreporter::rtf_titles(
      rtfreporter::rtf_tables(rtfreporter::rtf_document(),
                              data.frame(Parameter = "Age", Value = "51.0")),
      # (a {BOOK_PAGE} slot in the titles, for the book page)
      list(c(id, "Fictional", if (slot) "{BOOK_PAGE}")))
    rtfreporter::generate_rtfreport(doc, file.path(dir, paste0(id, ".rtf")), overwrite = TRUE)
  }
}

test_that(".combine_rtf(): the numbers' order, the TOC lines, the missing one listed (#1360)", {
  s <- crt_study()
  crt_rtf(s$rtf, c("T-14-1-1", "T-14-2-1"))
  out <- file.path(s$root, "combined.rtf")
  expect_message(res <- .combine_rtf(s$dir, s$rtf, output_file = out),
                 "1 report\\(s\\) with no RTF left out: T-14-3-1")
  expect_identical(res$file, out)
  expect_identical(res$included$output_id, c("T-14-1-1", "T-14-2-1"))
  expect_identical(res$included$toc,
                   c("Table 14.1.1 Demographics (Safety Population)",
                     "Table 14.2.1 Disposition All Randomized Subjects"))
  expect_identical(res$missing,
                   data.frame(output_id = "T-14-3-1", number = "Table 14.3.1",
                              title = "Adverse Events", stringsAsFactors = FALSE))
  expect_true(file.exists(out))
  txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(txt, "Table 14.2.1 Disposition All Randomized Subjects", fixed = TRUE)
  expect_match(txt, "Table 14.1.1 Demographics (Safety Population)", fixed = TRUE)
  expect_true(regexpr("Table 14.1.1 Demographics", txt, fixed = TRUE) <
                regexpr("Table 14.2.1 Disposition", txt, fixed = TRUE))
  # (the files given as a vector: the same)
  res2 <- suppressMessages(.combine_rtf(tflspec::tfl_read_study_spec(s$dir),
                                           list.files(s$rtf, full.names = TRUE),
                                           output_file = out, overwrite = TRUE))
  expect_identical(res2$included$toc, res$included$toc)
  # (written over only when asked)
  expect_error(suppressMessages(.combine_rtf(s$dir, s$rtf, output_file = out)), "overwrite")
})


test_that(".combine_rtf(): `set` keeps only its reports; one file is copied (#1360)", {
  s <- crt_study()
  crt_rtf(s$rtf, c("T-14-1-1", "T-14-2-1", "T-14-3-1"))
  out <- file.path(s$root, "topline.rtf")
  res <- .combine_rtf(s$dir, s$rtf, set = "Topline", output_file = out)
  expect_identical(res$included$output_id, c("T-14-2-1", "T-14-3-1"))
  expect_identical(nrow(res$missing), 0L)
  txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_false(grepl("Demographics", txt, fixed = TRUE))
  expect_error(.combine_rtf(s$dir, s$rtf, set = "Final", output_file = out, overwrite = TRUE),
               "no report of the study is in set Final")
  # one report of the set with an RTF: copied, no TOC
  unlink(file.path(s$rtf, "T-14-3-1.rtf"))
  one <- file.path(s$root, "one.rtf")
  expect_message(expect_message(r1 <- .combine_rtf(s$dir, s$rtf, set = "Topline", output_file = one),
                                "no RTF left out: T-14-3-1"), "copied as it is, with no cover")
  expect_identical(unname(tools::md5sum(one)), unname(tools::md5sum(file.path(s$rtf, "T-14-2-1.rtf"))))
  expect_identical(r1$included$output_id, "T-14-2-1")
})


test_that(".combine_rtf(): no RTF at all is an error (#1360)", {
  s <- crt_study()
  expect_error(.combine_rtf(s$dir, s$rtf, output_file = file.path(s$root, "x.rtf")),
               "none of the 3 report\\(s\\) has an RTF")
  expect_false(file.exists(file.path(s$root, "x.rtf")))
})


test_that(".combine_rtf(): output_ids' order and selection, with set (#1365)", {
  s <- crt_study()
  crt_rtf(s$rtf, c("T-14-1-1", "T-14-2-1", "T-14-3-1"))
  out <- file.path(s$root, "chosen.rtf")
  res <- .combine_rtf(s$dir, s$rtf, output_file = out,
                         output_ids = c("T-14-3-1", "T-14-1-1"))
  expect_identical(res$included$output_id, c("T-14-3-1", "T-14-1-1"))
  txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_false(grepl("Disposition", txt, fixed = TRUE))
  expect_true(regexpr("Table 14.3.1 Adverse Events", txt, fixed = TRUE) <
                regexpr("Table 14.1.1 Demographics", txt, fixed = TRUE))
  # with set: those in the set, in output_ids' order
  res <- .combine_rtf(s$dir, s$rtf, set = "Topline", output_file = out, overwrite = TRUE,
                         output_ids = c("T-14-3-1", "T-14-1-1", "T-14-2-1"))
  expect_identical(res$included$output_id, c("T-14-3-1", "T-14-2-1"))
  # an id not of the study, and one with no RTF: errors that name them
  expect_error(.combine_rtf(s$dir, s$rtf, output_file = out, overwrite = TRUE,
                               output_ids = c("T-14-1-1", "T-99", "T-98")),
               "not reports of the study: T-99, T-98")
  unlink(file.path(s$rtf, "T-14-2-1.rtf"))
  expect_error(.combine_rtf(s$dir, s$rtf, output_file = out, overwrite = TRUE,
                               output_ids = c("T-14-1-1", "T-14-2-1")),
               "with no RTF in `rtf_dir`: T-14-2-1")
})


test_that(".combine_rtf(): cover, toc = FALSE and book_page reach the RTF (#1365)", {
  s <- crt_study()
  crt_rtf(s$rtf, c("T-14-1-1", "T-14-2-1"))
  out <- file.path(s$root, "book.rtf")
  suppressMessages(.combine_rtf(
    s$dir, s$rtf, output_file = out,
    cover = list(title = "Study CRT-1 Fictional Book", subtitle = "Topline",
                 date = "2027-01-08", version = "Draft 1"),
    toc_title = "Contents of the Fictional Book", book_page = "Book page {AUTO_PAGE}"))
  txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(txt, "Study CRT-1 Fictional Book", fixed = TRUE)
  expect_match(txt, "Draft 1", fixed = TRUE)
  expect_match(txt, "Contents of the Fictional Book", fixed = TRUE)
  expect_match(txt, "Book page \\chpgn", fixed = TRUE)
  expect_false(grepl("rtfreporterbookpage", txt, fixed = TRUE))
  # (by default the book's "Page x of y" fills the slot; NULL leaves it empty)
  suppressMessages(.combine_rtf(s$dir, s$rtf, output_file = out, overwrite = TRUE))
  txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(txt, "Page \\chpgn  of {\\field{\\*\\fldinst NUMPAGES}", fixed = TRUE)
  expect_false(grepl("rtfreporterbookpage", txt, fixed = TRUE))
  suppressMessages(.combine_rtf(s$dir, s$rtf, output_file = out, overwrite = TRUE,
                                   book_page = NULL))
  txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(txt, "rtfreporterbookpage", fixed = TRUE)
  expect_false(grepl("Page \\chpgn", txt, fixed = TRUE))
  # no TOC: neither its title nor its lines
  suppressMessages(.combine_rtf(s$dir, s$rtf, output_file = out, overwrite = TRUE,
                                   toc = FALSE))
  txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_false(grepl("Table of Contents", txt, fixed = TRUE))
  expect_false(grepl("Table 14.2.1 Disposition", txt, fixed = TRUE))
  expect_error(.combine_rtf(s$dir, s$rtf, output_file = out, overwrite = TRUE, toc = NA),
               "`toc` is TRUE or FALSE")
  expect_error(.combine_rtf(s$dir, s$rtf, output_file = out, overwrite = TRUE,
                               cover = list(heading = "X")), "`cover` is NULL or a list")
})


test_that(".combine_rtf(): no output_file lists every report, writes nothing (#1365)", {
  s <- crt_study()
  crt_rtf(s$rtf, "T-14-1-1")
  before <- list.files(s$root, recursive = TRUE)
  res <- .combine_rtf(s$dir, s$rtf, set = "Topline", output_ids = "T-14-3-1")
  expect_identical(list.files(s$root, recursive = TRUE), before)
  expect_null(res$file)
  expect_identical(names(res$rows), c("output_id", "number", "title", "toc", "rtf", "in_set"))
  expect_identical(res$rows$output_id, c("T-14-1-1", "T-14-2-1", "T-14-3-1"))
  expect_identical(res$rows$in_set, c(FALSE, TRUE, TRUE))
  expect_identical(!is.na(res$rows$rtf), c(TRUE, FALSE, FALSE))
  expect_identical(res$rows$toc[1], "Table 14.1.1 Demographics (Safety Population)")
  expect_error(.combine_rtf(s$dir, s$rtf, output_ids = "T-99"), "T-99")
})


test_that(".combine_rtf(): book_page goes to assemble_rtf() only when a file has its slot (5-7-6)", {
  s <- crt_study()
  crt_rtf(s$rtf, c("T-14-1-1", "T-14-2-1"), slot = FALSE)
  got <- list()
  local_mocked_bindings(assemble_rtf = function(input_files, output_file, ..., book_page = NULL) {
    got[[length(got) + 1L]] <<- list(book_page = book_page)
    invisible(output_file)
  }, .package = "rtfreporter")
  out <- file.path(s$root, "b.rtf")
  suppressMessages(.combine_rtf(s$dir, s$rtf, output_file = out))
  expect_null(got[[1L]]$book_page)
  crt_rtf(s$rtf, "T-14-2-1", slot = TRUE)
  suppressMessages(.combine_rtf(s$dir, s$rtf, output_file = out, overwrite = TRUE))
  expect_identical(got[[2L]]$book_page, "Page {AUTO_PAGE} of {AUTO_TOTAL_PAGES}")
  expect_true(.rtf_has_book_page_slot(file.path(s$rtf, "T-14-2-1.rtf")))
  expect_false(.rtf_has_book_page_slot(file.path(s$rtf, "T-14-1-1.rtf")))
})
