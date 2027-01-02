# programs/study_setup.R: what every program of the study starts with.
#
#   programs/ard/<id>.R  -> programs/study_setup.R
#   programs/tfl/<id>.R  -> programs/study_setup.R
#   figure programs      -> programs/study_setup.R, then programs/tfl/fig_setup.R
#
# study_setup.R is one file in three sections (tflspec#1038): common (every
# program), ARD (the ARD programs: their packages, statistics and formats)
# and page (the report programs: font, tokens, header, footer,
# record_report() and the checks of a report's own code).  An ARD records
# the md5 of the common and ARD sections (.setup_md5()), a report the whole
# file: a change of the page does not mark the ARDs outdated.
#
# Three files, run in this order (a later one wins):
#
#   programs/company_setup.R  the company's code: copied from the standards
#                             (sheet setup_code) when the study is made; the
#                             study's own after that -- tflplanner never
#                             writes it again
#   programs/study_setup.R    generated on every save: the study's folders
#                             (study_layout()), what the study is
#                             (study.yml), its rounding and
#                             data, the helpers, the ARD and page sections.
#                             It runs the other two: the company's first,
#                             the user's last, once per program
#   programs/study_user.R     the user's code; tflplanner never writes it
#                             again
#
# A study made before (#910) has one study_setup.R of three marked parts.
# Its first save splits it (.split_old_setup()): part 1 to
# company_setup.R and part 3 to study_user.R, byte for byte.  When it
# cannot be split cleanly, nothing is converted: the old file stays as it
# is and runs, a copy goes to programs/.edited/ and the save says why.

.study_setup_file <- "study_setup.R"
.study_helpers_file <- "study_helpers.R"
.company_setup_file <- "company_setup.R"
.study_user_file <- "study_user.R"

# programs/study_helpers.R, relative to the study folder: next to the setup
# that sources it
.study_helpers_path <- function() {
  file.path(dirname(study_layout()[["programs_ard"]]), .study_helpers_file)
}

#' The functions a study's programs call
#'
#' `programs/study_helpers.R`: the code of the functions the generated
#' programs call as they run -- `set_levels()` (a report's code lists on its
#' data: each listed column a factor in the list's order, its values the
#' labels; a value not listed stops the program), `tag_ard()`, `fmt_ard()`,
#' `fmt_pvalue()`, `keep_stats()` and `save_ard()` -- as tflspec gives them
#' ([tflspec::tfl_helpers_code()]).  The study's setup sources it, so its
#' programs do not call tflspec for these.  They still need tflspec to run
#' in some cases: a report that reads an imported ARD calls
#' `tflspec::tfl_read_ard()`, and a KM curve or forest plot calls tflspec's
#' `km_curves()` or `forest_hr()`.  Saving the study writes it again when
#' tflspec's have changed (one edited by hand is copied to
#' `programs/.edited/` first).
#'
#' @param date The date stamped in the banner.
#' @return The code, one element per line.
#' @examples
#' # the functions the study's programs call
#' code <- study_helpers_code()
#' head(code)
#' @export
study_helpers_code <- function(date = Sys.Date()) {
  tflspec::tfl_setup_program(
    "study_helpers", layout = study_layout(), date = date,
    generator = paste0("tflplanner ", utils::packageVersion("tflplanner"),
                       " (tflspec ", utils::packageVersion("tflspec"), ")"))
}

# What tflplanner's setup programs say made them (their Generated line)
.setup_generator <- function() paste("tflplanner", utils::packageVersion("tflplanner"))

# The study's code context as tflspec's setup programs take it: the
# packages its setup attaches, or no study (the code as tflspec writes it
# alone)
.setup_context_args <- function() {
  opts <- .code_context$opts
  list(attached = as.character(opts$tflspec.attached), study_code = !is.null(opts))
}

# write programs/study_helpers.R (its row of what the save did)
.save_study_helpers <- function(root) {
  f <- file.path(root, .study_helpers_path())
  data.frame(file = f, status = .put_program(study_helpers_code(), f, root),
             stringsAsFactors = FALSE)
}

# programs/study_setup.R, relative to the study folder: next to the
# folders of the ARD and report programs
.study_setup_path <- function() {
  file.path(dirname(study_layout()[["programs_ard"]]), .study_setup_file)
}

# programs/company_setup.R, programs/study_user.R and the folder of the files
# study_user.R sources (R/program_files.R), relative to the study folder: next
# to the setup that runs them
.company_setup_path <- function() file.path(dirname(.study_setup_path()), .company_setup_file)
.study_user_path <- function() file.path(dirname(.study_setup_path()), .study_user_file)
.user_dir <- function() file.path(dirname(.study_setup_path()), "user")
.user_files <- function(root) {
  f <- list.files(file.path(root, .user_dir()), "[.][Rr]$", recursive = TRUE)
  if (length(f)) file.path(.user_dir(), f)
}

# The study's setup files in the order a program runs them, relative to the
# study folder: the company's, the generated one, the user's
.study_setup_files <- function() {
  c(company = .company_setup_path(), setup = .study_setup_path(), user = .study_user_path())
}

# Those of them that are in `root`, in that order (a study made before
# #910 has study_setup.R alone): the study setup's fingerprint, as the
# programs record it (every file that is there)
.study_setup_present <- function(root) {
  f <- file.path(root, .study_setup_files())
  names(f) <- names(.study_setup_files())
  f[file.exists(f)]
}

# Those a program runs: an old study_setup.R kept as it was runs neither
# of the other two (what the readers of the setup's code read)
.study_setup_run <- function(root) {
  f <- .study_setup_present(root)
  if ("setup" %in% names(f) && .is_old_setup(f[["setup"]])) return(f["setup"])
  f
}

.setup_marker <- c(
  standard = "^# ==== tflplanner: company standard",
  study = "^# ==== tflplanner: study",
  user = "^# ==== your study")

.setup_marker_standard <- function(date = Sys.Date(),
                                   about = company_standards()$about) {
  v <- function(k) {
    x <- about$value[match(k, about$key)]
    if (length(x) && !is.na(x) && nzchar(x)) x else NA_character_
  }
  std <- paste(stats::na.omit(c(v("name"), v("version"))), collapse = " ")
  if (!nzchar(std)) std <- "built-in"
  upd <- v("updated")
  paste0("# ==== tflplanner: company standard (copied ", format(date, "%Y-%m-%d"),
         ", standards ", std, if (!is.na(upd)) paste0(" of ", upd), ") ====")
}

.setup_marker_study <-
  "# ==== tflplanner: study (written by tflplanner -- do not edit) ===="
.setup_marker_user <- "# ==== your study: edit freely below ===="

#' The company's setup code
#'
#' The code every program of a study runs first: `setup_code.yml` of the
#' series the study is made with, with `{STUDY_ID}` filled in.  A new study
#' gets a copy (`programs/company_setup.R`); a later change to the series
#' does not change a study made before.
#'
#' @param study_id The study's id (`{STUDY_ID}`); `NA` leaves it.
#' @param study A study's folder: the code of its copy of its series.
#' @param series The name of a series ([tflspec::tfl_series_list()]): its
#'   code.  With neither, the code of the series tflspec ships.
#' @return The code, one element per line.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' setup_code("ABC-1")  # the series' lines, with the study's id in
#' options(old)
#' @export
setup_code <- function(study_id = NA, study = NULL, series = NULL) {
  code <- .series_setup(study, series)$setup_code$code
  code[is.na(code)] <- ""
  if (!is.na(study_id)) code <- gsub("{STUDY_ID}", study_id, code, fixed = TRUE)
  code
}

# The setup code of a study's series (`study`: its folder), of the series
# named `series`, or (neither, or a study with no copy of one) of the one
# tflspec ships, as tflspec::tfl_setup_program() takes it: `about`, where it
# is from, and `setup_code`.  A series that has none is an error saying where
# it belongs, as for its other part files: there is no other source
.series_setup <- function(study = NULL, series = NULL) {
  have <- if (!is.null(study)) .study_series_copy_of(list(spec = list(study = list(dir = study))))$series
  if (length(have)) {
    f <- .study_part_file(study, "setup_code")
    series <- have[[1L]]
  } else {
    series <- series %||% tflspec::.style_series_default
    f <- file.path(.copy_find(series)$path, .setup_part_file)
    if (!file.exists(f)) {
      stop("The series ", series, " has no setup code, which every program of a study runs first: put its ",
           .setup_part_file, " at ", f, ".", call. = FALSE)
    }
  }
  list(about = data.frame(key = "name", value = paste("series", series)),
       setup_code = tflspec::tfl_read_setup_code(f))
}
.setup_part_file <- "setup_code.yml"

# The setup code of the home's standards (`std`; the workbook's sheet
# setup_code, or the row `setup` of its sheet code_templates) when somebody has changed it and `series` does not have it: a
# new study is made with its series' and does not use it, which is said once
# (`t`: the app's translator).  character() else
# The sheet comes into a home with the whole workbook -- one a person exported
# and installed, or written when a TOC's columns are remembered
# (remember_toc_map()) -- so it may hold what was shipped then, changed by
# nobody: `.setup_code_shipped`, the .md5_lines() of every text shipped so
# far.  A new one: its md5 added, the old ones kept (a test asks for it)
.setup_code_shipped <- "43b0ee0df921e7410cab82cda2800471"
.home_setup_left <- function(series, std = company_standards(), t = identity) {
  own <- trimws(std$setup_code$code, "right")
  tpl <- std$code_templates$code[std$code_templates$name %in% "setup"]
  left <- c(if (length(own) && !.md5_lines(own) %in% .setup_code_shipped &&
                !identical(own, trimws(setup_code(series = series), "right"))) "setup_code",
            if (any(!is.na(tpl) & nzchar(trimws(tpl)))) "code_templates: setup")
  if (!length(left)) return(character())
  sprintf(t("The setup code of the company standards (sheet %s) is not used: a study starts with its series' own. Put your lines into %s of the series %s."),
          paste(left, collapse = ", "), .setup_part_file, series)
}

# The setup code of a standards workbook, checked: Excel's curly quotes
# (AutoCorrect turns " and ' into them) are not R's, and the lines must
# parse together.  `code` as read, a line a row (row 1 under the header).
.check_setup_code <- function(code) {
  code[is.na(code)] <- ""
  smart <- "[\u201c\u201d\u2018\u2019]"
  bad <- grep(smart, code)
  if (length(bad)) {
    stop("Standards sheet `setup_code`: curly quotes (\u201c \u201d \u2018 \u2019) ",
         "on line(s) ", paste(bad, collapse = ", "),
         " (Excel row(s) ", paste(bad + 1L, collapse = ", "), "): ",
         "R needs straight quotes (\" '). Retype them, or turn off ",
         "Excel's AutoCorrect \"smart quotes\".", call. = FALSE)
  }
  txt <- gsub("{STUDY_ID}", "STUDYID", code, fixed = TRUE)
  tryCatch(parse(text = txt, keep.source = FALSE), error = function(e) {
    stop("Standards sheet `setup_code` is not R code that runs: ",
         sub("^<text>:", "line ", conditionMessage(e)), call. = FALSE)
  })
  invisible(code)
}

# The datasets the study's reports use (their analyses, populations --
# a report's own set too: a figure's program makes its subjects from it --
# listings' data, figures' reads and code steps' registers), upper case.
.reports_datasets <- function(x) {
  po <- .study_rows(x, "populations")
  ad <- .adata_rows(x)
  l <- x$lf$listings
  pops <- unique(c(x$ard$analyses$population_id, l$population_id, x$outputs$population))
  ids <- unique(c(x$ard$analyses$data, x$ard$analyses$denominator, l$data))
  ds <- c(unlist(lapply(output_ids(x), function(id)
            tryCatch(.report_datasets(x, id), error = function(e) character()))),
          po$dataset[match(pops[!is.na(pops)], po$population_id)],
          unlist(lapply(ids[!is.na(ids) & ids %in% ad$data_id], .adata_datasets,
                        ad = ad, po = po)))
  toupper(unique(ds[!is.na(ds) & nzchar(ds)]))
}

# The study's spec with its data catalog cut to the datasets a report uses:
# the setup reads what the study's reports need, not every file the catalog
# lists (a dataset no report uses may not be on disk).  The order is the
# catalog's.
.setup_catalog_used <- function(study, x) {
  used <- .reports_datasets(x)
  d <- study$data$datasets
  if (length(d)) {
    keep <- vapply(d, function(z) toupper(as.character(z$dataset %||% NA)[1L]) %in% used, NA)
    study$data$datasets <- d[keep]
  }
  study
}

# a study_setup.R split into its parts (each a string, the line ends
# kept), or NULL when its markers are not there in order.  Lines before the
# first marker go with part 1; a marker line repeated further down is the
# part's text.
.split_study_setup <- function(txt) {
  if (!nzchar(txt)) return(NULL)
  lines <- strsplit(txt, "(?<=\n)", perl = TRUE, useBytes = TRUE)[[1L]]
  at <- integer()
  from <- 1L
  for (m in .setup_marker) {
    i <- grep(m, lines, useBytes = TRUE)
    i <- i[i >= from]
    if (!length(i)) return(NULL)
    at <- c(at, i[1L])
    from <- i[1L] + 1L
  }
  part <- function(from, to) {
    x <- if (to < from) "" else paste(lines[seq.int(from, to)], collapse = "")
    Encoding(x) <- "UTF-8"
    x
  }
  list(standard = part(1L, at[2L] - 1L),
       study = part(at[2L], at[3L] - 1L),
       user = part(at[3L], length(lines)))
}

.read_bytes <- function(f) {
  n <- file.size(f)
  if (is.na(n) || !n) return("")
  txt <- rawToChar(readBin(f, "raw", n))
  Encoding(txt) <- "UTF-8"
  txt
}

.write_bytes <- function(txt, f) {
  .save_write(f, {
    con <- file(f, "wb")
    on.exit(close(con))
    writeBin(charToRaw(txt), con)
  })
}

.lines_text <- function(lines) paste0(paste(enc2utf8(lines), collapse = "\n"), "\n")

# a part 2 as written still matches its checksum
.study_part_intact <- function(part) {
  lines <- strsplit(gsub("\r", "", part, fixed = TRUE), "\n", fixed = TRUE)[[1L]]
  lines <- lines[-1L]
  chk <- sub("^#  Checksum   : *", "",
             grep("^#  Checksum   :", lines, value = TRUE, useBytes = TRUE))
  length(chk) == 1L && .body_intact(lines, chk)
}

#' The study's setup programs
#'
#' Every ARD, report and figure program of a study starts with its setup:
#' each sources `programs/study_setup.R` first (a figure's then
#' `programs/tfl/fig_setup.R`, which sources it too).  The study's setup is
#' three files, run in this order:
#'
#' 1. `programs/company_setup.R`, the company's code: [setup_code()],
#'    copied when the study is made (`company_setup_code()`; its first
#'    line says when, and which series).  It is the study's after that:
#'    tflplanner never writes it again.
#' 2. `programs/study_setup.R` (`study_setup_code()`), written by
#'    tflplanner on every save -- do not edit it: the study's folders
#'    ([study_layout()]: `path_adam`, `path_sdtm` ...), what it is
#'    (`study_id`, `study_title`, `study_short_title`, `study_compound`,
#'    `study_phase`, `study_description` from `study.yml`), the study's
#'    rounding and data ([tflspec::tfl_study_setup_code()]),
#'    and the helpers ([study_helpers_code()]) -- its common section --; the
#'    ARD programs' packages, statistics and formats (its ARD section, from
#'    the ARD definition and the company's ARD catalogs); the reports' font,
#'    tokens, header and footer, `record_report()` and the checks of a
#'    report's own code (its page section) ([tflspec::tfl_setup_program()]).
#'    It runs the other two: the company's first, the user's last.  An ARD
#'    records the md5 of its common and ARD sections, a report the whole
#'    file's: a change of the page does not mark the ARDs outdated.
#' 3. `programs/study_user.R`, the study's own code; tflplanner never
#'    writes it again.
#'
#' `study_setup.R` runs once per program run: every ARD and report program
#' sets the option `tflplanner.run` (a token of this run) when it starts and
#' clears it at its end, and a figure report, which sources the study's
#' setup twice (itself, and through `fig_setup.R`), runs it once,
#' so the company's code and the user's run once and what the user's sets
#' stays.  The program run again (in the same R or not) runs it again, as
#' does another study folder; the setup sourced without a program's run (by
#' hand, the Plot Designer) runs each time.  `rm(.tfl_free_ran)` runs it
#' again by hand.  A `study_setup.R` edited
#' by hand is written again on the next save, the edited one first put in
#' `programs/.edited/`.
#'
#' A study made before has one `study_setup.R` of three marked parts.  Its
#' first save splits it: part 1 to `company_setup.R` and part 3 to
#' `study_user.R`, byte for byte, and `study_setup.R` is written new (the
#' old one kept in `programs/.edited/`).  When its marker lines are missing
#' or repeated, its part 2 was edited, or `company_setup.R` or
#' `study_user.R` is there already with other content, nothing is
#' converted: the old file stays as it is and runs, a copy goes to
#' `programs/.edited/`, and the save says why.
#'
#' @param meta The study's fields (`study_id`, `title`, ...), as an
#'   `rtfstudy`'s `meta`.
#' @param date The date the banner says it was generated (or, for the
#'   company's code, copied).
#' @param study The study's spec ([tflspec::tfl_read_study_spec()]), or a
#'   table / report spec of the sheets, whose rounding, data, font, tokens,
#'   header and footer `study_setup.R` sets; `NULL` (the default): none.
#' @param ard The study's ARD definition ([tflspec::tfl_ard_spec()]): the
#'   ARD section; `NULL`: none.
#' @param series For the company's code: the name of the series it is copied
#'   from.  With `study`, a study's folder, it is that study's copy of its
#'   series; with neither, the series tflspec ships ([setup_code()]).
#' @return The program, one element per line.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' meta <- list(study_id = "ABC-1", title = "A study of Drug X")
#' head(study_setup_code(meta), 12)
#' company_setup_code(meta)
#' options(old)
#' @export
study_setup_code <- function(meta, date = Sys.Date(), study = NULL, ard = NULL) {
  ctx <- .setup_context_args()
  tflspec::tfl_setup_program("study_setup", meta = meta, study = study, ard = ard,
                             standards = .ard_standards(),
                             attached = ctx$attached, layout = study_layout(), date = date,
                             generator = .setup_generator())
}

# The study's values study_setup.R is written from, besides its fields: its
# spec (its rounding among it), its ARD definition (none when it has no
# analyses or does not hold: the save says why, .save_ard()).  `spec`: the
# ARD definition the caller has read already (the save: .save_ard()'s, NULL
# when it does not hold), so a save reads it once, as often for 2 reports as
# for 19 (#738); missing: read here
.study_setup_inputs <- function(p, spec) {
  a <- p$ard
  ard <- if (!is.null(a) && is.data.frame(a$analyses) && nrow(a$analyses)) {
    if (!missing(spec)) spec else {
      a <- stats::setNames(lapply(names(.ard_sheets()), function(s)
        .normalize_ard_sheet(a[[s]], s)), names(.ard_sheets()))
      tryCatch(.ard_spec_last(a), error = function(e) NULL)
    }
  }
  # (the study's spec, its page text as the reports' programs read it)
  list(study = .study_page_text(.setup_catalog_used(p$spec$study, p)), ard = ard)
}

#' @rdname study_setup_code
#' @export
company_setup_code <- function(meta, date = Sys.Date(), study = NULL, series = NULL) {
  tflspec::tfl_setup_program("company_setup", meta = meta, standards = .series_setup(study, series),
                             layout = study_layout(), date = date)
}

# programs/study_user.R as a new study gets it
.study_user_code <- function() {
  tflspec::tfl_setup_program("study_user", layout = study_layout())
}

# A study_setup.R in the form before #910: any that is not one tflplanner
# writes now (its `.tfl_free <-` line), so a file with a marker gone, or
# one written by hand, is checked and kept rather than written over
.is_old_setup <- function(f) {
  !any(startsWith(readLines(f, warn = FALSE, encoding = "UTF-8"), ".tfl_free <- "))
}

# Write `txt` to `f` through a file beside it, so a failure leaves `f` as it was
.write_bytes_staged <- function(txt, f) {
  tmp <- paste0(f, ".tmp-split")
  .write_bytes(txt, tmp)
  on.exit(unlink(tmp), add = TRUE)
  .save_write(f, if (!file.rename(tmp, f)) stop("could not write ", f))
  invisible(f)
}

# Split an old study_setup.R (three marked parts) into company_setup.R
# (part 1), study_user.R (part 3) and a new generated study_setup.R.  The
# rows of what it did; attribute "note": why it kept the old file.
.split_old_setup <- function(meta, root, study = NULL, ard = NULL) {
  f <- file.path(root, .study_setup_path())
  free <- file.path(root, c(company = .company_setup_path(), user = .study_user_path()))
  names(free) <- c("company", "user")
  row <- function(file, status) data.frame(file = file, status = status, stringsAsFactors = FALSE)
  txt <- .read_bytes(f)
  lines <- strsplit(txt, "\n", fixed = TRUE, useBytes = TRUE)[[1L]]
  once <- vapply(.setup_marker, function(m) sum(grepl(m, lines, useBytes = TRUE)) == 1L, NA)
  parts <- if (all(once)) .split_study_setup(txt)
  why <- if (is.null(parts)) {
    "its marker lines are missing, repeated or out of order"
  } else if (!.study_part_intact(parts$study)) {
    "its tflplanner part was edited by hand"
  } else {
    want <- c(company = parts$standard, user = parts$user)
    clash <- vapply(names(free), function(k) file.exists(free[[k]]) &&
                      !identical(.read_bytes(free[[k]]), want[[k]]), NA)
    if (any(clash)) "company_setup.R or study_user.R is there already, with other content"
  }
  if (!is.null(why)) {
    if (!.backed_up(f, root)) .back_up_edited(f, root)
    out <- row(f, "kept")
    attr(out, "note") <- why
    return(out)
  }
  # staged: the two free files, then the new study_setup.R; a failure
  # takes back what was written and leaves the old file
  .back_up_edited(f, root)
  made <- character()
  ok <- tryCatch({
    for (k in names(free)) {
      if (!file.exists(free[[k]])) {
        .write_bytes_staged(want[[k]], free[[k]])
        made <- c(made, free[[k]])
      }
    }
    .write_bytes_staged(.lines_text(.program_lines(
      study_setup_code(meta, study = study, ard = ard))), f)
    TRUE
  }, error = function(e) {
    unlink(made)
    e
  })
  if (!isTRUE(ok)) {
    out <- row(f, "kept")
    attr(out, "note") <- conditionMessage(ok)
    return(out)
  }
  rbind(row(free[["company"]], "split"), row(free[["user"]], "split"), row(f, "split"))
}

# programs/.edited/ has a copy of `f` as it is now (a kept old file is
# backed up once, not on every save)
.backed_up <- function(f, root) {
  b <- list.files(file.path(root, .edited_dir),
                  paste0("^", sub("[.][Rr]$", "", basename(f)), "_.*[.]R$"), full.names = TRUE)
  length(b) > 0L && unname(tools::md5sum(f)) %in% unname(tools::md5sum(b))
}

# The lines of a generated program as .write_program() writes them (its
# checksum after the Generated line)
.program_lines <- function(code) {
  at <- grep("^#  Generated  :", code)[1L]
  append(code, paste("#  Checksum   :", .body_hash(code)), at)
}

# The study's setup files, written with the study.  study_setup.R: written
# when it changed (one edited by hand goes to programs/.edited/ first);
# company_setup.R and study_user.R: written when missing, never after.  An
# old study_setup.R is split first (.split_old_setup()).  The rows of what
# the save did; attribute "note": why an old file was kept as it was.
.save_study_setup <- function(meta, root, study = NULL, ard = NULL) {
  f <- file.path(root, .study_setup_path())
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  row <- function(file, status) data.frame(file = file, status = status, stringsAsFactors = FALSE)
  rows <- list()
  if (file.exists(f) && .is_old_setup(f)) {
    sp <- .split_old_setup(meta, root, study, ard)
    if (!is.null(attr(sp, "note"))) return(sp)
    rows <- list(sp)
  }
  for (k in c("company", "user")) {
    g <- file.path(root, .study_setup_files()[[k]])
    if (!file.exists(g)) {
      .write_bytes(.lines_text(if (k == "company") company_setup_code(meta, study = root) else .study_user_code()), g)
      rows <- c(rows, list(row(g, "written")))
    }
  }
  status <- .put_program(study_setup_code(meta, study = study, ard = ard), f, root)
  # (a split wrote it already: that row says so)
  if (!length(rows) || !any(rows[[1L]]$status == "split")) rows <- c(rows, list(row(f, status)))
  do.call(rbind, rows)
}

# The fingerprint of the study's setup an ARD records when it is built, so
# a change to one of its files (company_setup.R, study_setup.R,
# study_user.R) that can change the ARD marks it for a rebuild: their md5s
# joined by "+", those that are there, in that order (a study made before
# #910: study_setup.R's alone; "" when there is none) -- of study_setup.R
# its common and ARD sections only (.setup_md5()), so a change of the page
# section does not mark the ARDs outdated.  The programs work it out the
# same way (save_ard(), setup_md5() of study_helpers.R).
.study_setup_hash <- function(root) {
  paste(vapply(.study_setup_present(root), .setup_md5, ""), collapse = "+")
}

# The md5 of a setup file as an ARD depends on it: tflspec's setup_md5()
# (programs/study_helpers.R), byte for byte -- of study_setup.R the bytes
# from its line "# ==== common:" to its line "# ==== page:" (its common
# and ARD sections); of a file without them, the whole file; "" when the
# file is not there.  A test keeps the two the same.
.setup_md5 <- function(file) {
  if (!file.exists(file)) return("")
  b <- readBin(file, "raw", file.size(file))
  from <- grepRaw("\n# ==== common:", b, fixed = TRUE)
  to <- grepRaw("\n# ==== page:", b, fixed = TRUE)
  if (length(from) && length(to) && to > from) {
    tmp <- tempfile(fileext = ".R")
    on.exit(unlink(tmp), add = TRUE)
    writeBin(b[(from + 1L):to], tmp)
    file <- tmp
  }
  unname(tools::md5sum(file))
}

# The study setup an ARD was built with, from its record (<id>.csv):
# the md5s save_ard() recorded of company_setup.R, study_setup.R and
# study_user.R (option tflspec.ard_sources), joined as .study_setup_hash()
# joins them ("" when none was recorded)
.ard_recorded_setup <- function(r) {
  v <- vapply(c("company", "setup", "user"), function(k) {
    x <- if (k %in% names(r)) as.character(r[[k]])[1L] else NA_character_
    if (length(x) && !is.na(x)) x else ""
  }, "")
  paste(v[nzchar(v)], collapse = "+")
}

# Built with another study setup than the one there now?  An output built
# before the setup was recorded ("" or NA) is not.
.setup_changed <- function(recorded, root, now = .study_setup_hash(root)) {
  !is.na(recorded) & nzchar(recorded) & recorded != now
}

# A report's setup: the study's setup files (company_setup.R, study_setup.R,
# study_user.R: their fingerprints joined by "+", each whole -- a report
# reads every section of study_setup.R --, those that are there; a study
# made before #910, study_setup.R's alone), then "|" and nothing (the place
# of the report setup of before, report_setup.R, now study_setup.R's page
# section: a record made with one is outdated once): "<study>|" -- what a
# report program records (record_report() in study_setup.R's page section,
# which tflspec writes: tfl_setup_program()).  After the setup files, the
# R files of the series whose functions study_setup.R sources: its
# record_report() counts them too (tflspec#1096), so a series function
# changed outdates the reports made with it.
.report_setup_hash <- function(root) {
  st <- .study_setup_present(root)
  st <- c(unname(st), .setup_series_r_files(root, st))
  paste(paste(unname(tools::md5sum(st)), collapse = "+"), "", sep = "|")
}

# The R files the company's and the study's own code source, and those they
# source (paths from the study folder, or whole): every program runs them, so a
# change of one is a change of the setup.  A source() that names no file as text:
# the files of programs/user/ count.  Kept while the files read are the same
.setup_sourced_cache <- new.env(parent = emptyenv())
.setup_sourced <- function(root) {
  f <- .study_setup_present(root)
  kept <- .setup_sourced_cache[[root]]
  if (!is.null(kept) && identical(kept$stamp, .files_stamp(c(f, kept$read)))) return(kept$files)
  old <- "setup" %in% names(f) && .is_old_setup(f[["setup"]])
  s <- .sourced_files(root, unname(f[old | names(f) != "setup"]))
  files <- unique(c(s$files, if (!s$all) .user_files(root)))
  read <- c(.data_file(root, files), list.dirs(file.path(root, .user_dir())))
  .setup_sourced_cache[[root]] <- list(stamp = .files_stamp(c(f, read)), read = read, files = files)
  files
}

# The setup files as the screen counts them, and those they source: each by its md5,
# study_setup.R as the app wrote it by its name alone.  What is in that one is the study's definition, counted
# by who asks, and the datasets the study's reports read: another report's, saved, are
# no change of this one.
.setup_own_print <- function(root) {
  f <- .study_setup_present(root)
  md5 <- .md5_kept(f)
  at <- match("setup", names(f))
  if (!is.na(at)) {
    key <- paste("as written", md5[at])
    if (is.null(.code_file_cache[[key]])) .code_file_cache[[key]] <- !is.na(.program_file_hash(f[[at]]))
    if (.code_file_cache[[key]]) md5[at] <- "as written"
  }
  own <- .setup_sourced(root)
  c(paste(names(f), md5), paste(own, .md5_kept(.data_file(root, own))))
}

# The series' R files study_setup.R's record_report() counts, in its order:
# for each study copy of a series it names there
# (`file.path(path_spec, "series", "<series>", "R")`), the copy's R files,
# sorted.  None for a study_setup.R that names none (no series functions,
# or a tflspec before #1096).
.setup_series_r_files <- function(root, files = .study_setup_present(root)) {
  f <- files[names(files) == "setup"]
  if (!length(f)) return(character())
  txt <- paste(readLines(f[[1L]], warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  at <- regexpr("record_report <- function(", txt, fixed = TRUE)
  if (at < 0L) return(character())
  txt <- substring(txt, at)
  end <- regexpr("row <- data.frame(", txt, fixed = TRUE)
  if (end > 0L) txt <- substring(txt, 1L, end)
  re <- "file[.]path[(]path_spec, \"series\", \"([^\"]+)\", \"R\"[)]"
  hit <- regmatches(txt, gregexpr(re, txt))[[1L]]
  series <- unique(sub(re, "\\1", hit))
  as.character(unlist(lapply(series, function(s) {
    sort(list.files(file.path(.series_copy_root(root), s, "R"), "[.][Rr]$", full.names = TRUE))
  })))
}

# Made with another report setup than the one there now?  A record of
# study_setup.R alone (made before a report setup was counted) is held to
# it alone -- the setup files', not the series' R files counted since
# (tflspec#1096); one made before the setup was recorded ("" or NA) is not.
.report_setup_changed <- function(recorded, root, now = .report_setup_hash(root)) {
  old <- !grepl("|", recorded, fixed = TRUE)
  files_only <- paste(unname(tools::md5sum(.study_setup_present(root))), collapse = "+")
  cmp <- ifelse(old, files_only, now)
  !is.na(recorded) & nzchar(recorded) & recorded != cmp
}
