# A save of edits of some reports' own rows bridges those reports alone
# (#1203 G3): the files, the planner and the next save the same as when the
# whole study is bridged.

# a study's files after a save, by hash (study.yml without its time; the day
# they were written, which programs name, left out: two saves may lie on
# either side of midnight)
save_cut_files <- function(root) {
  f <- list.files(root, recursive = TRUE, all.files = TRUE)
  f <- f[grepl("^(spec|programs)/|^study\\.yml$", f) & !grepl("(^|/)\\.edited/|^spec/\\.rejected/", f)]
  days <- paste(format(Sys.Date() - 0:1), collapse = "|")
  text <- function(x) paste(readLines(x, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  out <- vapply(file.path(root, f), function(x) rlang::hash(gsub(days, "<day>", text(x))), "")
  names(out) <- f
  yml <- readLines(file.path(root, "study.yml"), encoding = "UTF-8", warn = FALSE)
  out[["study.yml"]] <- paste(yml[!startsWith(yml, "updated:")], collapse = "\n")
  out[order(names(out))]
}

test_that("a save bridges the edited reports alone and writes the same files as one of the whole study", {
  skip_on_cran()
  local_home()
  home <- getOption("tflplanner.home")
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  p0 <- suppressMessages(sample_study_copy(home))$planner
  ids <- p0$outputs$output_id
  type <- vapply(ids, function(i) report_info(p0, i)$type, "")
  table <- ids[type == "table"][1L]
  listing <- ids[type == "listing"][1L]
  analysed <- unique(stats::na.omit(p0$ard$analyses$output_id))
  edits <- list(
    description = function(p) {
      p$outputs$description[match(table, p$outputs$output_id)] <- "An edited description"
      p
    },
    page = function(p) set_page_cell(p, "page", "paper_size", table, "a4"),
    analysis = function(p) {
      p$ard$analyses$label[match(analysed[2L], p$ard$analyses$output_id)] <- "An edited label"
      p
    },
    codelist = function(p) {
      set_codelist(p, table, data.frame(variable = "SEX", value = c("M", "F"), label = c("Men", "Women")))
    },
    population = function(p) set_report_population(p, table, "SAF"),
    two = function(p) {
      set_page_cell(set_page_cell(p, "page", "paper_size", table, "a4"), "page", "paper_size", listing, "a4")
    },
    added = function(p) add_output(p, "T-NEW-1", type = "table"),
    removed = function(p) remove_output(p, table),
    moved_and_edited = function(p) {
      p$outputs <- p$outputs[rev(seq_len(nrow(p$outputs))), , drop = FALSE]
      rownames(p$outputs) <- NULL
      p$outputs$description[match(table, p$outputs$output_id)] <- "An edited description"
      p
    },
    study_and_report = function(p) set_study_token(set_page_cell(p, "page", "paper_size", table, "a4"), "STATUS", "Final"))
  # the study copied, edited, saved, edited again and saved
  saved <- function(edit, cut) {
    old <- find_study_quiet()
    s <- suppressMessages(sample_study_copy(home))
    whole <- 0L
    real <- .spec_bridge
    go <- function(s, edit) {
      st <- s
      st$planner <- .spec_ensure(edit(s$planner))
      suppressMessages(save_study(st, base = s, fill_widths = TRUE))
    }
    again <- function(p) {
      p$outputs$description[match(listing, p$outputs$output_id)] <- "The next edit"
      p
    }
    ahead <- .spec_ahead_reports
    with_mocked_bindings({
      go(open_study(s$meta$study_id), edit)
      first <- save_cut_files(s$path)
      n <- whole
      go(open_study(s$meta$study_id), again)
    },
    .spec_ahead_reports = function(p) if (cut) ahead(p),
    .spec_bridge = function(..., only = NULL) {
      if (is.null(only)) {
        whole <<- whole + 1L
        if (cut) .probe("whole by", vapply(sys.calls(), function(x) substr(paste(deparse(x[[1L]]), collapse = ""), 1L, 40L), ""))
      }
      real(..., only = only)
    })
    list(first = first, whole = n, second = save_cut_files(s$path),
         spec = open_study(s$meta$study_id)$planner$spec[c("study", "outputs", "text", "where")])
  }
  find_study_quiet <- function() {
    for (id in list_studies()$study_id) {
      path <- open_study(id)$path
      unregister_study(id)
      unlink(path, recursive = TRUE)
    }
  }
  for (k in names(edits)) {
    options(probe = character())
    a <- saved(edits[[k]], TRUE)
    if (k == "description") expect_identical(getOption("probe"), character())
    b <- saved(edits[[k]], FALSE)
    expect_identical(a$first, b$first, label = paste(k, "saved: the files"))
    expect_identical(a$second, b$second, label = paste(k, "then another save: the files"))
    # (the time it was saved, and the folder, aside)
    aside <- function(sp) {
      sp$study$dir <- sp$study$study$updated <- NULL
      sp$text[["study.yml"]] <- grep("^updated:", sp$text[["study.yml"]], value = TRUE, invert = TRUE)
      sp
    }
    a$spec <- aside(a$spec)
    b$spec <- aside(b$spec)
    expect_identical(a$spec, b$spec, label = paste(k, "opened again: the spec"))
    if (k %in% c("description", "page", "analysis", "two")) {
      expect_identical(a$whole, 0L, label = paste(k, ": bridges of the whole study"))
    }
  }
})
