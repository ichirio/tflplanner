# The agent's drafts, from a stored answer (tests/testthat/fixtures/
# answers-toc, the answers' form of before): each report of the answer
# written as ai/spec/outputs/<id>.yml, its assumptions under the draft's
# `ai:` key -- as the agent writes them now.  A figure's answer (its
# design) is written as the figure's report file, as the check writes it.
# Returns the ids written.
ai_drafts_from_answer <- function(study_dir, text, task = "table") {
  if (length(text) == 1L && file.exists(text)) {
    text <- readLines(text, encoding = "UTF-8", warn = FALSE)
  }
  a <- tfl_ai_parse(text, task)
  area <- file.path(study_dir, "ai", "spec", "outputs")
  dir.create(area, recursive = TRUE, showWarnings = FALSE)
  if (identical(task, "figure")) {
    id <- a$output_id
    ctxs <- readRDS(file.path(study_dir, "ai", "requests", "_contexts.rds"))
    ctx <- NULL
    for (x in ctxs) {
      if (identical(x$context$task, "figure") && id %in% .ai_file_id(x$ids)) ctx <- x$context
    }
    stopifnot(!is.null(ctx))
    a <- .ai_fig_as_files(a, id, ctx)
    stopifnot(is.null(a$error))
  }
  rows <- a$assumption_rows
  for (id in names(a$outputs)) {
    o <- a$outputs[[id]]
    r <- if (!is.null(rows)) rows[is.na(rows$output_id) | rows$output_id == id, , drop = FALSE]
    if (!is.null(r) && nrow(r)) {
      o$ai <- list(assumptions = lapply(seq_len(nrow(r)), function(i) {
        e <- list(where = r$where[i], item = r$item[i], assumption = r$assumption[i],
                  value = r$value[i])
        if ("question" %in% names(r) && !is.na(r$question[i])) e$question <- r$question[i]
        e[!vapply(e, function(v) is.null(v) || (length(v) == 1L && is.na(v)), NA)]
      }))
    }
    tflspec::tfl_write_output(o, file.path(area, paste0(id, ".yml")))
  }
  invisible(names(a$outputs))
}

# Every stored answer of a fixtures folder as drafts (figure-*.md as
# figures); `only`: the requests' names to take (NULL: all)
ai_drafts_from_fixtures <- function(study_dir, dir = test_path("fixtures", "answers-toc"),
                                    only = NULL) {
  fs <- list.files(dir, "[.]md$", full.names = TRUE)
  if (!is.null(only)) fs <- fs[sub("[.]md$", "", basename(fs)) %in% only]
  ids <- character()
  for (f in fs) {
    task <- if (startsWith(basename(f), "figure")) "figure" else "table"
    ids <- c(ids, ai_drafts_from_answer(study_dir, f, task))
  }
  invisible(ids)
}

# tflspec's own example data as the transport files of a study: `root`/adam, or
# inside the study's folder (`root`/study/adam).  Returns that folder.
agent_study <- function(root, adam_inside = FALSE) {
  ad <- if (adam_inside) file.path(root, "study", "adam") else file.path(root, "adam")
  dir.create(ad, recursive = TRUE, showWarnings = FALSE)
  for (x in c("adsl", "adae", "adrs", "adlb", "adtte")) {
    df <- getExportedValue("tflspec", x)
    for (v in names(df)) if (is.factor(df[[v]])) df[[v]] <- as.character(df[[v]])
    haven::write_xpt(df, file.path(ad, paste0(x, ".xpt")))
  }
  normalizePath(ad, winslash = "/")
}

# The studies the tests of the AI's run start from, each made once an R session
# when it is first asked for, in a home of its own; a test gets a copy
.toc_made <- new.env()

# `make(root)` makes a study in an empty folder; copied to `root`.  The files
# that name the folder it was made in (the ADaM's place, when it is outside the
# study) name the copy's: a copy that still names the first one is an error.
.toc_copy <- function(kind, root, make) {
  if (is.null(.toc_made[[kind]]) || !dir.exists(.toc_made[[kind]])) {
    from <- tempfile("toc-made-")
    dir.create(from)
    old <- options(tflplanner.home = tempfile("toc-home-"))
    on.exit(options(old), add = TRUE)
    make(from)
    .toc_made[[kind]] <- normalizePath(from, winslash = "/")
  }
  from <- .toc_made[[kind]]
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  to <- normalizePath(root, winslash = "/")
  stopifnot(all(file.copy(list.files(from, full.names = TRUE), to, recursive = TRUE, copy.date = TRUE)))
  for (f in list.files(file.path(to, "study"), "[.](yml|md|R|txt|json)$", recursive = TRUE,
                       full.names = TRUE, all.files = TRUE)) {
    x <- readBin(f, "raw", file.size(f))
    if (!length(grepRaw(basename(from), x, fixed = TRUE))) next
    y <- gsub(from, to, enc2utf8(readChar(f, length(x), useBytes = TRUE)), fixed = TRUE, useBytes = TRUE)
    stopifnot(!grepl(basename(from), y, fixed = TRUE, useBytes = TRUE))
    writeBin(charToRaw(y), f)
  }
  file.path(root, "study")
}

# The example oncology study (onco_toc_shell.xlsx, the package's ADaM) as
# tfl_ai_prepare() leaves it with a request a shell sheet; its ADaM beside it
# (`root`/adam) or inside.  Returns the study's folder.
ai_toc_study <- function(root, adam_inside = FALSE) {
  .toc_copy(if (adam_inside) "inside" else "beside", root, function(from) {
    d <- file.path(from, "study")
    ad <- agent_study(from, adam_inside = adam_inside)
    copy_init_series(d)
    tfl_ai_prepare(unit = "toc", d, system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner"),
                   adam = if (adam_inside) "adam" else ad, quiet = TRUE, size = 3L)
  })
}

# The same with the stored answers as its drafts
outs_study <- function(root) {
  .toc_copy("drafts", root, function(from) {
    d <- ai_toc_study(from)
    invisible(tfl_ai_migrate(d))
    ai_drafts_from_fixtures(d)
  })
}
