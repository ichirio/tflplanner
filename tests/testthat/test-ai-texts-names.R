# The texts sent to the AI (inst/ai/agent/*.md, inst/ai/tflspec-ai-*.md)
# name templates and arguments.  A name that is not in the installed series
# makes the AI's first draft stop in the check, so each one is looked up here.
# (A style KIND of a table, such as param_change or shift, is no template: it
# is named only where no template is meant, and this test does not look at it.)

.ai_text_files <- function() {
  ai <- system.file("ai", package = "tflplanner")
  skip_if_not(nzchar(ai), "AI texts not installed")
  c(list.files(file.path(ai, "agent"), "[.]md$", full.names = TRUE),
    list.files(ai, "^tflspec-ai-.*[.]md$", full.names = TRUE))
}

.ai_text <- function(f) paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")

# a template of the installed series: its own and its extended ones' arguments
.series_params <- function() {
  dir <- system.file("series", "tflspec_v1", "templates", package = "tflspec")
  skip_if_not(nzchar(dir), "tflspec series not installed")
  y <- lapply(list.files(dir, "[.]yml$", full.names = TRUE), yaml::read_yaml)
  names(y) <- sub("[.]yml$", "", list.files(dir, "[.]yml$"))
  own <- function(n) c(names(y[[n]]$params), unlist(lapply(y[[n]]$extends, own)))
  stats::setNames(lapply(names(y), own), names(y))
}

.matches <- function(x, re) regmatches(x, gregexpr(re, x, perl = TRUE))[[1L]]

test_that("every template the AI texts name is one of the series", {
  tpl <- names(.series_params())
  for (f in .ai_text_files()) {
    x <- .ai_text(f)
    series <- sub("^tflspec_v1/", "", .matches(x, "tflspec_v1/[A-Za-z0-9_]+"))
    # `a`, `b` and `c` right after the word template(s)
    runs <- .matches(x, "(?:[Tt]emplates?|テンプレート) *(?:`[^`\n]+`(?:,| and| or| と|、)? *)+")
    after <- gsub("`", "", unlist(lapply(runs, .matches, re = "`[^`\n]+`")))
    after <- after[grepl("^[a-z][a-z0-9_]*$", after)]
    expect_identical(setdiff(unique(c(series, after)), tpl), character(0),
                     info = basename(f))
  }
})

test_that("every argument an example gives a template is one of its arguments", {
  par <- .series_params()
  for (f in .ai_text_files()) {
    x <- .ai_text(f)
    given <- list()
    # template: {name: tflspec_v1/f_km, a: 1, b: 2}
    for (m in .matches(x, "template: *\\{ *name: *tflspec_v1/[A-Za-z0-9_]+[^}]*\\}")) {
      t <- sub("^.*name: *tflspec_v1/([A-Za-z0-9_]+).*$", "\\1", gsub("\n", " ", m))
      keys <- gsub("^[,{ ]+|: *$", "", .matches(sub("^template: *", "", m), "(?:^|[,{]) *[a-z_][a-z0-9_]*:"))
      given[[length(given) + 1L]] <- list(t, setdiff(keys, "name"))
    }
    # template:\n    name: tflspec_v1/f_km\n    a: 1
    lines <- strsplit(x, "\n", fixed = TRUE)[[1L]]
    for (i in grep("^ *template: *$", lines)) {
      ind <- nchar(sub("[^ ].*$", "", lines[i]))
      j <- i + 1L
      while (j <= length(lines) && nchar(sub("[^ ].*$", "", lines[j])) > ind &&
             nzchar(trimws(lines[j]))) j <- j + 1L
      blk <- lines[seq_len(j - i - 1L) + i]
      nm <- sub("^ *name: *tflspec_v1/([A-Za-z0-9_]+) *$", "\\1", grep("^ *name: *tflspec_v1/[A-Za-z0-9_]+ *$", blk, value = TRUE))
      if (length(nm) != 1L) next
      keep <- blk[nchar(sub("[^ ].*$", "", blk)) == ind + 2L]
      keys <- sub("^ *([A-Za-z_][A-Za-z0-9_]*):.*$", "\\1", grep("^ *[A-Za-z_][A-Za-z0-9_]*:", keep, value = TRUE))
      given[[length(given) + 1L]] <- list(nm, setdiff(keys, "name"))
    }
    for (g in given) {
      if (!g[[1L]] %in% names(par)) next
      expect_identical(setdiff(g[[2L]], par[[g[[1L]]]]), character(0),
                       info = paste(basename(f), g[[1L]]))
    }
  }
})
