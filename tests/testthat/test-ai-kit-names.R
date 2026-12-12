# The AI kit's texts (inst/ai) name only what exists: a series template as
# `<series>/<template>` is a file of inst/series, a template SPEC writes its
# arguments beside `name:` (no `data:` / `analysis:` / `content:` / `page:` /
# `args:` under `template:`), and no old key (`last_step`) is written.

kit_texts <- function() {
  root <- system.file("ai", package = "tflplanner")
  f <- list.files(root, "[.](md|yml)$", recursive = TRUE, full.names = TRUE)
  stats::setNames(lapply(f, readLines, warn = FALSE, encoding = "UTF-8"),
                  substring(f, nchar(root) + 2L))
}

series_names <- function() {
  list.dirs(system.file("series", package = "tflspec"), full.names = FALSE, recursive = FALSE)
}

# every `<series>/<name>` the texts write as a template's name: after
# `name:` / `{name:` or in backticks; `.yml` paths (`<series>/templates/...`)
# are not names
names_written <- function(txt, series) {
  out <- character()
  re <- sprintf("(?:name:\\s*|`)(%s)/([A-Za-z0-9_]++)(?![/A-Za-z0-9_])", paste(series, collapse = "|"))
  for (f in names(txt)) {
    m <- regmatches(txt[[f]], gregexpr(re, txt[[f]], perl = TRUE))
    for (x in unlist(m)) out <- c(out, paste0(f, ": ", sub("^(?:name:\\s*|`)", "", x, perl = TRUE)))
  }
  unique(out)
}

# the `template:` mappings that hold a step or an old key: a flow map
# (`template: {name: x, data: ...}`) or a block (`template:` and its keys)
old_template_keys <- function(txt, keys = c("data", "analysis", "content", "page", "args")) {
  out <- character()
  key_re <- sprintf("[{,]\\s*(%s):", paste(keys, collapse = "|"))
  for (f in names(txt)) {
    x <- txt[[f]]
    for (i in grep("template:\\s*\\{", x)) {
      body <- sub("^.*?template:\\s*\\{", "", x[i], perl = TRUE)
      body <- paste0("{", sub("\\}.*$", "", body))
      if (grepl(key_re, body, perl = TRUE)) out <- c(out, sprintf("%s:%d: %s", f, i, trimws(x[i])))
    }
    for (i in grep("^\\s*(- )?template:\\s*$", x)) {
      ind <- nchar(sub("^(\\s*).*$", "\\1", x[i])) + if (grepl("^\\s*- ", x[i])) 2L else 0L
      j <- i + 1L
      kid <- NA_integer_
      while (j <= length(x)) {
        if (nzchar(trimws(x[j]))) {
          k <- nchar(sub("^(\\s*).*$", "\\1", x[j]))
          if (k <= ind) break
          if (is.na(kid)) kid <- k
          if (k == kid && grepl(sprintf("^\\s*(%s):", paste(keys, collapse = "|")), x[j])) {
            out <- c(out, sprintf("%s:%d: %s", f, j, trimws(x[j])))
          }
        }
        j <- j + 1L
      }
    }
  }
  out
}

test_that("the kit's texts name series templates that exist", {
  txt <- kit_texts()
  expect_gt(length(txt), 20L)
  series <- series_names()
  expect_true("tflspec_v1" %in% series)
  written <- names_written(txt, series)
  expect_gt(length(written), 5L)
  have <- unlist(lapply(series, function(s) {
    paste0(s, "/", sub("[.]yml$", "", list.files(file.path(system.file("series", package = "tflspec"),
                                                          s, "templates"), "[.]yml$")))
  }))
  gone <- written[!sub("^[^:]*: ", "", written) %in% have]
  expect_identical(gone, character())
})

test_that("the kit's texts write a template's arguments beside `name:`, and no old key", {
  txt <- kit_texts()
  expect_identical(old_template_keys(txt), character())
  expect_identical(unlist(lapply(names(txt), function(f) {
    at <- grep("last_step", txt[[f]], fixed = TRUE)
    if (length(at)) paste0(f, ":", at)
  })), NULL)
})

test_that("the rule test finds what it looks for (on written examples)", {
  ex <- list(a.md = c("A `tflspec_v1/demog` and `tflspec_v1/tflspec_listing`,",
                      "`template: {name: tflspec_v1/lab_tox_shift, data: {record_where: !r TRUE}}`",
                      "see `tflspec_v1/templates/standard_table_style.yml`",
                      "template: {name: tflspec_v1/tflspec_listing, from: ADAE}"),
             b.yml = c("template:", "  name: km", "  by: TRT01A", "  analysis:", "    x: 1",
                       "page:", "  titles: ~"),
             c.yml = c("- template:", "    name: km", "    content: {}"))
  expect_identical(names_written(ex, "tflspec_v1"),
                   c("a.md: tflspec_v1/demog", "a.md: tflspec_v1/tflspec_listing",
                     "a.md: tflspec_v1/lab_tox_shift"))
  expect_length(old_template_keys(ex), 3L)
  expect_match(old_template_keys(ex)[1L], "a.md:2", fixed = TRUE)
  ok <- list(d.md = c("`template: {name: km, by: TRT01A}` then data: {x: 1}", "template: {name: x}"))
  expect_identical(old_template_keys(ok), character())
})
