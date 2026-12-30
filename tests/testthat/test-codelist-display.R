# 2-3-3, 2-3-3-1: `colour`, `fill`, `shape` and `linetype` of a code list's
# value, in a report's file and in the study's defaults.yml.  No screen edits
# them: the app keeps them, whatever else is changed, and a figure's preview
# draws them.  Fictional data (SAMPLE-01).

skip_on_cran()

cld_keys <- c("colour", "fill", "shape", "linetype")
cld_id <- "F-14-2-3"
# a report's code list with the four keys, one value with none
cld_list <- c(
  "codelists:",
  "  REGION1:",
  "    - {value: ASIA, label: Asia, colour: '#7F7F7F', fill: grey80, shape: 17, linetype: dashed}",
  "    - {value: EUROPE, label: Europe, shape: circle open, linetype: '44'}",
  "    - {value: NORTH AMERICA, label: North America}")
# ... as the file's reader gives its rows
cld_rows <- list(
  list(value = "ASIA", label = "Asia", colour = "#7F7F7F", fill = "grey80", shape = 17L, linetype = "dashed"),
  list(value = "EUROPE", label = "Europe", shape = "circle open", linetype = "44"),
  list(value = "NORTH AMERICA", label = "North America"))

cld_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))
}
cld_open <- function(s) suppressMessages(open_study(s$meta$study_id))
cld_save <- function(s) suppressMessages(save_study(s))
cld_report <- function(s, id = cld_id) file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
cld_defaults <- function(s) file.path(s$path, "spec", "defaults.yml")
cld_file_list <- function(f, name = "REGION1") yaml::read_yaml(f)$codelists[[name]]
# the sample with the report's list in its file, by region; opened
cld_with_report <- function(env = parent.frame()) {
  s <- cld_sample(env)
  f <- cld_report(s)
  writeLines(c(sub("by: TRT01A", "by: REGION1", readLines(f), fixed = TRUE), cld_list), f)
  cld_open(s)
}
# the sample with keys on two of the study's lists
cld_with_study <- function(env = parent.frame()) {
  s <- cld_sample(env)
  f <- cld_defaults(s)
  x <- readLines(f)
  x <- sub("{value: M, label: Male}", "{value: M, label: Male, colour: '#1F77B4', shape: 2}", x, fixed = TRUE)
  x <- sub("{value: ASIAN, label: Asian}", "{value: ASIAN, label: Asian, fill: grey60, linetype: '44'}", x, fixed = TRUE)
  stopifnot(sum(grepl("shape: 2|fill: grey60", x)) == 2L)
  writeLines(x, f)
  cld_open(s)
}
cld_retitle <- function(s, id = cld_id) {
  d <- sheet_rows(s$planner, "tokens", id)
  d$value[d$name == "OUTPUT_TITLE"] <- "Another title"
  d$output_id <- NULL
  s$planner <- set_sheet_rows(s$planner, "tokens", id, d)
  s
}
# one cell of a grid the app drew, edited
cld_edit <- function(session, output, id, row, col, value) {
  w <- jsonlite::fromJSON(output[[id]], simplifyVector = FALSE)$x
  hdr <- unlist(w$colHeaders)
  data <- w$data
  old <- data[[row]][[match(col, hdr)]]
  data[[row]][[match(col, hdr)]] <- value
  v <- list(list(
    data = data,
    changes = list(event = "afterChange", changes = list(list(row - 1L, col, old, value))),
    params = list(planner_key = w$planner_key, rClass = "data.frame", rColHeaders = as.list(hdr),
                  rColClasses = w$rColClasses, rDataDim = list(length(data), length(hdr)))))
  names(v) <- id
  do.call(session$setInputs, v)
  hdr
}

test_that("2-3-3-1: a report's list keeps the four keys when something else of the report is changed and saved", {
  s <- cld_with_report()
  before <- readLines(cld_report(s))
  cld_save(s)
  expect_identical(readLines(cld_report(s)), before)
  s <- cld_retitle(cld_open(s))
  s <- cld_save(s)
  y <- yaml::read_yaml(cld_report(s))
  expect_identical(y$tokens$OUTPUT_TITLE, "Another title")
  expect_identical(y$codelists$REGION1, cld_rows)
  # the report opened again, copied and renamed: the same rows
  p <- rename_output(copy_output(cld_open(s)$planner, cld_id, "F-9-1"), "F-9-1", "F-9-2")
  s$planner <- p
  s <- cld_save(s)
  expect_identical(cld_file_list(cld_report(s, "F-9-2")), cld_rows)
})

test_that("2-3-3-1: set_codelist(), values added and a list copied to another report keep a value's keys", {
  s <- cld_with_report()
  p <- s$planner
  plain <- sheet_rows(p, "codelists", cld_id)[c("variable", "value", "label", "order")]
  q <- set_codelist(p, cld_id, plain)
  expect_identical(sheet_rows(q, "codelists", cld_id), sheet_rows(p, "codelists", cld_id))
  plain$label[1L] <- "Asia-Pacific"
  q <- .codelist_add_values(set_codelist(p, cld_id, plain), cld_id, "REGION1", "AFRICA")
  # (a report with a list of its own takes this one beside it)
  q <- import_codelist(q, cld_id, "T-14-1-1", "REGION1")
  s$planner <- q
  s <- cld_save(s)
  want <- cld_rows
  want[[1L]]$label <- "Asia-Pacific"
  want[[4L]] <- list(value = "AFRICA", label = "AFRICA")
  expect_identical(cld_file_list(cld_report(s)), want)
  expect_identical(cld_file_list(cld_report(s, "T-14-1-1")), want)
  # rows that say a key are what they say, a blank none; a file's too
  f <- file.path(withr_tempdir(), "cl.csv")
  writeLines(c("variable,value,label,colour", "REGION1,ASIA,Asia,", "REGION1,EUROPE,Europe,navy"), f)
  d <- sheet_rows(set_codelist(p, cld_id, read_codelist(f)), "codelists", cld_id)
  d <- d[match(c("ASIA", "EUROPE"), d$value), ]
  expect_identical(d$colour, c(NA, "navy"))
  expect_identical(d$linetype, c("dashed", "44"))
})

test_that("2-3-3-1: a label edited in either grid of the code lists keeps the keys; no grid shows them", {
  s <- cld_with_report()
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "ard", target = cld_id)
    session$setInputs(rep_cl_pick = "REGION1")
    hdr <- cld_edit(session, output, "rep_cl_hot", 1L, "label", "Asia one")
    expect_false(any(cld_keys %in% hdr))
    d <- sheet_rows(rv$p, "codelists", cld_id)
    expect_identical(d$label, c("Asia one", "Europe", "North America"))
    expect_identical(d$colour, c("#7F7F7F", NA, NA))
    session$setInputs(cl21_open = 1)
    session$setInputs(cl21_all = TRUE)
    hdr <- cld_edit(session, output, "cl21_hot", 2L, "label", "Europe two")
    expect_true("under" %in% hdr)
    expect_false(any(cld_keys %in% hdr))
    d <- sheet_rows(rv$p, "codelists", cld_id)
    expect_identical(d$label, c("Asia one", "Europe two", "North America"))
    expect_identical(d$shape, c("17", "circle open", NA))
    expect_identical(d$linetype, c("dashed", "44", NA))
  })
})

test_that("2-3-3: the study's lists keep the keys: a save, a label changed, another list taken away", {
  s <- cld_with_study()
  before <- readLines(cld_defaults(s))
  s <- cld_open(cld_save(cld_retitle(s)))
  expect_identical(readLines(cld_defaults(s)), before)
  male <- list(value = "M", label = "Male", colour = "#1F77B4", shape = 2L)
  asian <- list(value = "ASIAN", label = "Asian", fill = "grey60", linetype = "44")
  sex <- study_codelist(s$planner, "SEX")
  expect_identical(set_study_codelist(s$planner, "SEX", sex), s$planner)
  sex$label[sex$value == "F"] <- "Women"
  s$planner <- set_study_codelist(s$planner, "SEX", sex)
  expect_identical(cld_file_list(cld_defaults(s), "SEX")[[2L]], male)  # (not saved yet)
  s <- cld_open(cld_save(s))
  expect_identical(cld_file_list(cld_defaults(s), "SEX"),
                   list(list(value = "F", label = "Women"), male))
  expect_identical(cld_file_list(cld_defaults(s), "RACE")[[3L]], asian)
  s$planner <- reset_study_codelist(s$planner, "ETHNIC")
  s <- cld_open(cld_save(s))
  expect_null(cld_file_list(cld_defaults(s), "ETHNIC"))
  expect_identical(cld_file_list(cld_defaults(s), "SEX")[[2L]], male)
  expect_identical(cld_file_list(cld_defaults(s), "RACE")[[3L]], asian)
  # the block in another form is written anew: every list's keys with it
  x <- readLines(cld_defaults(s))
  at <- .study_block_range(x, "codelists")
  one <- paste("codelists: {SEX: [{value: F, label: Women}, {value: M, label: Male, colour: '#1F77B4', shape: 2}],",
               "RACE: [{value: ASIAN, label: Asian, fill: grey60, linetype: '44'}]}")
  writeLines(append(x[-at], one, after = at[1L] - 1L), cld_defaults(s))
  s <- cld_open(s)
  sex$label[sex$value == "F"] <- "Female"
  s$planner <- set_study_codelist(s$planner, "SEX", sex)
  s <- cld_save(s)
  expect_identical(cld_file_list(cld_defaults(s), "SEX")[[2L]], male)
  expect_identical(cld_file_list(cld_defaults(s), "RACE"), list(asian))
})

test_that("2-3-3: a series' list keeps the keys when it becomes a report's or the study's", {
  local_home()
  s <- new_study("CLD-1")
  f <- file.path(s$path, "spec", "series", "tflspec_v1", "series.yml")
  x <- readLines(f)
  k <- grep("value: M, *label: Male", x)
  expect_length(k, 1L)
  x[k] <- sub("label: Male", "label: Male, colour: '#1F77B4', shape: 2", x[k], fixed = TRUE)
  writeLines(x, f)
  s <- cld_open(s)
  std <- standard_codelists("SEX", study = s)
  expect_identical(std$colour[std$value == "M"], "#1F77B4")
  p <- set_codelist(add_output(s$planner, "T-1", type = "table"), "T-1", std)
  sex <- study_codelist(p, "SEX")
  sex$label[sex$value == "F"] <- "Women"
  s$planner <- set_study_codelist(p, "SEX", sex)
  s <- cld_save(s)
  male <- function(l) l[[which(vapply(l, `[[`, "", "value") == "M")]]
  want <- list(value = "M", label = "Male", colour = "#1F77B4", shape = 2L)
  expect_identical(male(cld_file_list(cld_report(s, "T-1"), "SEX")), want)
  expect_identical(male(cld_file_list(cld_defaults(s), "SEX")), want)
})

test_that("2-3-3-1: a figure's preview draws the group in the list's colour, the others in the palette's", {
  skip_if_not_installed("ggsurvfit")
  drawn <- NULL
  local_mocked_bindings(tfl_check_fig = function(plot, ...) drawn <<- plot, .package = "tflspec")
  colours <- function(s) {
    drawn <<- NULL
    r <- suppressWarnings(preview_figure(s, cld_id, max_px = 400))
    expect_null(r$error)
    g <- if (inherits(drawn, "patchwork")) drawn[[1L]] else drawn
    # (the lines as they are drawn, by group)
    d <- suppressWarnings(ggplot2::ggplot_build(g))$data
    d <- Filter(function(l) "group" %in% names(l) && length(unique(l$group)) == 3L && "colour" %in% names(l), d)[[1L]]
    unname(vapply(split(d$colour, d$group), function(v) unique(v), ""))
  }
  s <- cld_sample()
  f <- cld_report(s)
  writeLines(sub("by: TRT01A", "by: REGION1", readLines(f), fixed = TRUE), f)
  plain <- colours(cld_open(s))
  expect_length(unique(plain), 3L)
  # on the study's list
  x <- readLines(cld_defaults(s))
  own <- c("  REGION1:", "    - {value: ASIA, label: Asia}",
           "    - {value: EUROPE, label: Europe, colour: '#7F7F7F'}",
           "    - {value: NORTH AMERICA, label: North America}")
  writeLines(append(x, own, after = grep("^codelists:", x)), cld_defaults(s))
  s <- cld_open(s)
  expect_identical(colours(s), replace(plain, 2L, "#7F7F7F"))
  # ... after another list of the study is changed
  s$planner <- set_study_codelist(s$planner, "SEX", data.frame(value = c("F", "M"), label = c("Women", "Men")))
  expect_identical(colours(s), replace(plain, 2L, "#7F7F7F"))
  # on the report's list, which goes before the study's
  plain_rows <- data.frame(variable = "REGION1", value = c("ASIA", "EUROPE", "NORTH AMERICA"),
                           label = c("Asia", "Europe", "North America"), order = 1:3)
  s$planner <- set_codelist(s$planner, cld_id, cbind(plain_rows, colour = c("#112233", NA, NA)))
  expect_identical(colours(s), c("#112233", "#7F7F7F", plain[3L]))
})

test_that("2-3-3: a study with none of the keys has no column for them, and loses it with the last value", {
  s <- cld_sample()
  none <- function(p) {
    expect_false(any(cld_keys %in% names(p$sheets$codelists)))
    expect_false(any(cld_keys %in% names(.planner_sheets(p, s$meta)$study_codelists)))
  }
  none(s$planner)
  sheets <- s$planner$sheets$codelists
  p <- set_codelist(s$planner, "T-14-1-1", data.frame(variable = "SEX", value = "M", label = "Male", colour = "navy"))
  expect_identical(setdiff(names(p$sheets$codelists), names(sheets)), "colour")
  # (a report without the keys has no column for another's)
  expect_identical(names(sheet_rows(p, "codelists", "T-14-1-3")), names(sheets))
  p <- set_codelist(p, "T-14-1-1", data.frame(variable = "SEX", value = "M", label = "Male", colour = NA))
  none(p)
  p <- add_output(s$planner, "F-9-9", type = "figure")
  p <- set_codelist(p, "F-9-9", data.frame(variable = "SEX", value = "M", label = "Male", colour = "navy"))
  none(remove_output(p, "F-9-9"))
})

test_that("2-3-3-1: what the check says of a key it cannot read is said in Japanese", {
  s <- cld_with_report()
  f <- cld_report(s)
  x <- readLines(f)
  x <- sub("colour: '#7F7F7F', fill: grey80, shape: 17, linetype: dashed",
           "color: red, fill: grye80, shape: 99, linetype: dotty", x, fixed = TRUE)
  writeLines(x, f)
  sp <- tflspec::tfl_read_study_spec(s$path)
  r <- suppressWarnings(tflspec::tfl_check_findings(sp, output_id = cld_id, data = FALSE))
  r <- r[grepl("code list REGION1", r$message, fixed = TRUE), , drop = FALSE]
  expect_identical(nrow(r), 4L)
  ja <- .review_language(r, "ja")$message
  t <- function(x) tr(x, "ja")
  for (i in 1:4) {
    en <- sub("^.*?(code list REGION1)", "\\1", r$message[i], perl = TRUE)
    expect_match(ja[i], "\u30b3\u30fc\u30c9\u30ea\u30b9\u30c8 REGION1", fixed = TRUE)
    expect_match(ja[i], "ASIA", fixed = TRUE)
    expect_match(.error_view(en, t), "\u30b3\u30fc\u30c9\u30ea\u30b9\u30c8 REGION1", fixed = TRUE)
  }
})
