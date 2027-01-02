# 1-7-1-2 to 1-7-1-6: the Data tab's code lists: a list's rows typed, moved,
# added and deleted, what is refused and where it is said.  Fictional data
# (SAMPLE-01).

skip_on_cran()

same <- function(x) x
# the page's rows `x` (value, label, was) sent as its script sends them
scl_send <- function(session, output, x, do = "edit") {
  n <- as.integer(sub('.*data-drawn="([0-9]+)".*', "\\1", gsub("\n", " ", output$scl_rows$html)))
  session$setInputs(scl_do = list(do = do, seq = 1L, drawn = n, rows = lapply(seq_len(nrow(x)), function(i) as.list(x[i, ]))))
}
scl_page_rows <- function(p, name) {
  d <- study_codelist(p, name)[c("value", "label")]
  d$was <- d$value
  d
}

test_that("the table and a list's card say what study_codelists() says", {
  d <- data.frame(name = c("SEX", "RACE", "TRT01A", "CL.SEX"), variables = NA,
                  n = c(2L, 3L, 2L, 2L), from = c("series", "changed", "added", "define"),
                  used_by = c("T-1", "T-1 | T-2", NA, NA), own_list = NA, stringsAsFactors = FALSE)
  v <- .scl_table(d, same)
  expect_identical(v$From, c("As the series has it", "The series', changed in this study", "Added in this study", "define.xml"))
  expect_identical(v[["Reports that use it"]], c("1", "2", "0", "-"))
  # the reports a changed list reaches by the variable's name alone are said apart
  h <- as.character(.scl_used_ui(d[2L, ], "T-1", "T-9", same))
  expect_match(h, "Reports that use it: T-1<", fixed = TRUE)
  expect_match(h, "so these reports use it too: T-2<", fixed = TRUE)
  expect_match(h, "1 reports are not counted yet", fixed = TRUE)
  # a define's list is shown only
  r <- data.frame(value = "Y", label = "Yes", was = "Y", error = "")
  expect_false(grepl("data-scl", as.character(.scl_rows_ui(r, 1L, FALSE, same)), fixed = TRUE))
  expect_false(grepl("<input", as.character(.scl_rows_ui(r, 1L, FALSE, same)), fixed = TRUE))
  expect_match(as.character(.scl_rows_ui(r, 1L, FALSE, same)), ">Yes<", fixed = TRUE)
  h <- as.character(.scl_define_ui("SEX", same))
  expect_match(h, "shown only", fixed = TRUE)
  expect_match(h, "data-scl-go=\"SEX\"", fixed = TRUE)
  # (only a row refused is marked)
  expect_false(grepl("is-invalid", as.character(.scl_rows_ui(r, 1L, TRUE, same)), fixed = TRUE))
})

test_that("a list typed on the page is the study's; refused rows are kept, said, and are no edit", {
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    session$setInputs(nav = "study_data", data_nav = "codelists")
    expect_match(output$scl_head$html, "Click a list to see its values", fixed = TRUE)
    pick <- function(nm) session$setInputs(scl_list_rows_selected = match(nm, study_codelists(rv$p)$name))
    before <- rv$p
    for (nm in study_codelists(rv$p)$name) {
      pick(nm)
      expect_match(output$scl_rows$html, htmltools::htmlEscape(study_codelist(rv$p, nm)$value[1L]), fixed = TRUE, info = nm)
    }
    expect_identical(rv$p, before)
    pick("SEX")
    x <- scl_page_rows(rv$p, "SEX")
    was <- output$scl_rows$html
    y <- x[2:1, ]
    y$label <- c("Men", "Women")
    scl_send(session, output, y)
    expect_identical(study_codelist(rv$p, "SEX")$label, c("Men", "Women"))
    expect_identical(study_codelists(rv$p)$from[study_codelists(rv$p)$name == "SEX"], "changed")
    # (the rows are not drawn under the hand)
    expect_identical(output$scl_rows$html, was)
    expect_match(output$scl_head$html, "scl_reset", fixed = TRUE)
    # refused: a label with no value, a value twice, none at all
    held <- rv$p
    for (bad in list(rbind(y, data.frame(value = "", label = "Z", was = "")), rbind(y, data.frame(value = "M", label = "Z", was = "")), y[0L, ])) {
      scl_send(session, output, bad)
      expect_identical(rv$p, held)
    }
    # kept while another list is looked at, and said before the study is left
    scl_send(session, output, rbind(y, data.frame(value = "", label = "Typed here", was = "")))
    pick("RACE")
    expect_false(grepl("Typed here", output$scl_rows$html, fixed = TRUE))
    session$setInputs(data_nav = "datasets")
    session$setInputs(data_nav = "codelists")
    # ... and said at a save, which leaves it where it is
    said <- character()
    local_mocked_bindings(showNotification = function(ui, ...) said <<- c(said, paste(as.character(ui), collapse = "")), .package = "shiny")
    session$setInputs(save = 1L)
    session$flushReact()
    expect_match(paste(said, collapse = "\n"), "Row 3 of the code list SEX is not taken yet", fixed = TRUE)
    pick("SEX")
    expect_match(output$scl_rows$html, "Typed here", fixed = TRUE)
    expect_match(output$scl_rows$html, "is-invalid", fixed = TRUE)
    # a row left empty is no row
    scl_send(session, output, rbind(y, data.frame(value = "", label = "", was = "")))
    expect_identical(rv$p, held)
    # back to the series' list
    session$setInputs(scl_reset = 1L)
    expect_identical(study_codelist(rv$p, "SEX"), study_codelist(before, "SEX"))
    expect_match(output$scl_rows$html, htmltools::htmlEscape(x$label[1L]), fixed = TRUE)
  })
})

test_that("a new list is the study's once it has a variable and a value; the data's values come at the button", {
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    session$setInputs(nav = "study_data", data_nav = "codelists")
    session$setInputs(scl_new = 1L)
    expect_match(output$scl_head$html, "AESEV", fixed = TRUE)
    before <- rv$p
    scl_send(session, output, data.frame(value = "MILD", label = "Mild", was = ""))
    expect_identical(rv$p, before)
    session$setInputs(scl_var = "AESEV")
    expect_identical(study_codelist(rv$p, "AESEV")$label, "Mild")
    # the values the data has and the list has not go to its end, the label the value
    scl_send(session, output, scl_page_rows(rv$p, "AESEV"), do = "data")
    d <- study_codelist(rv$p, "AESEV")
    expect_identical(d$value[1L], "MILD")
    expect_identical(d$label[1L], "Mild")
    data <- .scl_data_values(rv$p, rv$study$path, "AESEV", function(ds) {
      names(read_data_head(.data_file(rv$study$path, .study_rows(rv$p, "datasets")$path[.study_rows(rv$p, "datasets")$dataset == ds]), 1L))
    })
    expect_gt(length(data), 1L)
    expect_setequal(d$value, union("MILD", data))
    expect_identical(d$label[-1L], d$value[-1L])
    # deleted
    session$setInputs(scl_reset = 1L)
    expect_false("AESEV" %in% study_codelists(rv$p)$name)
  })
})

test_that("a value a report picks stays, the rest of the change is taken", {
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  p <- s$planner
  p <- .scl_set_rows(p, "RACE", scl_page_rows(p, "RACE"))
  id <- "T-14-1-3"
  o <- p$spec$outputs[[id]]
  v <- study_codelist(p, "RACE")$value
  o$codelists <- list(RACE = list(list = "RACE", codes = v[2L]))
  p <- .spec_set_output(p, id, o)
  e <- tryCatch(set_study_codelist(p, "RACE", data.frame(value = v[-2L])), error = identity)
  expect_s3_class(e, "scl_in_use")
  expect_identical(e$codes, v[2L])
  expect_match(conditionMessage(e), id, fixed = TRUE)
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    rv$p <- p
    session$setInputs(nav = "study_data", data_nav = "codelists")
    session$setInputs(scl_list_rows_selected = match("RACE", study_codelists(rv$p)$name))
    x <- scl_page_rows(rv$p, "RACE")
    y <- x[-2L, ]
    y$label[1L] <- "Another"
    scl_send(session, output, y)
    expect_identical(study_codelist(rv$p, "RACE")$value, v)
    expect_identical(study_codelist(rv$p, "RACE")$label[1L], "Another")
    # (drawn again with the value back and why)
    expect_match(output$scl_rows$html, "stays in the list", fixed = TRUE)
    # the first value of a list: the others stay too; two at once
    for (k in list(1L, 1:2)) {
      p2 <- rv$p
      o$codelists <- list(RACE = list(list = "RACE", codes = v[k]))
      rv$p <- .spec_set_output(p2, id, o)
      session$flushReact()
      scl_send(session, output, scl_page_rows(rv$p, "RACE")[-k, ])
      expect_identical(study_codelist(rv$p, "RACE")$value, v)
      # (nothing of it changed, so nothing is written)
      expect_identical(rv$p$spec$study, p2$spec$study)
      expect_identical(lengths(regmatches(output$scl_rows$html, gregexpr("stays in the list", output$scl_rows$html, fixed = TRUE))), length(k))
    }
    o$codelists <- list(RACE = list(list = "RACE", codes = v[2L]))
    rv$p <- .spec_set_output(rv$p, id, o)
    session$flushReact()
    # ... written otherwise: refused in its row
    y <- scl_page_rows(rv$p, "RACE")
    y$value[2L] <- "OTHER NAME"
    scl_send(session, output, y)
    expect_identical(study_codelist(rv$p, "RACE")$value, v)
  })
})

test_that("a value written otherwise keeps its colour", {
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  p <- set_study_codelist(s$planner, "SEX", data.frame(value = c("F", "M"), label = c("F", "M"), colour = c("red", "blue")))
  x <- scl_page_rows(p, "SEX")
  x$value[1L] <- "FEMALE"
  p <- .scl_set_rows(p, "SEX", x[2:1, ])
  expect_identical(.study_codelist_shown(p$spec$study$codelists, "SEX")$colour, c("blue", "red"))
  # (the rows it has already: nothing is written)
  expect_identical(.scl_set_rows(p, "SEX", x[2:1, ]), p)
  # (the next edit sent before the page knew the first was taken)
  p <- .scl_set_rows(p, "SEX", x[2:1, ])
  expect_identical(.study_codelist_shown(p$spec$study$codelists, "SEX")$colour, c("blue", "red"))
})
