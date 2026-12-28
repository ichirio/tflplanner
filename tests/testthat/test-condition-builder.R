# The condition built from rows (R/condition_builder.R)

test_that("a condition is read into rows and written back the same", {
  same <- c('SAFFL == "Y"',
            'SAFFL == "Y" & PARAMCD %in% c("ALT", "AST")',
            '!(SAFFL %in% "Y")',
            'AGE >= 65 & !is.na(TRTSDT)',
            '(SEX == "F" & AGE < 50) | RACE == "ASIAN"',
            'ADT > as.Date("2024-01-01")',
            'AGE > -1',
            '`MY VAR` == "a"',
            'A %in% c(1, 2)',
            'is.na(DTHDT)')
  for (e in same) expect_identical(.cond_write(.cond_parse(e)), e, info = e)
  # written another way: its own words
  for (e in c("SAFFL!='Y'", 'SAFFL  ==  "Y"&AGE>=65', 'PARAMCD %in% "ALT"', 'SAFFL != "Y"')) {
    expect_identical(.cond_write(.cond_parse(e)), e, info = e)
  }
  expect_identical(.cond_parse('SAFFL != "Y"')$op, "!=")
  # not equal made here keeps the blanks: !(x %in% ...)
  expect_identical(.cond_write(.cond_row(1, "SAFFL", "!=", "Y")), '!(SAFFL %in% "Y")')
  # what the rows cannot hold
  for (e in c('!(A == 1 & B == 2)', 'grepl("x", AETERM)', 'A == B', 'A & (B | C)',
              'A == 1 & (B == 2 | C == 3)', 'A %in% c("a", 1)', 'x <- 1')) {
    expect_null(.cond_parse(e), info = e)
  }
  # none
  expect_identical(nrow(.cond_parse(NA)), 0L)
  expect_identical(nrow(.cond_parse("  ")), 0L)
  expect_true(is.na(.cond_write(.cond_empty())))
  # a row without values is left out
  r <- rbind(.cond_row(1, "SEX", "==", "F"), .cond_row(1, "RACE", "==", character()))
  expect_identical(.cond_write(r), 'SEX == "F"')
})

test_that("a column's values to choose from, with their counts", {
  ch <- .cond_choices(c("F", "M", "F", NA, ""))
  expect_identical(unname(ch), c("F", "M"))
  expect_identical(names(ch), c("F (2)", "M (1)"))
  expect_null(.cond_choices(c(1, 2)))
  expect_null(.cond_choices(as.Date("2024-01-01")))
  expect_length(.cond_choices(as.character(1:500), max = 200L), 200L)
  expect_identical(.cond_type(1), "num")
  expect_identical(.cond_type(Sys.Date()), "date")
  expect_identical(.cond_type("a"), "chr")
})

test_that("the rows build the condition; the definition's is read back", {
  d <- data.frame(SAFFL = c("Y", "Y", "N"), PARAMCD = c("ALT", "AST", "ALT"),
                  AGE = c(30, 70, 50), stringsAsFactors = FALSE)
  attr(d$SAFFL, "label") <- "Safety Population Flag"
  val <- shiny::reactiveVal('SAFFL == "Y"')
  shiny::testServer(condition_builder_server, args = list(
    data = shiny::reactive(d), value = val), {
    session$flushReact()
    h <- output$body$html
    expect_match(h, "Safety Population Flag", fixed = TRUE)
    expect_match(h, "Y (2)", fixed = TRUE)
    # the variables in their groups, the population flags first
    expect_lt(regexpr("Population flags", h, fixed = TRUE)[[1L]],
              regexpr("Parameter", h, fixed = TRUE)[[1L]])
    # read back: nothing changed, the same condition
    expect_identical(session$returned()$expr, 'SAFFL == "Y"')
    # a value chosen
    session$setInputs(var_1 = "SAFFL", op_1 = "==", val_1 = c("Y", "N"))
    expect_identical(session$returned()$expr, 'SAFFL %in% c("Y", "N")')
    # another row
    session$setInputs(add = 1)
    session$setInputs(var_2 = "AGE", op_2 = ">=", val_2 = "65")
    expect_identical(session$returned()$expr, 'SAFFL %in% c("Y", "N") & AGE >= 65')
    # an "or" group
    session$setInputs(add_or = 1)
    session$setInputs(var_3 = "PARAMCD", op_3 = "!=", val_3 = "ALT")
    expect_identical(session$returned()$expr,
                     '(SAFFL %in% c("Y", "N") & AGE >= 65) | !(PARAMCD %in% "ALT")')
    # a row removed
    session$setInputs(del = 3)
    expect_identical(session$returned()$expr, 'SAFFL %in% c("Y", "N") & AGE >= 65')
    # written as R, and back
    session$setInputs(to_raw = 1)
    expect_match(output$body$html, "textarea", fixed = TRUE)
    session$setInputs(raw = 'grepl("A", PARAMCD)')
    expect_identical(session$returned()$expr, 'grepl("A", PARAMCD)')
    expect_true(session$returned()$ok)
    session$setInputs(raw = 'PARAMCD ==')
    expect_false(session$returned()$ok)
  })
})

test_that("a condition the rows cannot hold stays as R; none is none", {
  val <- shiny::reactiveVal('grepl("x", AETERM)')
  shiny::testServer(condition_builder_server, args = list(
    data = shiny::reactive(NULL), value = val), {
    session$flushReact()
    expect_match(output$body$html, "textarea", fixed = TRUE)
    expect_match(output$body$html, "grepl", fixed = TRUE)
    # another definition's condition: read again
    val(NA_character_)
    session$flushReact()
    expect_match(output$body$html, "No condition", fixed = TRUE)
    expect_true(is.na(session$returned()$expr))
    # no data: the variable and values typed in
    session$setInputs(add = 1)
    session$setInputs(var_1 = "SEX", op_1 = "==", val_1 = "F, M")
    expect_identical(session$returned()$expr, 'SEX %in% c("F", "M")')
  })
})

test_that("the condition changes only when it changes", {
  d <- data.frame(SEX = c("F", "M"))
  val <- shiny::reactiveVal('SEX == "F"')
  n <- 0L
  shiny::testServer(function(input, output, session) {
    r <- condition_builder_server("c", data = shiny::reactive(d), value = val)
    shiny::observe({
      r()
      n <<- n + 1L
    })
  }, {
    session$flushReact()
    first <- n
    # the same value set again: nothing
    session$setInputs(`c-var_1` = "SEX", `c-op_1` = "==", `c-val_1` = "F")
    expect_identical(n, first)
    session$setInputs(`c-val_1` = c("F", "M"))
    expect_identical(n, first + 1L)
  })
})

test_that("the variables are offered in ADaM's groups, the population flags first", {
  vars <- c("USUBJID", "AGE", "TRT01A", "ITTFL", "SAFFL", "DTHFL", "PARAMCD",
            "AVISIT", "ANL01FL", "PARAM", "TRTA", "ONTRTFL")
  g <- .cond_var_groups(vars, c(SAFFL = "Safety Population Flag"))
  expect_identical(names(g), c("Population flags", "Analysis flags", "Treatment",
                               "Parameter", "Timing", "Other"))
  # the populations' own order (SAFFL before ITTFL), with the label
  expect_identical(unname(g[["Population flags"]]), c("SAFFL", "ITTFL"))
  expect_identical(names(g[["Population flags"]])[1L], "SAFFL \u2014 Safety Population Flag")
  expect_setequal(unname(g[["Analysis flags"]]), c("DTHFL", "ANL01FL", "ONTRTFL"))
  expect_setequal(unname(g[["Treatment"]]), c("TRT01A", "TRTA"))
  expect_setequal(unname(g[["Parameter"]]), c("PARAMCD", "PARAM"))
  expect_identical(unname(g[["Timing"]]), "AVISIT")
  expect_setequal(unname(g[["Other"]]), c("USUBJID", "AGE"))
  # one row a subject (ADSL): a flag not a population's is among the others
  g2 <- .cond_var_groups(c("SAFFL", "DTHFL", "AGE"), subject_level = TRUE)
  expect_identical(names(g2), c("Population flags", "Other"))
  expect_identical(unname(g2$Other), c("DTHFL", "AGE"))
  # only the groups the data has
  expect_identical(names(.cond_var_groups(c("AGE", "SEX"))), "Other")
})

test_that("a flag's blank is a value: offered with its count, written NA and \"\"", {
  ch <- .cond_choices(c("Y", "Y", "N", NA, ""))
  expect_identical(unname(ch), c("Y", "N", "(blank)"))
  expect_identical(names(ch), c("Y (2)", "N (1)", "(blank) (2)"))
  # not for other columns
  expect_false("(blank)" %in% .cond_choices(c("F", "M", NA)))
  r <- .cond_row(1, "SAFFL", "==", c("N", "(blank)"))
  expect_identical(.cond_write(r), 'SAFFL %in% c("N", NA, "")')
  expect_identical(.cond_write(.cond_row(1, "SAFFL", "!=", "(blank)")),
                   '!(SAFFL %in% c(NA, ""))')
  back <- .cond_parse('SAFFL %in% c("N", NA, "")')
  expect_identical(back$values[[1L]], c("N", "(blank)"))
  expect_identical(.cond_write(back), 'SAFFL %in% c("N", NA, "")')
  # both forms of a blank read as the same row; a row made here has one form (x %in% c("Y", NA, "")), which runs on a date-time too
  again <- .cond_parse('SAFFL == "N" | is.na(SAFFL) | SAFFL == ""')
  expect_identical(again$values[[1L]], c("N", "(blank)"))
  expect_identical(nrow(again), 1L)
  both <- .cond_parse('(is.na(X) | X == "") & Y == "1"')
  expect_identical(both$op, c("==", "=="))
  both$values[[2L]] <- "2"
  expect_identical(.cond_write(both), '(is.na(X) | X == "") & Y == "2"')
  both <- .cond_parse('(X == "a" & Y == "1") | (is.na(Z) | Z == "")')
  both$values[[3L]] <- c("b", "(blank)")
  expect_identical(.cond_write(both), '(X == "a" & Y == "1") | Z %in% c("b", NA, "")')
  # a blank and one more value written in the other way round is not "is one of" with a blank
  expect_identical(nrow(.cond_parse('X == "a" | is.na(X)')), 2L)
  expect_identical(.cond_parse('SAFFL == ""')$values[[1L]], "(blank)")
  # a blank only with = or not equal
  expect_null(.cond_parse('AGE > NA'))
})

test_that("a flag chosen starts as = Y; another variable starts empty", {
  d <- data.frame(SAFFL = c("Y", "Y", "N"), ANL01FL = c("Y", NA, "Y"),
                  AGE = c(30, 70, 50), SEX = c("F", "M", "F"),
                  stringsAsFactors = FALSE)
  shiny::testServer(condition_builder_server, args = list(
    data = shiny::reactive(d), value = shiny::reactiveVal(NA_character_)), {
    session$flushReact()
    session$setInputs(add = 1)
    session$setInputs(var_1 = "SAFFL")
    rows <- st$rows
    expect_identical(rows$op, "==")
    expect_identical(rows$values[[1L]], "Y")
    expect_match(output$body$html, '<option value="Y" selected>', fixed = TRUE)
    # the browser sends the field as drawn: the condition
    session$setInputs(val_1 = "Y")
    expect_identical(session$returned()$expr, 'SAFFL == "Y"')
    # changed from there: N and the blank
    session$setInputs(var_1 = "ANL01FL")
    expect_identical(st$rows$values[[1L]], "Y")
    session$setInputs(val_1 = c("Y", "(blank)"))
    expect_identical(session$returned()$expr, 'ANL01FL %in% c("Y", NA, "")')
    # another variable: no value yet
    session$setInputs(add = 1)
    session$setInputs(var_2 = "SEX")
    expect_identical(st$rows$values[[2L]], character())
  })
})

test_that("the population flags of a data, for a form of analysis sets", {
  expect_identical(.cond_population_flags(c("AGE", "ITTFL", "PKFL", "SAFFL", "ANL01FL",
                                            "DTHFL")),
                   c("SAFFL", "ITTFL", "PKFL"))
  expect_identical(.cond_population_flags(character()), character())
})

test_that("each variable's kind, for a form outside the component", {
  k <- .cond_var_kind(c("SAFFL", "DTHFL", "TRT01A", "PARAMCD", "AVISIT", "AGE"))
  expect_identical(unname(k), c("population", "analysis", "treatment", "parameter",
                                "timing", "other"))
  expect_identical(names(k), c("SAFFL", "DTHFL", "TRT01A", "PARAMCD", "AVISIT", "AGE"))
  # one row a subject, read from the data: DTHFL is one of the others
  adsl <- data.frame(USUBJID = c("a", "b"), SAFFL = "Y", DTHFL = c("Y", NA))
  expect_identical(unname(.cond_var_kind(names(adsl), adsl)), c("other", "population", "other"))
})

test_that("rows that fit a map are a map: one group, is / is one of / blank, a row a variable", {
  r <- function(x) .cond_parse(x)
  expect_identical(.cond_map(r('AESER == "Y"')), list(AESER = "Y"))
  expect_identical(.cond_map(r('AESEV %in% c("MODERATE", "SEVERE") & TRTEMFL == "Y"')),
                   list(AESEV = c("MODERATE", "SEVERE"), TRTEMFL = "Y"))
  expect_identical(.cond_map(r("AVISITN %in% c(1, 2)")), list(AVISITN = 1:2))
  expect_identical(.cond_map(r('AESER == "Y" | is.na(AESER) | AESER == ""')), list(AESER = list("Y", NULL)))
  expect_identical(.cond_map(r("is.na(AESER)")), list(AESER = NULL))
  expect_identical(.cond_map(r('SITEID == "007"')), list(SITEID = "007"))
  # R: a range, not equal, an "or" of groups, a variable twice, a date, nothing
  expect_null(.cond_map(r("AGE >= 65")))
  expect_null(.cond_map(r('AESER != "Y"')))
  expect_null(.cond_map(r('AESER == "Y" | TRTEMFL == "Y"')))
  expect_null(.cond_map(r('AESEV == "A" & AESEV != "B"')))
  expect_null(.cond_map(r('AESTDT == as.Date("2024-01-02")')))
  expect_null(.cond_map(r('!is.na(AESER)')))
  expect_null(.cond_map(.cond_empty()))
  # tflspec reads R into the same maps
  for (x in c('AESER == "Y"', 'AESEV %in% c("A", "B") & TRTEMFL == "Y"', 'AVISITN %in% c(1, 2)',
              'AESER == "Y" | is.na(AESER) | AESER == ""', 'SITEID == "007"')) {
    expect_identical(.cond_map(.cond_parse(x)), tflspec::.where_to_map(x), info = x)
  }
})

test_that("two conditions' R that the field reads as the same rows are the same (no false change)", {
  expect_true(.cond_same('SAFFL %in% c("N", NA, "")', 'SAFFL == "N" | is.na(SAFFL) | SAFFL == ""'))
  expect_true(.cond_same(NA_character_, NA_character_))
  expect_false(.cond_same(NA_character_, 'AESER == "Y"'))
  expect_false(.cond_same('AESER == "Y"', 'AESER == "N"'))
})

# A form drawn again shows what its fields say now, not what they were drawn
# with: the browser would say the old value, and the condition would go back.
test_that("a value typed stays when the data is read again, the same or another", {
  d <- data.frame(SAFFL = c("Y", "Y", "N"), AGE = c(30, 70, 50), stringsAsFactors = FALSE)
  other <- transform(d, WEIGHT = 1)
  now <- shiny::reactiveVal(d)
  read <- shiny::reactiveVal(0L)
  shiny::testServer(condition_builder_server, args = list(
    data = shiny::reactive({
      read()
      now()
    }), value = shiny::reactiveVal("AGE >= 60")), {
    session$flushReact()
    n <- st$ver
    session$setInputs(var_1 = "AGE", op_1 = ">=", val_1 = "65")
    # read again, the same: nothing is drawn
    read(1L)
    session$flushReact()
    expect_identical(st$ver, n)
    expect_identical(session$returned()$expr, "AGE >= 65")
    # another data: drawn, with the value typed
    now(other)
    session$flushReact()
    expect_match(output$body$html, "WEIGHT", fixed = TRUE)
    expect_match(output$body$html, 'id="proxy1-val_1" type="text"[^>]* value="65"')
    expect_identical(session$returned()$expr, "AGE >= 65")
  })
})

test_that("another operator leaves the value's field; is blank takes it away", {
  d <- data.frame(SEX = c("F", "M"), AGE = c(30, 70), stringsAsFactors = FALSE)
  shiny::testServer(condition_builder_server, args = list(
    data = shiny::reactive(d), value = shiny::reactiveVal("AGE >= 60")), {
    session$flushReact()
    session$setInputs(var_1 = "AGE", op_1 = ">=", val_1 = "60")
    n <- st$ver
    session$setInputs(op_1 = "<")
    expect_identical(session$returned()$expr, "AGE < 60")
    expect_identical(st$ver, n)
    session$setInputs(op_1 = "is.na")
    expect_identical(session$returned()$expr, "is.na(AGE)")
    expect_false(grepl("val_1", output$body$html, fixed = TRUE))
  })
})

test_that("the form drawn again after its own change keeps its rows; another report's is read", {
  d <- data.frame(SEX = c("F", "M"), AGE = c(30, 70), stringsAsFactors = FALSE)
  val <- shiny::reactiveVal(NA_character_)
  key <- shiny::reactiveVal(0L)
  shiny::testServer(condition_builder_server, args = list(
    data = shiny::reactive(d), value = val, key = key, keep = function() TRUE), {
    session$flushReact()
    session$setInputs(add = 1)
    session$setInputs(var_1 = "AGE")
    session$setInputs(op_1 = ">=", val_1 = "65")
    # written, and the card drawn anew: the same row, its value the one typed
    loads <- attr(session$returned, "loads")
    n <- loads()
    val("AGE >= 65")
    key(1L)
    session$flushReact()
    expect_identical(loads(), n)
    expect_identical(st$rows$id, 1L)
    expect_match(output$body$html, 'id="proxy1-val_1" type="text"[^>]* value="65"')
    # a row not finished is not another report's: read anew
    session$setInputs(add = 1)
    key(2L)
    session$flushReact()
    expect_identical(nrow(st$rows), 1L)
    val('SEX == "F"')
    key(3L)
    session$flushReact()
    expect_identical(st$rows$var, "SEX")
    expect_gt(loads(), n)
    expect_identical(session$returned()$expr, 'SEX == "F"')
  })
})

test_that("a condition read from the file stays when its form is opened, and another value picked from the list stays", {
  d <- data.frame(AESEV = c("MILD", "MODERATE", "SEVERE"), ASTDY = c(1, 5, 9), stringsAsFactors = FALSE)
  other <- transform(d, AESER = "N")
  now <- shiny::reactiveVal(d)
  read <- shiny::reactiveVal(0L)
  shiny::testServer(condition_builder_server, args = list(
    data = shiny::reactive({
      read()
      now()
    }), value = shiny::reactiveVal('ASTDY >= 5 & AESEV == "SEVERE"')), {
    session$flushReact()
    expect_identical(session$returned()$expr, 'ASTDY >= 5 & AESEV == "SEVERE"')
    session$setInputs(var_1 = "ASTDY", op_1 = ">=", val_1 = "5", var_2 = "AESEV", op_2 = "==", val_2 = "SEVERE")
    n <- st$ver
    # the study's data asked for again (another field of the form changed)
    read(1L)
    session$flushReact()
    expect_identical(st$ver, n)
    expect_identical(session$returned()$expr, 'ASTDY >= 5 & AESEV == "SEVERE"')
    session$setInputs(val_2 = "MODERATE")
    read(2L)
    session$flushReact()
    expect_identical(st$ver, n)
    expect_identical(session$returned()$expr, 'ASTDY >= 5 & AESEV == "MODERATE"')
    # drawn for another data: the value picked, not the one first drawn
    now(other)
    session$flushReact()
    expect_match(output$body$html, "AESER", fixed = TRUE)
    expect_match(output$body$html, '<option value="MODERATE" selected>', fixed = TRUE)
    expect_no_match(output$body$html, '<option value="SEVERE" selected>', fixed = TRUE)
  })
})

test_that("fields taken off the page and shown again: what the page last drew is no edit, the condition stays", {
  d <- data.frame(SEX = c("F", "M"), AGE = c(30, 70), stringsAsFactors = FALSE)
  hidden <- shiny::reactiveVal(FALSE)
  local_mocked_bindings(.out_hidden = function(session, id) hidden())
  val <- shiny::reactiveVal(NA_character_)
  key <- shiny::reactiveVal(0L)
  shiny::testServer(condition_builder_server, args = list(data = shiny::reactive(d), value = val, key = key), {
    session$flushReact()
    session$setInputs(add = 1)
    session$setInputs(var_1 = "AGE", op_1 = "==", val_1 = "")
    session$setInputs(op_1 = ">=", val_1 = "65")
    expect_identical(session$returned()$expr, "AGE >= 65")
    # closed, and opened again: the page says its last drawing's values first
    hidden(TRUE)
    session$flushReact()
    val("AGE >= 65")
    key(1L)
    session$flushReact()
    hidden(FALSE)
    session$setInputs(op_1 = "==", val_1 = "")
    expect_identical(session$returned()$expr, "AGE >= 65")
    id <- st$rows$id
    expect_false(id == 1L)
    expect_match(output$body$html, sprintf('id="proxy1-val_%d" type="text"[^>]* value="65"', id))
    v <- list("50")
    names(v) <- paste0("val_", id)
    do.call(session$setInputs, v)
    expect_identical(session$returned()$expr, "AGE >= 50")
  })
})

test_that("the same condition opened again without a word that it was closed: fields of new ids", {
  d <- data.frame(SEX = c("F", "M"), AGE = c(30, 70), stringsAsFactors = FALSE)
  val <- shiny::reactiveVal("AGE >= 65")
  key <- shiny::reactiveVal(0L)
  shiny::testServer(condition_builder_server, args = list(data = shiny::reactive(d), value = val, key = key), {
    session$flushReact()
    id <- st$rows$id
    key(1L)
    session$flushReact()
    expect_false(st$rows$id == id)
    old <- list("==", "")
    names(old) <- paste0(c("op_", "val_"), id)
    do.call(session$setInputs, old)
    expect_identical(session$returned()$expr, "AGE >= 65")
  })
})

test_that("a condition's rows keep its records: a missing value and an empty text apart", {
  d <- expand.grid(X = c("Y", "N", "Z", NA, ""), Z = c("a", "b", NA), N = c(1, 2, NA), stringsAsFactors = FALSE)
  kept <- function(e, v = d) which(eval(parse(text = e)[[1L]], v) %in% TRUE)
  forms <- c('X != "Y"', 'X != "Y" & Z == "a"', 'N != 1', 'X == ""', 'X != ""', 'X != NA', '!(X %in% "")',
             'X %in% c("Y", NA)', '!(X %in% c("Y", NA))', 'is.na(X) | X == ""', '!is.na(X) & X != "Y"',
             'X %in% "Y"', '!X %in% "Y"', '(X != "Y" | is.na(X))', "X!='Y'", 'Z == "a" | X == "" | is.na(X)',
             'X %in% c("Y", "") | N > 1')
  for (e in forms) {
    r <- .cond_parse(e)
    expect_false(is.null(r), info = e)
    # looked at, and a row with no value yet beside it: word for word
    expect_identical(.cond_write(r), e, info = e)
    expect_identical(.cond_write(rbind(r, .cond_row(1L, "", "=="))), e, info = e)
    # another row added to its last group, and read again
    more <- .cond_write(rbind(r, .cond_row(max(r$group), "N", "<", "2", "num")))
    split <- .cond_parse(more)
    expect_identical(nrow(split), nrow(r) + 1L, info = e)
    last <- r[r$group == max(r$group), , drop = FALSE]
    rest <- r[r$group != max(r$group), , drop = FALSE]
    want <- intersect(kept(.cond_write(last)), kept("N < 2"))
    if (nrow(rest)) want <- union(want, kept(.cond_write(rest)))
    expect_setequal(kept(more), want)
    # the added row taken out again
    expect_setequal(kept(.cond_write(split[-nrow(split), , drop = FALSE])), kept(e))
  }
  # its own value changed: what it does with NA and "" stays
  blanks <- d$X %in% c(NA, "")
  for (e in c('X != "Y"', 'X %in% c("Y", NA)', '!(X %in% c("Y", NA))', '!X %in% "Y"', 'X %in% "Y"', 'X == "Y"',
              'X == "Y" | is.na(X) | X == ""', 'X %in% c("Y", "")', '!(X %in% c("Y", NA, ""))')) {
    r <- .cond_parse(e)
    for (new in list("N", c("N", "Z"))) {
      r$values[[1L]] <- c(new, if ("(blank)" %in% r$read[[1L]]$values) "(blank)")
      now <- .cond_write(r)
      expect_identical(intersect(kept(now), which(blanks)), intersect(kept(e), which(blanks)), info = paste(e, now))
      hit <- !blanks & (d$X %in% new) == (r$op == "==")
      expect_identical(setdiff(kept(now), which(blanks)), which(hit), info = paste(e, now))
    }
  }
  r <- .cond_parse('X != "Y"')
  r$values[[1L]] <- "Z"
  expect_identical(.cond_write(r), 'X != "Z"')
  # another operator, or another variable: the standard form
  r <- .cond_parse('X == "Y"')
  r$op <- "!="
  expect_identical(.cond_write(r), '!(X %in% "Y")')
  # a value with a comma, given back by a field typed with commas
  r <- .cond_parse('X != "A, B"')
  r$values[[1L]] <- c("A", "B")
  expect_identical(.cond_write(r), 'X != "A, B"')
})

test_that("a condition as R and back in rows is the condition as it was written", {
  for (e in c('SAFFL != "Y" & AGE >= 65', "!(SAFFL %in% c('Y', NA))", 'SAFFL == ""')) {
    val <- shiny::reactiveVal(e)
    shiny::testServer(condition_builder_server, args = list(data = shiny::reactive(NULL), value = val), {
      session$flushReact()
      expect_identical(session$returned()$expr, e)
      session$setInputs(to_raw = 1)
      expect_identical(session$returned()$expr, e)
      session$setInputs(raw = e)
      session$setInputs(to_rows = 1)
      expect_identical(session$returned()$expr, e)
    })
  }
})
