# The data step's cards over what the model holds: a listing's data rows live
# in its ARD (its `data:` is the map of the row it prints), and a `derive:`
# (or `levels:`) is ONE text of the model where its table draws a map.  Each
# case: open, change one field, save, open again; the SPEC written is read
# back, and the parts nobody touched are the same lines.
skip_if_quick()

AGEG <- 'AGEG = ifelse(AGE >= 70, "70 or more", "under 70")'

test_that("a listing on l_records: the data step's cards stay after an edit, a second and a third, and after opening again", {
  dd_study("DM1", dd_listing("  - {id: lst_sub, where: !r 'AESEV == \"SEVERE\"'}"))
  before <- dd_file("DM1", "L-1")
  dd_session("DM1", "L-1", function(session, output) {
    h <- dd_draw(session, output)
    cid <- dd_cid(h, "lst_sub")
    expect_false(is.null(cid))
    do.call(session$setInputs, stats::setNames(list("AESEV == \"MILD\""), paste0(cid, "__where")))
    h <- dd_redraw(session, output, "L-1")
    expect_false(is.null(dd_cid(h, "lst_sub")))
    dd_send(session, h, paste0(cid, "__derive"), list(c("DAYS", "as.numeric(AENDT - ASTDT) + 1")))
    h <- dd_redraw(session, output, "L-1")
    expect_identical(dd_rows(h, paste0(cid, "__derive")), list(c("DAYS", "as.numeric(AENDT - ASTDT) + 1")))
    do.call(session$setInputs, stats::setNames(list(c("USUBJID", "DAYS")), paste0(cid, "__keep")))
  })
  after <- dd_file("DM1", "L-1")
  expect_true(any(grepl("MILD", after, fixed = TRUE)))
  expect_true(any(grepl("DAYS = as.numeric(AENDT - ASTDT) + 1", after, fixed = TRUE)))
  expect_identical(dd_without(after, "data"), dd_without(before, "data"))
  m <- dd_model("DM1", "L-1")
  expect_identical(m$ard$analysis_data[[1L]]$id, "lst_sub")
  expect_identical(m$data$source, "dataset")
  # (opened again: the cards are there and a further change works)
  dd_session("DM1", "L-1", function(session, output) {
    h <- dd_draw(session, output)
    cid <- dd_cid(h, "lst_sub")
    expect_false(is.null(cid))
    expect_identical(dd_rows(h, paste0(cid, "__derive")), list(c("DAYS", "as.numeric(AENDT - ASTDT) + 1")))
    do.call(session$setInputs, stats::setNames(list("AESEV == \"MODERATE\""), paste0(cid, "__where")))
    expect_false(is.null(dd_cid(dd_redraw(session, output, "L-1"), "lst_sub")))
  })
  last <- dd_file("DM1", "L-1")
  expect_true(any(grepl("MODERATE", last, fixed = TRUE)))
  expect_true(any(grepl("DAYS = as.numeric(AENDT - ASTDT) + 1", last, fixed = TRUE)))
})

test_that("a listing with no data row of its own: the first row typed is kept, the report still opens", {
  dd_study("DM2", dd_out("L-1", "listing", c("template:", "  name: tflspec_v1/l_records", "  population: SAF",
                                              "  from: ADAE")))
  dd_session("DM2", "L-1", function(session, output) {
    cid <- dd_cid(dd_draw(session, output), "lst_sub")
    expect_false(is.null(cid))
    do.call(session$setInputs, stats::setNames(list("AESEV == \"SEVERE\""), paste0(cid, "__where")))
    expect_false(is.null(dd_cid(dd_redraw(session, output, "L-1"), "lst_sub")))
  })
  expect_true(any(grepl("SEVERE", dd_file("DM2", "L-1"), fixed = TRUE)))
  dd_session("DM2", "L-1", function(session, output) {
    expect_false(is.null(dd_cid(dd_draw(session, output), "lst_sub")))
  }, save = FALSE)
})

test_that("a saved derive: is drawn by name and value, not as one blank-name row", {
  dd_study("DM3", dd_table(c("  - {id: adsl_sub, derive: {AGEG: !r 'ifelse(AGE >= 70, \"70 or more\", \"under 70\")'}}")))
  dd_session("DM3", "T-1", function(session, output) {
    h <- dd_draw(session, output)
    expect_identical(dd_rows(h, "tpl_dc1__derive"),
                     list(c("AGEG", 'ifelse(AGE >= 70, "70 or more", "under 70")')))
  }, save = FALSE)
})

test_that("opened and saved with no change: the report's file is the same, byte for byte", {
  dd_study("DM4", dd_table(c("  - {id: adsl_sub, derive: {AGEG: !r 'ifelse(AGE >= 70, \"70 or more\", \"under 70\")'}}")))
  before <- dd_file("DM4", "T-1")
  dd_session("DM4", "T-1", function(session, output) dd_draw(session, output))
  expect_identical(dd_file("DM4", "T-1"), before)
  dd_study("DM4b", dd_listing("  - {id: lst_sub, where: !r 'AESEV == \"SEVERE\"', derive: {DAYS: !r 'as.numeric(AENDT - ASTDT) + 1'}}"))
  before <- dd_file("DM4b", "L-1")
  dd_session("DM4b", "L-1", function(session, output) dd_draw(session, output))
  expect_identical(dd_file("DM4b", "L-1"), before)
})

test_that("two derived columns, one changed: the other and every name are as they were", {
  o <- dd_table("  - {id: adsl_sub}")
  # (the model's one text: a name R takes only in backticks, and a Japanese one)
  o$ard$analysis_data[[1L]]$derive <- paste(AGEG, "`my col` = AGE * 2", "年齢群 = AGE > 65", sep = " | ")
  dd_study("DM5", o)
  before <- dd_file("DM5", "T-1")
  dd_session("DM5", "T-1", function(session, output) {
    h <- dd_draw(session, output)
    rows <- dd_rows(h, "tpl_dc1__derive")
    expect_identical(vapply(rows, `[`, "", 1L), c("AGEG", "my col", "年齢群"))
    rows[[2L]][2L] <- "AGE * 3"
    dd_send(session, h, "tpl_dc1__derive", rows)
  })
  after <- dd_file("DM5", "T-1")
  expect_identical(dd_without(after, "data"), dd_without(before, "data"))
  expect_identical(dd_model("DM5", "T-1")$ard$analysis_data[[1L]]$derive,
                   paste(AGEG, "`my col` = AGE * 3", "年齢群 = AGE > 65", sep = " | "))
})

test_that("a figure's data row: one field changed, the rest of the file is the same", {
  dd_study("DM6", dd_figure(c("  - {id: adsl_sub, where: !r 'AGE >= 65', derive: {AGEG: !r 'AGE >= 70'}}")))
  before <- dd_file("DM6", "F-1")
  dd_session("DM6", "F-1", function(session, output) {
    h <- dd_draw(session, output)
    expect_identical(dd_rows(h, "tpl_dc1__derive"), list(c("AGEG", "AGE >= 70")))
    session$setInputs(tpl_dc1__where = "AGE >= 60")
  })
  after <- dd_file("DM6", "F-1")
  expect_identical(sub("AGE >= 60", "AGE >= 65", after, fixed = TRUE), before)
})

test_that("levels: is drawn by variable and values; one text that is no list of values is shown whole and never changed", {
  dd_study("DM7", dd_table(c("  - id: adsl_sub", "    levels: {SEX: [M, F]}")))
  before <- dd_file("DM7", "T-1")
  dd_session("DM7", "T-1", function(session, output) {
    h <- dd_draw(session, output)
    expect_identical(dd_rows(h, "tpl_dc1__levels"), list(c("SEX", "M\nF")))
  })
  expect_identical(dd_file("DM7", "T-1"), before)
})

test_that("a text that does not read as R is shown whole and an open and save leaves it", {
  o <- dd_table(c("  - {id: adsl_sub}"))
  o$ard$analysis_data[[1L]]$derive <- "AGEG = ifelse(AGE >= 70, "
  dd_study("DM8", o)
  before <- dd_file("DM8", "T-1")
  dd_session("DM8", "T-1", function(session, output) {
    h <- dd_draw(session, output)
    expect_identical(dd_rows(h, "tpl_dc1__derive"), list(c("", "AGEG = ifelse(AGE >= 70, ")))
  })
  expect_identical(dd_file("DM8", "T-1"), before)
})

test_that("a derive text is split by R's reader: names, calls with commas, strings with =, | in a condition, odd names", {
  one <- function(x) .dcard_shown("derive", x)
  s <- one('A = 1 | B = ifelse(X > 1 | Y == "a=b", "p, q", c(1, 2)) | `x y` = f(a = 1, b = 2)')
  expect_identical(names(s), c("A", "B", "x y"))
  expect_identical(as.character(unlist(s)), c("1", 'ifelse(X > 1 | Y == "a=b", "p, q", c(1, 2))', "f(a = 1, b = 2)"))
  expect_s3_class(s[[1L]], "tfl_r")
  j <- one("年齢群 = ifelse(AGE >= 65, \"高齢\", \"非高齢\")")
  expect_identical(names(j), "年齢群")
  expect_identical(as.character(unlist(j)), "ifelse(AGE >= 65, \"高齢\", \"非高齢\")")
  # (what is not read as R, a name twice, a piece with no name: as it is)
  # (one entry with no name, its text as R source: drawn without quotes)
  for (bad in c("A = (", "A = 1 | A = 2", "1 + 2", "A = 1 | B")) {
    expect_identical(names(one(bad)), "")
    expect_identical(as.character(unclass(one(bad)[[1L]])), bad)
  }
  expect_identical(one(""), "")
  # (and back: the names quoted when R needs it, in the order)
  expect_identical(.dcard_text_of("derive", s),
                   'A = 1 | B = ifelse(X > 1 | Y == "a=b", "p, q", c(1, 2)) | `x y` = f(a = 1, b = 2)')
  # (a key that is no map is as it is)
  expect_identical(.dcard_shown("where", "A = 1"), "A = 1")
})

test_that("then: and arrange: have no field of their own: a row keeps them as written when another field is changed", {
  rows <- c("  - id: adsl_sub", "    where: !r 'AGE >= 65'", "    then: !r 'dplyr::filter(SEX == \"F\")'",
            "    arrange: [AGE, USUBJID]")
  for (k in list(list("DM9", dd_table, "T-1"), list("DM10", dd_figure, "F-1"))) {
    dd_study(k[[1L]], k[[2L]](rows))
    before <- dd_file(k[[1L]], k[[3L]])
    dd_session(k[[1L]], k[[3L]], function(session, output) {
      dd_draw(session, output)
      session$setInputs(tpl_dc1__where = "AGE >= 60")
    })
    after <- dd_file(k[[1L]], k[[3L]])
    expect_identical(sub("AGE >= 60", "AGE >= 65", after, fixed = TRUE), before)
    expect_true(any(grepl("dplyr::filter(SEX == \"F\")", after, fixed = TRUE)))
    expect_true(any(grepl("arrange", after, fixed = TRUE)))
    # (opened again and changed once more)
    dd_session(k[[1L]], k[[3L]], function(session, output) {
      dd_draw(session, output)
      session$setInputs(tpl_dc1__where = "AGE >= 65")
    })
    expect_identical(dd_file(k[[1L]], k[[3L]]), before)
  }
  dd_study("DM11", dd_listing(c("  - id: lst_sub", "    where: !r 'AESEV == \"SEVERE\"'",
                               "    then: !r 'dplyr::filter(AESER == \"Y\")'", "    arrange: [AESEQ]")))
  before <- dd_file("DM11", "L-1")
  dd_session("DM11", "L-1", function(session, output) {
    cid <- dd_cid(dd_draw(session, output), "lst_sub")
    do.call(session$setInputs, stats::setNames(list("AESEV == \"MILD\""), paste0(cid, "__where")))
  })
  after <- dd_file("DM11", "L-1")
  expect_identical(sub("MILD", "SEVERE", after, fixed = TRUE), before)
  expect_true(any(grepl("dplyr::filter(AESER == \"Y\")", after, fixed = TRUE)))
})

test_that("join: is drawn whole as R; a change is written as that text, nothing changed writes nothing", {
  o <- dd_table("  - {id: adsl_sub}")
  o$ard$analysis_data <- list(list(id = "adae_x", from = "ADAE"),
                              list(id = "adsl_sub", join = "join(adae_x, AESEV, by = USUBJID)"))
  dd_study("DM12", o)
  before <- dd_file("DM12", "T-1")
  dd_session("DM12", "T-1", function(session, output) {
    h <- dd_draw(session, output)
    cid <- dd_cid(h, "adsl_sub")
    expect_identical(dd_rows(h, paste0(cid, "__join")), list(c("", "join(adae_x, AESEV, by = USUBJID)")))
  })
  expect_identical(dd_file("DM12", "T-1"), before)
  dd_session("DM12", "T-1", function(session, output) {
    h <- dd_draw(session, output)
    cid <- dd_cid(h, "adsl_sub")
    dd_send(session, h, paste0(cid, "__join"), list(c("", "join(adae_x, AESER, by = USUBJID)")))
  })
  rows <- dd_model("DM12", "T-1")$ard$analysis_data
  expect_identical(rows[[2L]]$join, "join(adae_x, AESER, by = USUBJID)")
  expect_identical(rows[[1L]]$id, "adae_x")
  dd_session("DM12", "T-1", function(session, output) {
    h <- dd_draw(session, output)
    expect_identical(dd_rows(h, paste0(dd_cid(h, "adsl_sub"), "__join")), list(c("", "join(adae_x, AESER, by = USUBJID)")))
  }, save = FALSE)
})
