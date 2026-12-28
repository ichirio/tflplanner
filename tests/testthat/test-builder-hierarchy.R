# The builder with a hierarchy table (SOC / PT): read and written back, it
# changes nothing; its order (plan_sort()) is the one thing of its own it
# writes; a summary table's rows are never written into it

hier_meta <- function(arms = c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")) {
  list(keys = list(TRT01A = arms, AEBODSYS = "CARDIAC DISORDERS", AEDECOD = "SINUS BRADYCARDIA"),
       by = "TRT01A", hierarchy = c("AEBODSYS", "AEDECOD"),
       variables = data.frame(variable = character(), kind = character(), levels = character(),
                              n_levels = integer(), stats = character(), label = character()),
       stats = c("n", "N", "p"))
}
test_that("an order by any statistic of the ARD, or a key of the user's", {
  # a row's largest / smallest in any column, another statistic
  s <- .hier_sort(c("-max(n)", "min(p)"), "Total")
  expect_identical(s, ".overall | -max(n)@group1[Total] | group1 | .depth | min(p)[Total] | label")
  back <- .hier_sort_read(s, 2L)
  expect_identical(as.vector(back), c("-max(n)", "min(p)"))
  expect_identical(attr(back, "col"), "Total")
  # a comparison's statistic: its own row, no column of the arms
  s <- .hier_sort(c("-estimate", "-max(n)"), "Total", nocol = "estimate")
  expect_identical(s, ".overall | -estimate@group1 | group1 | .depth | -max(n)[Total] | label")
  back <- .hier_sort_read(s, 2L, nocol = "estimate")
  expect_identical(as.vector(back), c("-estimate", "-max(n)"))
  expect_identical(attr(back, "col"), "Total")
  # a key of the user's: written as it is, and read back as it is
  s <- .hier_sort(c("=-n[Drug X]", "freq"))
  expect_identical(s, ".overall | -n[Drug X] | group1 | .depth | -n | label")
  expect_identical(as.vector(.hier_sort_read(s, 2L)), c("=-n[Drug X]", "freq"))
  expect_identical(as.vector(.hier_sort_read(".overall | -n | group1 | label", 2L)),
                   c("=-n", "alpha"))
  for (s in c(".overall | -max(n)@group1[Placebo] | group1 | .depth | -p[Placebo] | label",
              ".overall | -n@group1 | group1 | .depth | -estimate[A - B] | label",
              ".overall | sum(n)@group1 | group1 | .depth | -n@group1 | label")) {
    expect_identical(.hier_sort(.hier_sort_read(s, 2L, "estimate"),
                                attr(.hier_sort_read(s, 2L, "estimate"), "col"),
                                nocol = "estimate"), s, info = s)
  }
  # the card's choices: by name, then each statistic (n, p first; N not)
  ch <- .sort_key_choices(c("N", "estimate", "p", "n"))
  expect_identical(unname(ch)[1:6], c("alpha", "freq", "n", "-max(n)", "min(n)", "-p"))
  expect_false(any(grepl("(N)", ch, fixed = TRUE)))
  expect_true(all(c("-estimate", "min(estimate)") %in% ch))
  expect_identical(unname(.sort_key_choices("n", hier = FALSE)), "alpha")
})

test_that("levels(<key>): plan_levels' values first, written and read back (#447)", {
  # before the level's own key, after .overall (the any-event row first)
  s <- .hier_sort(structure(c("freq", "freq"), first = c(TRUE, FALSE)))
  expect_identical(s, ".overall | levels(group1) | -n@group1 | group1 | .depth | -n | label")
  back <- .hier_sort_read(s, 2L)
  expect_identical(as.vector(back), c("freq", "freq"))
  expect_identical(attr(back, "first"), c(TRUE, FALSE))
  expect_identical(.hier_sort(back), s)
  # by name, the innermost level, a column that counts
  s2 <- .hier_sort(c("alpha", "freq"), "Total", first = c(TRUE, TRUE))
  expect_identical(s2, ".overall | levels(group1) | group1 | .depth | levels(label) | -n[Total] | label")
  b2 <- .hier_sort_read(s2, 2L)
  expect_identical(as.vector(b2), c("alpha", "freq"))
  expect_identical(attr(b2, "first"), c(TRUE, TRUE))
  expect_identical(attr(b2, "col"), "Total")
  # none checked: no attribute, the key as before
  expect_null(attr(.hier_sort_read(.hier_sort(c("alpha", "freq")), 2L), "first"))
})

test_that("one order a level: written and read back, three terms too", {
  # one order a level: written and read back, three terms too
  expect_identical(.hier_sort(c("alpha", "alpha", "freq")),
                   ".overall | group1 | .depth | group2 | .depth | -n | label")
  for (lv in list(c("alpha", "freq"), c("alpha", "alpha"), c("freq", "freq"),
                  c("alpha", "alpha", "freq"), c("freq", "alpha", "freq"))) {
    for (col in c(NA, "Total", "Placebo")) {
      back <- .hier_sort_read(.hier_sort(lv, col), length(lv))
      expect_identical(as.vector(back), lv)
      if ("freq" %in% lv) expect_identical(attr(back, "col"), col)
    }
  }
  # an outer level by its own count (-n@group1), counted in one column
  expect_identical(.hier_sort(c("freq", "freq"), "Total"),
                   ".overall | -n@group1[Total] | group1 | .depth | -n[Total] | label")
  # two levels counted in two columns: not the card's
  expect_identical(.hier_sort_read(".overall | -n@group1[Total] | group1 | .depth | -n | label", 2L), "own")
  # what the card does not write is the sheets' own
  for (own in c("group1 | -n", ".overall | group1 | label | x", NA)) {
    expect_identical(.hier_sort_read(own, 2L), "own", info = own)
  }
})

# ---- the sample's SOC / PT table (the finished sample study) as the setup ----

sample_hier <- function(env = parent.frame()) {
  local_home(env)
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  p <- s$planner
  id <- "14.3.1.2"
  # a copy of the sample's SOC / PT table as a report that adds processing:
  # the page and style templates, the data and analyses and the table's own
  # items as the template gave them (a template's table is the template's to
  # change)
  o <- .spec_output(p, id)
  r <- .tpl_resolved(p, id)
  o$template <- list(name = c("tflspec_v1/page_standard", "tflspec_v1/style_table"))
  o$ard <- r$ard
  o$data <- r$data
  o$content <- Filter(function(it) it$fn %in% c("normalize_ard", "table_plan", "plan_cells", "plan_total",
                                                "plan_empty", "plan_sort"), r$content)
  p <- .spec_set_output(p, id, o)
  list(s = s, p = p, id = id)
}
sample_meta <- function(arms = c("Placebo", "Drug A 10 mg", "Drug A 20 mg")) {
  hier_meta(arms)
}

test_that("a hierarchy table reads its terms and its order", {
  skip_on_cran()
  h <- sample_hier()
  st <- builder_read(h$p, h$id, sample_meta())
  expect_identical(st$hierarchy, c("AEBODSYS", "AEDECOD"))
  expect_identical(st$row_keys, c("AEBODSYS", "AEDECOD"))
  expect_identical(st$key, "TRT01A")
  expect_identical(nrow(st$variables), 0L)
  expect_false(is.null(st$sort))
  # a summary table has no order of its own
  expect_null(builder_read(new_planner(), "X", NULL)$sort)
})

test_that("written back unchanged nothing changes; the order is what it writes", {
  skip_on_cran()
  h <- sample_hier()
  m <- sample_meta()
  st <- builder_read(h$p, h$id, m)
  expect_identical(builder_write(h$p, h$id, st, was = st), h$p)
  alpha <- st
  alpha$sort <- structure(c("alpha", "alpha"), col = NA_character_)
  q <- builder_write(h$p, h$id, alpha, was = st)
  ps <- .builder_args(builder_items(q, h$id, m), "plan_sort")
  expect_identical(as.character(unlist(ps$keys)), c(".overall", "group1", ".depth", "label"))
  expect_identical(as.vector(builder_read(q, h$id, m)$sort), c("alpha", "alpha"))
  # no other card of the report is written
  fns <- function(p) vapply(.spec_output(p, h$id)$content, function(it) it$fn, "")
  expect_setequal(setdiff(fns(q), fns(h$p)), character())
  expect_identical(.builder_args(builder_items(q, h$id, m), "table_plan"),
                   .builder_args(builder_items(h$p, h$id, m), "table_plan"))
  # and back
  r <- builder_write(q, h$id, st, was = alpha)
  expect_identical(as.vector(builder_read(r, h$id, m)$sort), as.vector(st$sort))
  # the levels(<key>) box: checked, the key
  st2 <- st
  attr(st2$sort, "first") <- c(TRUE, FALSE)
  q2 <- builder_write(h$p, h$id, st2, was = st)
  back <- builder_read(q2, h$id, m)$sort
  expect_identical(attr(back, "first"), c(TRUE, FALSE))
})

test_that("a hierarchy's header N is its BIGN's, not the hierarchy's denominator", {
  skip_on_cran()
  h <- sample_hier()
  expect_true(.has_group_n(h$p, h$id, "TRT01A"))
})

test_that("the rows are the table's: the ARD's keys by default, a group outermost, a page each", {
  skip_on_cran()
  h <- sample_hier()
  m <- sample_meta()
  m$keys$SEX <- c("F", "M")
  st <- builder_read(h$p, h$id, m)
  expect_identical(st$row_keys, c("AEBODSYS", "AEDECOD"))
  expect_setequal(st$row_choices, c("AEBODSYS", "AEDECOD", "SEX"))
  expect_false(st$row_pages)
  # a group (an ARD's stratum) outermost: the rows and a new order
  sx <- st
  sx$row_keys <- c("SEX", "AEBODSYS", "AEDECOD")
  q <- builder_write(h$p, h$id, sx, was = st)
  tp <- .builder_args(builder_items(q, h$id, m), "table_plan")
  expect_identical(names(tp$rows), c("group1", "group2"))
  expect_identical(as.character(unlist(tp$rows)), c("SEX", "AEBODSYS"))
  expect_identical(builder_read(q, h$id, m)$row_keys, c("SEX", "AEBODSYS", "AEDECOD"))
  # a page each
  pg <- builder_read(q, h$id, m)
  pg2 <- pg
  pg2$row_pages <- TRUE
  r <- builder_write(q, h$id, pg2, was = pg)
  expect_true(builder_read(r, h$id, m)$row_pages)
  # the rows read back: constants and .label are not keys
  expect_identical(.row_keys_read('PARAM = PARAM | group1 = "Worst"', "label = .label"), "PARAM")
  expect_identical(.row_keys_read(NA, "label = AEDECOD"), "AEDECOD")
})

test_that("an ARD read without its hierarchy takes the analysis's: the levels, not variables", {
  skip_on_cran()
  h <- sample_hier()
  expect_identical(.analysis_hierarchy(h$p, h$id), c("AEBODSYS", "AEDECOD"))
  stale <- sample_meta()
  stale$keys$AEDECOD <- NULL
  stale$by <- c("TRT01A", "AEBODSYS")
  stale$hierarchy <- character()
  stale$variables <- data.frame(variable = "AEDECOD", kind = "categorical",
                                levels = "SINUS BRADYCARDIA | NAUSEA", n_levels = 2L,
                                stats = "n | N | p", label = NA_character_)
  m <- .meta_with_hierarchy(stale, h$p, h$id)
  expect_identical(m$hierarchy, c("AEBODSYS", "AEDECOD"))
  expect_identical(m$by, "TRT01A")
  expect_identical(nrow(m$variables), 0L)
  expect_identical(.meta_with_hierarchy(sample_meta(), h$p, h$id), sample_meta())
})

# ---- the builder's page on the sample's SOC / PT table (testServer) ----

# the sample study saved with its SOC / PT table as sample_hier() makes it, the
# ARD's meta (arms, SOC, PT) kept as a read of the data leaves it; `edit`
# changes the report's object before it is saved
hier_server_study <- function(edit = NULL, meta = sample_meta()) {
  h <- sample_hier(parent.frame())
  if (!is.null(edit)) h$p <- edit(h$p, h$id)
  s <- h$s
  s$planner <- h$p
  s <- suppressMessages(save_study(s))
  f <- .meta_file(s, h$id)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  saveRDS(meta, f)
  list(path = s$path, id = h$id)
}
hier_keys <- function(p, id) as.character(unlist(.builder_args(builder_items(p, id), "plan_sort")$keys))

test_that("the builder opens on a hierarchy table, and writes its order into plan_sort()", {
  skip_on_cran()
  hs <- hier_server_study()
  shiny::testServer(server_for(hs$path), {
    rv <- session$userData$rv
    session$setInputs(target = hs$id, nav = "make", step = "content", content_nav = "content",
                      table_nav = "builder")
    expect_no_match(output$builder_note$html %||% "", "summary tables for now", fixed = TRUE)
    h <- output$builder_form$html
    expect_match(h, "Row layers", fixed = TRUE)
    expect_match(h, "(rows)", fixed = TRUE)
    # one order a term; an outer term's count waits for rtfreporter
    expect_match(h, "Most frequent first (ties by name)", fixed = TRUE)
    expect_match(h, "Counted in", fixed = TRUE)
    expect_no_match(h, "Rows: variables in order", fixed = TRUE)
    # the header N is the report's BIGN: no warning about the subjects per group
    expect_no_match(h, "reads its N from BIGN", fixed = TRUE)
    bf <- session$userData$bform
    b <- function(x) paste0("b", bf$n, "_", x)
    v <- list()
    v[[b("key")]] <- "TRT01A"
    v[[b("value")]] <- "stat"
    v[[b("cat")]] <- bf$st$cat_format
    v[[b("sort1")]] <- "alpha"
    v[[b("sort2")]] <- "freq"
    do.call(session$setInputs, v)
    session$elapse(1000)
    before <- rv$p
    v[[b("sort2")]] <- "alpha"
    do.call(session$setInputs, v)
    session$elapse(1000)
    expect_identical(hier_keys(rv$p, hs$id), c(".overall", "group1", ".depth", "label"))
    # the variables' cards are not touched
    for (fn in c("plan_levels", "plan_labels")) {
      expect_identical(.builder_args(builder_items(rv$p, hs$id), fn),
                       .builder_args(builder_items(before, hs$id), fn))
    }
    # SOC by its own count too, counted in Placebo's column
    v[[b("sort1")]] <- "freq"
    v[[b("sort2")]] <- "freq"
    v[[b("sort_col")]] <- "Placebo"
    do.call(session$setInputs, v)
    session$elapse(1000)
    expect_identical(hier_keys(rv$p, hs$id),
                     c(".overall", "-n@group1[Placebo]", "group1", ".depth", "-n[Placebo]", "label"))
    # the values plan_levels() names first (#447)
    expect_match(output$builder_form$html, "(levels(group1))", fixed = TRUE)
    v[[b("sort_first1")]] <- TRUE
    do.call(session$setInputs, v)
    session$elapse(1000)
    expect_identical(hier_keys(rv$p, hs$id),
                     c(".overall", "levels(group1)", "-n@group1[Placebo]", "group1", ".depth",
                       "-n[Placebo]", "label"))
  })
})

test_that("an order the card does not write is kept, and the card's order is one click away", {
  skip_on_cran()
  own <- function(p, id) {
    ps <- .builder_args(builder_items(p, id), "plan_sort") %||% list()
    ps$keys <- c("group1", "-n")
    .spec_set_items(p, id, list(list(fn = "plan_sort", args = ps)))
  }
  hs <- hier_server_study(own)
  shiny::testServer(server_for(hs$path), {
    rv <- session$userData$rv
    session$setInputs(target = hs$id, nav = "make", step = "content", content_nav = "content",
                      table_nav = "builder")
    expect_identical(hier_keys(rv$p, hs$id), c("group1", "-n"))
    expect_match(output$builder_form$html, "Order: as the sheets say", fixed = TRUE)
    session$setInputs(b_sort_reset = 1)
    expect_identical(hier_keys(rv$p, hs$id), c(".overall", "group1", ".depth", "-n", "label"))
  })
})

test_that("the hierarchy's levels are fixed chips, the last the label; normalize_ard() has the overall row", {
  skip_on_cran()
  hs <- hier_server_study()
  shiny::testServer(server_for(hs$path), {
    rv <- session$userData$rv
    session$setInputs(target = hs$id, nav = "make", step = "content", content_nav = "content",
                      table_nav = "builder")
    h <- output$builder_form$html
    bf <- session$userData$bform
    lay <- paste0("b", bf$n, "_layers")
    # no x on a level, and the page refuses to remove one
    expect_match(h, sprintf('#%s ~ .selectize-control .item[data-value="AEBODSYS"] .remove', lay),
                 fixed = TRUE)
    expect_match(h, "onDelete", fixed = TRUE)
    expect_match(h, '[\\"AEBODSYS\\",\\"AEDECOD\\"]', fixed = TRUE)
    # AEDECOD is the hierarchy's last level, the rows' text; not a variable
    expect_match(h, "AEDECOD (label)", fixed = TRUE)
    expect_no_match(h, "Analysis variables (variable)", fixed = TRUE)
    expect_match(h, "are the ARD analysis", fixed = TRUE)
    # normalize_ard(): first, its hierarchy read only, its overall row
    expect_match(h, 'data-fn="normalize_ard"', fixed = TRUE)
    expect_lt(regexpr('data-fn="normalize_ard"', h), regexpr('data-fn="table_plan"', h))
    expect_match(h, "(overall)", fixed = TRUE)
    expect_match(h, paste0('id="b', bf$n, '_card_normalize_ard__overall"'), fixed = TRUE)
    # its overall row is written into the report's normalize_ard()
    v <- list()
    v[[paste0("b", bf$n, "_key")]] <- "TRT01A"
    v[[paste0("b", bf$n, "_card_normalize_ard__overall")]] <- "Any adverse event"
    do.call(session$setInputs, v)
    session$elapse(1000)
    expect_identical(.builder_args(builder_items(rv$p, hs$id), "normalize_ard")$overall,
                     "Any adverse event")
  })
})

test_that("opening the builder on an ARD just read writes nothing: the study stays saved", {
  skip_on_cran()
  stale <- sample_meta()
  stale$keys$AEDECOD <- NULL
  stale$by <- c("TRT01A", "AEBODSYS")
  stale$hierarchy <- character()
  stale$variables <- data.frame(variable = "AEDECOD", kind = "categorical",
                                levels = "SINUS BRADYCARDIA", n_levels = 1L,
                                stats = "n | N | p", label = NA_character_)
  hs <- hier_server_study(meta = stale)
  shiny::testServer(server_for(hs$path), {
    rv <- session$userData$rv
    session$setInputs(target = hs$id, nav = "make", step = "content", content_nav = "content",
                      table_nav = "builder")
    bf <- session$userData$bform
    b <- function(x) paste0("b", bf$n, "_", x)
    # the form's inputs as the page sends them when drawn
    st <- bf$st
    v <- list()
    v[[b("key")]] <- st$key
    v[[b("layers")]] <- st$row_keys
    v[[b("value")]] <- st$value
    v[[b("cat")]] <- st$cat_format
    v[[b("pct")]] <- st$pct_decimals
    v[[b("overall")]] <- st$overall_label %||% ""
    for (i in seq_along(st$row_keys)) v[[b(paste0("sort", i))]] <- st$sort[i]
    v[[b("sort_col")]] <- ""
    do.call(session$setInputs, v)
    session$elapse(1000)
    expect_identical(bf$st$hierarchy, c("AEBODSYS", "AEDECOD"))
    expect_false(session$userData$dirty())
  })
})
