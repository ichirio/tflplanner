# The template arguments' headings: "meaning (name)", in English and
# Japanese, for every argument the card shows; the doc in the (i)

test_that("the card's top group: a key argument stays up at its default, another default is folded", {
  prm <- list(population = list(name = "population", required = TRUE, tier = "required"),
              hierarchy = list(name = "hierarchy", required = FALSE, tier = "key",
                               default = c("AEBODSYS", "AEDECOD")),
              where = list(name = "where", required = FALSE, tier = "usual", default = "x"),
              sort = list(name = "sort", required = FALSE, tier = "other"),
              by = list(name = "by", required = FALSE, tier = "usual", default = "TRT01A"),
              old = list(name = "old", required = FALSE))
  g <- .tpl_card_groups(prm, list())
  expect_identical(g$up, c("population", "hierarchy"))
  expect_identical(g$low, c("where", "sort", "by", "old"))
  # the report's own value keeps its argument up, as before
  expect_identical(.tpl_card_groups(prm, list(by = "TRT01P"))$up, c("population", "hierarchy", "by"))
  # a tflspec with no "key" tier: nothing is key
  expect_false(.tpl_is_key(list(name = "x", tier = "usual")))
  expect_false(.tpl_is_key(list(name = "x")))
  expect_true(.tpl_is_key(prm$hierarchy))
  expect_identical(tr("Main", "ja"), "\u4e3b\u8981")
})

test_that("the series base templates' arguments have a heading and its Japanese", {
  s <- .strings()
  for (t in c("t_hierarchy", "l_records", "t_shift", "f_km", "t_event", "t_by_visit", "t_pk_conc",
              "t_listing_summary")) {
    d <- tryCatch(tflspec::tfl_arg_defs(template = paste0("tflspec_v1/", t)), error = function(e) NULL)
    if (!is.data.frame(d)) next
    doc <- if (is.null(d$description)) rep("", nrow(d)) else d$description
    short <- ifelse(doc %in% names(.tpl_doc_labels), .tpl_doc_labels[doc], .tpl_arg_labels[d$name])
    # (a heading the definition gives in both languages needs no row here)
    own <- !is.na(d$label_en) & !is.na(d$label_ja)
    expect_identical(d$name[is.na(short) & !own], character(), info = t)
    expect_identical(setdiff(short[!is.na(short) & !own], s[[1L]]), character(), info = t)
  }
  expect_false(identical(tr("Listing of records", "ja"), "Listing of records"))
  expect_identical(tr("Variables that divide the listing", "ja") == "Variables that divide the listing", FALSE)
})

test_that("every tflspec_v1 template's arguments, help tips and label have their Japanese", {
  skip_if_not("tfl_series_list" %in% getNamespaceExports("tflspec"))
  dir <- system.file("series", "tflspec_v1", "templates", package = "tflspec")
  skip_if_not(nzchar(dir), "this tflspec has no tflspec_v1 series")
  s <- .strings()
  has_ja <- s$en[!is.na(s$ja) & nzchar(s$ja)]
  for (t in paste0("tflspec_v1/", sub("[.]yml$", "", list.files(dir, "[.]yml$")))) {
    d <- tryCatch(tflspec::tfl_arg_defs(template = t), error = function(e) NULL)
    # (a style definition, style_table ...: no arguments, no card)
    if (!is.data.frame(d) || !nrow(d)) next
    doc <- if (is.null(d$description)) rep("", nrow(d)) else d$description
    short <- ifelse(doc %in% names(.tpl_doc_labels), .tpl_doc_labels[doc], .tpl_arg_labels[d$name])
    # (a heading or a help the definition gives in both languages needs no
    # row here)
    own <- !is.na(d$label_en) & !is.na(d$label_ja)
    expect_identical(d$name[is.na(short) & !own], character(), info = t)
    expect_identical(setdiff(short[!is.na(short) & !own], has_ja), character(), info = t)
    doc <- doc[is.na(d$help_ja)]
    expect_identical(setdiff(doc[!is.na(doc) & nzchar(doc)], has_ja), character(), info = t)
  }
  # (the Add dialog's line of each series template)
  lab <- .tpl_series_templates()$label
  expect_identical(setdiff(lab[nzchar(lab)], has_ja), character())
  # (analysis_ids: "each depth" is t_hierarchy's alone)
  head_of <- function(t) {
    x <- .tpl_params(paste0("tflspec_v1/", t))$analysis_ids
    if (x$doc %in% names(.tpl_doc_labels)) .tpl_doc_labels[[x$doc]] else .tpl_arg_labels[["analysis_ids"]]
  }
  expect_identical(head_of("t_summary"), "Analysis ID of each variable")
  expect_identical(head_of("t_hierarchy"), "Analysis ID of each depth")
  # (the series card's unsaved mark)
  expect_identical(tr("unsaved", "ja"), "未保存")
})

test_that("a template argument's own label heads its field, in the UI's language", {
  ja <- function(x) tr(x, "ja")
  prm <- list(name = "where", doc = "Which records.", label = list(en = "Records kept", ja = "\u6b8b\u3059\u884c"))
  expect_identical(.tpl_arg_heading(prm), "Records kept (where)")
  expect_identical(.tpl_arg_heading(prm, ja), "\u6b8b\u3059\u884c\uff08where\uff09")
  # none of its own: the app's
  expect_identical(.tpl_arg_heading(prm[c("name", "doc")]), "Subset (where)")
  # as tflspec's definition gives it
  d <- data.frame(name = "where", type = "r", label_en = "Records kept", label_ja = NA_character_)
  expect_identical(.def_label(d), list(en = "Records kept", ja = NA_character_))
})

test_that("the designer's template form heads its fields as the new report's dialog does (#861)", {
  ja <- function(x) tr(x, "ja")
  # (the series' figure templates: the definitions a field falls back to)
  figs <- .fig_tpl_series()
  expect_true(all(startsWith(figs, "tflspec_v1/")))
  expect_true("tflspec_v1/f_km" %in% figs)
  a <- .fig_tpl_args("forest_hr", "forest", figures = figs)
  head_of <- function(f, t = identity) .tpl_arg_heading(a[[f]], t)
  expect_identical(head_of("param"), "Parameter (param)")
  expect_identical(head_of("group"), "Group (group)")
  expect_identical(head_of("subgroups"), "Subgroup variables (subgroups)")
  expect_identical(head_of("param", ja), "\u30d1\u30e9\u30e1\u30fc\u30bf\uff08param\uff09")
  expect_identical(head_of("group", ja), "\u7fa4\uff08group\uff09")
  expect_identical(head_of("subgroups", ja), "\u90e8\u5206\u96c6\u56e3\uff08subgroups\uff09")
  expect_identical(head_of("time_unit"), "Time unit (time_unit)")
  # the rule: every field of every designer template has its meaning, in Japanese too
  s <- .strings()
  has_ja <- s$en[!is.na(s$ja) & nzchar(s$ja)]
  tp <- tflspec::tfl_fig_templates()
  for (i in seq_len(nrow(tp))) {
    a <- .fig_tpl_args(tp$template[i], tp$kind[i], figures = figs)
    for (f in names(a)) {
      h <- .tpl_arg_heading(a[[f]])
      end <- sprintf(" (%s)", a[[f]]$name)
      expect_true(endsWith(h, end), info = paste(tp$template[i], f))
      expect_true(substr(h, 1L, nchar(h) - nchar(end)) %in% has_ja, info = paste(tp$template[i], f))
    }
  }
  # (the form's old labels are gone, and their rows with them)
  expect_false(any(c("Reference arm", "Arm shown against the reference", "Duration (days)",
                     "Treatment group compared") %in% s$en))
})
