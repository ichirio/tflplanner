# The template arguments' headings: "meaning (name)", in English and
# Japanese, for every argument the card shows; the doc in the (i)

test_that("every argument a template card shows has a heading and its Japanese", {
  tp <- tflspec::tfl_templates()$name
  shown <- unique(unlist(lapply(tp, function(n) names(.tpl_shown(.tpl_params(n))))))
  # (data_label: ae_pt_freq and param_change of a tflspec before the data rows
  # lost their label; no heading is kept for it)
  expect_identical(setdiff(shown, c(names(.tpl_arg_labels), "data_label")), character())
  s <- .strings()
  expect_identical(setdiff(c(unname(.tpl_arg_labels), unname(.tpl_doc_labels)), s[[1L]]), character())
  docs <- unique(unlist(lapply(tp, function(n) vapply(.tpl_shown(.tpl_params(n)),
                                                      function(x) x$doc %||% "", ""))))
  expect_identical(setdiff(docs[nzchar(docs)], s[[1L]]), character())
})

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
  # (the templates tflspec marks: key when it knows the tier)
  skip_if_not("key" %in% tflspec::tfl_tpl_args("ae_max_grade")$tier)
  expect_true(.tpl_is_key(.tpl_params("ae_pt_freq")$term))
  expect_true(.tpl_is_key(.tpl_params("ae_max_grade")$grade))
  expect_false(.tpl_is_key(.tpl_params("hierarchical")$hierarchy))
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
  figs <- .fig_tpl_registered()
  skip_if_not(all(c("forest_hr", "km") %in% figs), "this tflspec has no forest_hr or km template")
  # forest_hr: tflspec's own arguments, the dialog's one copy of the meaning
  a <- .fig_tpl_args("forest_hr", "forest", figures = figs)
  expect_identical(a$subgroups, .tpl_params("forest_hr")$subgroups)
  head_of <- function(f, t = identity) .tpl_arg_heading(a[[f]], t)
  expect_identical(head_of("param"), "Parameter (param)")
  expect_identical(head_of("group"), "Group (group)")
  expect_identical(head_of("subgroups"), "Subgroup variables (subgroups)")
  expect_identical(head_of("ref"), "Reference treatment group (ref)")
  expect_identical(head_of("comparison"), "Group compared with reference (comparison)")
  expect_identical(head_of("param", ja), "パラメータ（param）")
  expect_identical(head_of("group", ja), "群（group）")
  expect_identical(head_of("subgroups", ja), "\u90e8\u5206\u96c6\u56e3\uff08subgroups\uff09")
  expect_identical(head_of("ref", ja), "基準群（ref）")
  expect_identical(head_of("comparison", ja), "基準群に対して示す群（comparison）")
  # a Kaplan-Meier figure (km_simple: the km template's): its group is `by`
  a <- .fig_tpl_args("km_simple", "km", figures = figs)
  expect_identical(a$group, .tpl_params("km")$by)
  expect_identical(head_of("group"), "Variable that splits the curves (by)")
  expect_identical(head_of("group", ja), "曲線を分ける変数（by）")
  expect_identical(head_of("time_unit"), "Time unit (time_unit)")
  expect_identical(head_of("time_unit", ja), "時間の単位（time_unit）")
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
