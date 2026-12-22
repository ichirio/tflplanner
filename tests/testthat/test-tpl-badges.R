# The template card's origin badges: a row a argument says where its value
# comes from (its layer); the card shows one badge per field.

test_that("the badge is a small pill with the kind's class and text", {
  tr_en <- function(x) tr(x, "en")
  tr_ja <- function(x) tr(x, "ja")
  h <- function(b, f = tr_en, k = "table") as.character(.tpl_badge_tag(b, f, k))
  expect_match(h(list(kind = "own")), "rp-tpl-badge-own")
  expect_match(h(list(kind = "own")), "This table")
  expect_match(h(list(kind = "own"), k = "listing"), "This report")
  expect_match(h(list(kind = "study", key = "settings.style")), "Study standard (settings.style)", fixed = TRUE)
  expect_match(h(list(kind = "study", key = "x.y")), "rp-tpl-badge-study")
  expect_match(h(list(kind = "report")), "rp-tpl-badge-study")
  expect_match(h(list(kind = "report")), "This report's analysis set", fixed = TRUE)
  expect_match(h(list(kind = "fallback")), "rp-tpl-badge-fallback")
  expect_match(h(list(kind = "fallback", key = "plan_blanks.max_rows")),
               "Default when the study standard (plan_blanks.max_rows) is undefined", fixed = TRUE)
  expect_match(h(list(kind = "fallback", key = "a.b"), tr_ja), "\u8A66\u9A13\u6A19\u6E96\uFF08a.b\uFF09\u672A\u5B9A\u7FA9\u306E\u6642\u306E\u30C7\u30D5\u30A9\u30EB\u30C8\u5024")
  expect_match(h(list(kind = "fallback"), tr_en), "Default when the study standard is undefined", fixed = TRUE)
  expect_match(h(list(kind = "default")), "rp-tpl-badge-default")
  expect_match(h(list(kind = "default")), "Template default")
  expect_match(h(list(kind = "default"), tr_ja), "\u30c6\u30f3\u30d7\u30ec\u30fc\u30c8\u306e\u30c7\u30d5\u30a9\u30eb\u30c8\u5024")
  expect_match(h(list(kind = "report"), tr_ja), "\u3053\u306e\u5e33\u7968\u306e\u89e3\u6790\u5bfe\u8c61\u96c6\u56e3")
})

test_that("no rows: no badge (the card keeps its old text)", {
  expect_null(.tpl_badge_of("by", list(), NULL))
})

test_that("no fading of a field at a default; only the empty placeholder is light", {
  expect_false(grepl("rp-tpl-default", .tpl_css, fixed = TRUE))
  css1 <- gsub("[[:space:]]+", " ", .tpl_css)  # the rule may be on one line or several
  expect_true(grepl(".selectize-input .item[data-value=''] { color: #8a8f98; }", css1, fixed = TRUE))
})

test_that("a study reference with no value: kind none, no badge, a (none) placeholder and the key in the (i)", {
  tr_en <- function(x) tr(x, "en")
  tr_ja <- function(x) tr(x, "ja")
  rows <- data.frame(param = c("a", "b", "c", "d"),
                     layer = c("default", "default", "template", "variant:x"),
                     study_key = c("plan_style.border_header", NA, NA, NA),
                     stringsAsFactors = FALSE)
  b <- .tpl_badge_of("a", list(), rows)
  expect_identical(b$kind, "none")
  expect_identical(b$key, "plan_style.border_header")
  expect_null(.tpl_badge_tag(b, tr_en))
  expect_identical(.tpl_none_key("a", list(), rows), "plan_style.border_header")
  # a default with no study key, a template's and a variant's: the template's own
  expect_identical(.tpl_badge_of("b", list(), rows)$kind, "default")
  expect_identical(.tpl_badge_of("c", list(), rows)$kind, "default")
  expect_identical(.tpl_badge_of("d", list(), rows)$kind, "default")
  expect_null(.tpl_none_key("b", list(), rows))
  # given in the report: its own
  expect_identical(.tpl_badge_of("a", list(a = 1), rows)$kind, "own")
  expect_null(.tpl_none_key("a", list(a = 1), rows))
  # the (i) sentence, en and ja; none without a key
  expect_identical(.tpl_info_text("the doc", NULL, tr_en), "the doc")
  expect_match(.tpl_info_text("", "plan_style.border_header", tr_en),
               "Uses the study standard's plan_style.border_header when it is defined.", fixed = TRUE)
  expect_match(.tpl_info_text("", "plan_style.border_header", tr_ja),
               "試験標準の plan_style.border_header が定義されていればそれを使います。", fixed = TRUE)
  expect_identical(tr("(none)", "ja"), "（なし）")
})

test_that("the key badge has its own class and tip; a required empty argument has no origin badge", {
  expect_true(grepl(".rp-tpl-badge-key {", .tpl_css, fixed = TRUE))
  expect_identical(tr("Main", "en"), "Main")
  expect_true(nzchar(tr("A setting often changed in this report; shown on top even at its default.", "ja")))
  expect_true(.tpl_required_empty(list(name = "hierarchy", required = TRUE, tier = "required")))
  expect_true(.tpl_required_empty(list(name = "h", tier = "required")))
  expect_false(.tpl_required_empty(list(name = "by", required = TRUE, tier = "required", default = "TRT01A")))
  expect_false(.tpl_required_empty(list(name = "x", required = FALSE, tier = "usual")))
})

test_that("the report's own mark is one rule for every screen: the kind's word (12-21)", {
  expect_identical(.report_own_word("table", identity), "This table")
  expect_identical(.report_own_word(NULL, identity), "This table")
  expect_identical(.report_own_word("figure", identity), "This report")
  expect_identical(.report_own_word("listing", identity), "This report")
  expect_match(as.character(.tpl_badge_tag(list(kind = "own"), identity, "figure")), "This report", fixed = TRUE)
  expect_identical(.pg_own_word("T-1", identity, "listing"), "This report")
})
