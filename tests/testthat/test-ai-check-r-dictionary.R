# What tflspec's function dictionary, its argument tables and the manual show
# is accepted in an AI-written draft (6-4-5): every method, every argument with
# an example, every `post`, every model and its arguments.  A function added
# there is either on the list (or a registered method) or refused with a
# reason; one with neither fails here, and so does an argument with no example.

dict <- function(f) utils::read.csv(system.file("ard", f, package = "tflspec"), fileEncoding = "UTF-8-BOM",
                                    colClasses = "character", na.strings = "", check.names = FALSE)

# one draft of all these analysis rows (each: a named list), and the rows refused
refused <- function(rows, study = NULL) {
  ids <- sprintf("X%04d", seq_along(rows))
  rows <- Map(function(r, id) c(list(id = id), r), rows, ids)
  d <- withr::local_tempdir()
  yaml::write_yaml(list(id = "X-1", kind = "table", label = "Fictional", template = list(name = "tflspec_v1/t_summary"),
                        analysis = unname(rows)), file.path(d, "X-1.yml"))
  p <- tfl_ai_check_r(d, study = study)
  k <- match(sub("^analysis[$](X[0-9]+)[$].*$", "\\1", p$item), ids)
  expect_false(anyNA(k), info = paste(p$item[is.na(k)], collapse = ", "))
  unique(sprintf("%s: %s", names(rows)[k], p$message))
}
row_of <- function(method, ...) c(list(method = method, dataset = "ADSL", by = "TRT01A", variables = "AGE"), list(...))

# an example of each argument, by its name
examples <- c(
  data = "data = data", by = "by = TRT01A", variables = "variables = AGE", strata = "strata = SEX", id = "id = USUBJID",
  denominator = "denominator = population", statistic = "statistic = ~ cards::continuous_summary_fns(c(\"mean\", \"sd\"))",
  conf.level = "conf.level = 0.9", fmt_fun = "fmt_fun = list(AGE = list(mean = 1L))",
  stat_label = "stat_label = list(AGE = list(mean = \"Mean\"))", formula = "formula = AGE ~ TRT01A", method = "method = \"lm\"",
  method.args = "method.args = list(family = binomial)", x = "x = lm(AGE ~ TRT01A, data = data)", include = "include = AGE",
  value = "value = list(SAFFL = \"Y\")", package = "package = \"survival\"", tidy_fun = "tidy_fun = broom::tidy",
  response_type = "response_type = \"continuous\"", .by = ".by = TRT01A", .strata = ".strata = SEX",
  .f = ".f = ~ ard_summary(.x, variables = AGE)", variable = "variable = TRT01A",
  formulas = "formulas = list(AGE ~ TRT01A, AGE ~ TRT01A + SEX)", y = "y = survival::Surv(AVAL, CNSR == 0)",
  times = "times = c(180, 365)", probs = "probs = 0.5", type = "type = \"risk\"",
  abnormal = "abnormal = list(Low = \"LOW\", High = \"HIGH\")", stats_to_remove = "stats_to_remove = c(\"var_type\", \"var_label\")",
  label = "label = list(AGE = \"Age (years)\")", weights = "weights = c(0.5, 0.5)", unit_label = "unit_label = \"years\"",
  method_text = "method_text = \"ANOVA\"", colname = "colname = \"n_rows\"", context = "context = \"identity\"",
  primary_covariate = "primary_covariate = \"TRT01A\"", time = "time = AVAL", count = "count = AVAL",
  postbaseline = "postbaseline = ANRIND", baseline = "baseline = BNRIND", conf.type = "conf.type = \"exact\"", rho = "rho = 1",
  n_person_time = "n_person_time = 100", max.iterations = "max.iterations = 10")
post_examples <- c(
  examples[c("by", "variables")], expr = "expr = sd / sqrt(N)", stat_name = "stat_name = \"se\"",
  stat_label = "stat_label = \"SE\"", fmt_fun = "fmt_fun = cards::label_round(1)", filter = "filter = sum(n) / sum(N) > 0.05",
  var = "var = AEDECOD", keep_empty = "keep_empty = TRUE", quiet = "quiet = TRUE", sort = "sort = \"descending\"",
  by_level = "by_level = list(TRTA = \"Drug X High\")", levels = "levels = list(TRTA = \"Drug X High\", TRTA = \"Placebo\")",
  value = "value = NA", rows = "rows = !is.null(error)", stat_names = "stat_names = c(\"mean\", \"sd\")")
# the models' arguments: by the table's kind, those that need their own by name
model_examples <- list(
  "stats::glm$family" = c("binomial(link = \"probit\")", "poisson"), "stats::glm$offset" = "log(EXPDUR)",
  "geepack::geeglm$family" = "gaussian", "geepack::geeglm$id" = "factor(USUBJID)", "geepack::geeglm$offset" = "log(EXPDUR)",
  "mmrm::mmrm$covariance" = c("mmrm::cov_struct(\"us\", visits = \"AVISIT\", subject = \"USUBJID\")", "~ us(AVISIT | USUBJID)"),
  "mmrm::mmrm$weights" = "c(1, 2)", "MASS::glm.nb$link" = "log", "survival::survreg$parms" = "list(df = 4)",
  "MASS::polr$control" = "list(maxit = 500, reltol = 1e-10)", "emmeans::emmeans$at" = "list(BASE = 50)",
  "emmeans::emmeans$cov.reduce" = c("mean", "median", "FALSE", "BASE ~ TRT01P", "function(x) mean(x)"),
  "emmeans::emmeans$nuisance" = "c(\"SITEID\")", "emmeans::emmeans$by" = "\"AVISIT\"", "emmeans::emmeans$mode" = "\"cum.prob\"",
  "emmeans::emmeans$non.nuisance" = "c(\"TRT01P\")", "emmeans::emmeans$cov.keep" = c("c(\"VISITNUM\")", "2"),
  "emmeans::emmeans$tran" = c("\"log\"", "\"logit\"", "emmeans::make.tran(\"boxcox\", 0.5)"),
  "emmeans::emmeans$nesting" = c("\"SITEID %in% COUNTRY\"", "list(SITEID = \"COUNTRY\")", "NULL"),
  "nlme::gls$model" = "AVAL ~ TRT01P * AVISIT + BASE * AVISIT",
  "nlme::gls$correlation" = c("corSymm(form = ~ AVISITN | USUBJID)", "nlme::corCompSymm(form = ~ 1 | USUBJID)", "corAR1(form = ~ AVISITN | USUBJID)"),
  "nlme::gls$weights" = c("varIdent(form = ~ 1 | AVISIT)", "~ AGE"), "nlme::gls$control" = "list(maxIter = 200, opt = \"optim\")",
  "nlme::lme$fixed" = "AVAL ~ TRT01P * AVISIT",
  "nlme::lme$random" = c("~ 1 | USUBJID", "~ AVISITN | USUBJID", "list(USUBJID = nlme::pdDiag(~ AVISITN))"),
  "nlme::lme$correlation" = "corAR1(form = ~ AVISITN | USUBJID)", "nlme::lme$weights" = "nlme::varIdent(form = ~ 1 | AVISIT)",
  "nlme::lme$control" = "list(maxIter = 200, opt = \"optim\")")

# the dictionary's functions an AI-written draft may not name, each by a deny row with its reason
not_for_a_draft <- "cards::ard_formals"

test_that("every method of the dictionary passes, by its name, with its package and in a list; one refused says why", {
  m <- tflspec::tfl_ard_methods()$method
  all <- setdiff(unique(c(dict("functions.csv")$call, m)), not_for_a_draft)
  expect_gt(length(all), 100L)
  rows <- list()
  for (f in all) {
    rows[[f]] <- row_of(f)
    if (grepl("::", f)) rows[[paste("bare", f)]] <- row_of(sub(".*::", "", f))
    rows[[paste("ards", f)]] <- list(method = "continuous", dataset = "ADSL", by = "TRT01A", ards = list(list(method = f, variables = "AGE")))
  }
  expect_identical(refused(rows), character())
  for (f in not_for_a_draft) {
    p <- refused(stats::setNames(list(row_of(f)), f))
    expect_match(p, paste0("`", f, "()` may not be used in an AI-written draft (it lists"), fixed = TRUE)
    expect_match(p, "instead)", fixed = TRUE)
  }
})

test_that("every argument of the dictionary's functions passes with an example", {
  a <- dict("args.csv")
  post <- paste0("cards::", with(dict("utilities.csv"), `function`[use == "post"]))
  one <- function(f, k) if (k %in% names(examples)) examples[[k]] else if (a$kind[a$arg == k][1L] == "logical") paste(k, "= TRUE") else NA
  rows <- list()
  for (i in which(!a$call %in% c(post, not_for_a_draft))) {
    e <- if (a$call[i] == "cards::ard_mvsummary" && a$arg[i] == "statistic") {
      "statistic = ~ list(ratio = function(x, data, ...) mean(x) / sd(x))"
    } else one(a$call[i], a$arg[i])
    expect_false(is.na(e), info = paste("an example of", a$call[i], a$arg[i], "is missing in this test"))
    if (is.na(e)) next
    for (f in if (a$call[i] == "*") c("cards::ard_summary", "cardx::ard_regression") else a$call[i]) {
      rows[[paste(f, e)]] <- row_of(f, args = e)
    }
  }
  for (f in post) for (k in a$arg[a$call == f]) {
    e <- if (k %in% names(post_examples)) post_examples[[k]] else NA
    expect_false(is.na(e), info = paste("an example of", f, k, "is missing in this test"))
    rows[[paste(f, e)]] <- row_of("continuous", post = sprintf("%s(%s)", f, e))
  }
  expect_gt(length(rows), 120L)
  expect_identical(refused(rows), character())
})

test_that("every model of the argument table passes, with each of its arguments", {
  m <- dict("model_args.csv")
  rows <- list()
  for (i in seq_len(nrow(m))) {
    key <- paste(m$fn[i], m$arg[i], sep = "$")
    words <- trimws(strsplit(if (is.na(m$choices[i])) "" else m$choices[i], "|", fixed = TRUE)[[1L]])
    quoted <- ifelse(grepl("^([0-9.]+|TRUE|FALSE)$", words), words, sprintf("\"%s\"", words))
    e <- model_examples[[key]] %||% (if (length(words) && any(nzchar(words))) quoted else
      switch(m$kind[i], logical = c("TRUE", "FALSE"), number = "1", variable = "WTS", list = "list(TRT01P = \"contr.sum\")"))
    expect_false(is.null(e), info = paste("an example of", key, "is missing in this test"))
    p <- strsplit(m$fn[i], "::")[[1L]]
    for (v in e) {
      rows[[paste(key, v)]] <- row_of("cardx::ard_regression", args = sprintf(
        "formula = AVAL ~ TRT01A, method = \"%s\", package = \"%s\", method.args = list(%s = %s)", p[2L], p[1L], m$arg[i], v))
      # written as the call itself, as gls() and lme() are
      rows[[paste("x =", key, v)]] <- row_of("cardx::ard_regression", args = sprintf("x = %s(%s = %s)", m$fn[i], m$arg[i], v))
    }
  }
  # a stratified model, a covariance in the formula
  rows[["strata"]] <- row_of("cardx::ard_regression", args = "formula = survival::Surv(AVAL, CNSR == 0) ~ TRT01A + strata(SEX), method = \"coxph\", package = \"survival\"")
  rows[["us"]] <- row_of("cardx::ard_regression", args = "formula = CHG ~ TRT01A * AVISIT + us(AVISIT | USUBJID), method = \"mmrm\", package = \"mmrm\"")
  expect_gt(length(rows), 250L)
  expect_identical(refused(rows), character())
})

test_that("each other function of the dictionary is on the list or refused with its reason", {
  u <- dict("utilities.csv")
  fit <- c("post", "code", "selector")
  not <- c("choice", "old", "not_used", "screen", "future", "internal", "own_function")
  expect_identical(setdiff(u$use, c(fit, not)), character())
  rule <- vapply(u$`function`, .ai_r_allow_rule, "")
  # (magrittr's pipe: R's own is used)
  on <- u$use %in% fit & u$`function` != "%>%"
  expect_identical(unique(u$`function`[on & rule != "allow"]), character())
  expect_identical(u$`function`[u$use %in% not & rule == "allow"], character())
  expect_false(any(is.na(u$note[!on]) | !nzchar(u$note[!on])))
  expect_match(refused(list(x = row_of("continuous", post = "cards::bind_ard()"))), "`cards::bind_ard()` is not a function", fixed = TRUE)
})

test_that("the functions of cards and cardx the manual names pass, and its examples of `post`", {
  m <- paste(readLines(system.file("ai", "tflspec-ai-user-manual.md", package = "tflplanner"), encoding = "UTF-8"), collapse = " ")
  fns <- unique(unlist(regmatches(m, gregexpr("(cards|cardx)::[a-z_.]+[a-z](?![*_])", m, perl = TRUE))))
  expect_gt(length(fns), 10L)
  known <- c(dict("functions.csv")$call, with(dict("utilities.csv"), paste(package, `function`, sep = "::")))
  fns <- fns[fns %in% known]
  steps <- vapply(sub("^.*::", "", fns), .ai_r_allow_rule, "") == "allow"
  expect_identical(refused(stats::setNames(lapply(fns[!steps], row_of), fns[!steps])), character())
  post <- unique(unlist(regmatches(m, gregexpr("(?<=`)cards::(add|filter|sort|diff|replace|update)_[a-z_]+\\([^`]*\\)(?=`)", m, perl = TRUE))))
  expect_gte(length(post), 3L)
  expect_identical(refused(stats::setNames(lapply(post, function(p) row_of("continuous", post = p)), post)), character())
})

test_that("what these functions are given is still held against the list", {
  post <- function(x) refused(list(x = row_of("continuous", post = x)))
  expect_match(post("cards::add_calculated_row(expr = zz_fn(sd), stat_name = \"se\")"), "zz_fn", all = FALSE)
  expect_match(post("cards::add_calculated_row(expr = sd, stat_name = \"se\", fmt_fun = zz_fn)"), "zz_fn", all = FALSE)
  expect_match(post("cards::filter_ard_hierarchical(p > zz_fn())"), "zz_fn", all = FALSE)
  expect_match(post("cards::update_ard_fmt_fun(stat_names = \"mean\", fmt_fun = Sys.getenv)"), "Sys.getenv", all = FALSE)
  model <- function(x) refused(list(x = row_of("cardx::ard_regression", args = x)))
  expect_match(model("formula = AVAL ~ AGE, method = 'gls', package = 'nlme', method.args = list(model = 'AVAL ~ zz_fn(x)')"), "zz_fn", all = FALSE)
  expect_match(model("x = nlme::gls(AVAL ~ AGE, weights = '~ zz_fn(x)')"), "zz_fn", all = FALSE)
  expect_match(model("x = nlme::gls(AVAL ~ AGE, correlation = corAR1(form = '~ zz_fn(x)'))"), "zz_fn", all = FALSE)
  expect_match(model("x = emmeans::emmeans(lm(AGE ~ SEX), 'zz_fn(x)')"), "zz_fn", all = FALSE)
  expect_match(model("x = emmeans::emmeans(lm(AGE ~ SEX), 'SEX', calc = c(n = 'zz_fn(x)'))"), "zz_fn", all = FALSE)
  expect_match(model("formula = AGE ~ SEX, method = 'polr', package = 'MASS', method.args = list(contrasts = list(SEX = 'zz_fn'))"), "zz_fn", all = FALSE)
  expect_match(model("formula = AGE ~ SEX, method = 'glm', method.args = list(method = 'zz_fn')"), "zz_fn", all = FALSE)
})

test_that("a dictionary that a study, an option or a draft brings accepts nothing", {
  withr::local_options(tflspec.ard_functions = data.frame(call = "zzpkg::zz_fn", category = "Summaries", label = "Own"),
                       tflspec.ard_methods = data.frame(method = "zz_kind", call = "zzpkg::zz_fn"))
  st <- withr::local_tempdir()
  file.copy(system.file("sample", "SAMPLE-01", package = "tflplanner"), st, recursive = TRUE)
  st <- file.path(st, "SAMPLE-01")
  f <- file.path(st, "spec", "series", "tflspec_v1", "ard_methods.yml")
  expect_true(file.exists(f))
  cat("  - method: zz_study\n    label: Own\n    call: zzpkg::zz_study_fn\n    kind: continuous\n", file = f, append = TRUE)
  for (m in c("zz_kind", "zzpkg::zz_fn", "zz_study", "zzpkg::zz_study_fn")) {
    expect_match(refused(stats::setNames(list(row_of(m)), m), study = st), "is not a function an AI-written draft may call", info = m, all = FALSE)
  }
  expect_identical(refused(list(x = row_of("continuous")), study = st), character())
})
