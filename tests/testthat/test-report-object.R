# An edit of a report's data or analyses changes the report's own SPEC
# object: the changed key alone, the file from the object, the screen's rows
# from it (tflplanner#1513).

ro_study <- function(env = parent.frame()) {
  local_home(env = env)
  suppressMessages(.create_sample01(run = FALSE))
  open_study("SAMPLE-01")$planner
}
ro_file <- function(p, id) p$spec$text[[p$spec$where[[id]]]]
ro_rows <- function(p, sheet, id) {
  d <- .ard_rows_of(p$ard[[sheet]], id)
  d$output_id <- NULL
  d[vapply(d, function(v) any(!is.na(v)), NA)]
}
# the report's file as another session reads it
ro_again <- function(p, id) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(ro_file(p, id), f, useBytes = TRUE)
  .spec_set_output(p, id, tflspec::tfl_read_output(f))
}
# a report's set in the text of spec/toc.yml
ro_toc_set <- function(p, id) {
  toc <- yaml::yaml.load(paste(p$spec$text[["spec/toc.yml"]], collapse = "\n"), handlers = list(r = as.character))
  k <- match(id, vapply(toc$outputs, function(e) as.character(e$id), ""))
  if (is.na(k)) NA_character_ else as.character(toc$outputs[[k]]$population %||% NA)
}
# what every edit owes: the save has nothing left to convert, and the file
# read anew gives the rows on the screen
ro_holds <- function(p, id, info = id) {
  q <- .spec_sync(p, p$spec$meta)
  expect_identical(ro_file(q, id), ro_file(p, id), label = paste(info, "file after the sync"))
  a <- ro_again(p, id)
  expect_identical(a$spec$outputs[[id]], p$spec$outputs[[id]], label = paste(info, "object"))
  for (s in .ard_item_sheets()) expect_identical(ro_rows(a, s, id), ro_rows(p, s, id), label = paste(info, s))
  # (its set: one in the list and in the TOC's file)
  expect_identical(ro_toc_set(p, id), p$outputs$population[p$outputs$output_id == id], label = paste(info, "toc.yml"))
  invisible(p)
}
ro_diff <- function(p, q, id) {
  a <- ro_file(p, id)
  b <- ro_file(q, id)
  list(out = trimws(setdiff(a, b)), new = trimws(setdiff(b, a)))
}

# a study saved and opened anew
ro_saved <- function(p) {
  s <- open_study("SAMPLE-01")
  s$planner <- p
  suppressMessages(save_study(s))
  .planner_from_yaml(s$path)
}
ro_none <- function(p, id) {
  d <- .adata_rows(p, id)
  d$population_id <- NA
  set_ard_rows(p, "analysis_data", id, d)
}

test_that("one cell changed is one line of the file, and what the tables cannot say stays", {
  p <- ro_study()
  id <- "T-14-1-1"
  o <- p$spec$outputs[[id]]
  o$ard$analyses[[2]]$note <- "agreed with the statistician"
  o$ard$analysis_data[[1]]$note <- "the safety set"
  p <- .spec_set_output(p, id, o)
  a <- ard_rows(p, "analyses", id)
  a$label[a$analysis_id == "CONT"] <- "Continuous variables"
  q <- ro_holds(set_ard_rows(p, "analyses", id, a), id)
  expect_identical(ro_diff(p, q, id), list(out = "label: Continuous", new = "label: Continuous variables"))
  d <- .adata_rows(q, id)
  q2 <- ro_holds(set_analysis_data(q, id, "adsl_x", from = "ADSL", population_id = "SAF", where = "AGE >= 18",
                                   old = d$data_id), id)
  f <- ro_file(q2, id)
  expect_true(any(grepl("note: agreed with the statistician", f)))
  expect_true(any(grepl("note: the safety set", f)))
  # (the name followed by the analyses that read it)
  expect_identical(unique(ro_rows(q2, "analyses", id)$data), "adsl_x")
  expect_false(any(grepl("adsl_saf", f)))
})

test_that("the report's set taken off its data: the file, the report list and the rows say none", {
  p <- ro_study()
  id <- "T-14-1-1"
  for (pop in c(NA, "SCRF", "SAF")) {
    d <- .adata_rows(p, id)
    d$population_id <- pop
    q <- ro_holds(set_ard_rows(p, "analysis_data", id, d), id, paste(id, pop))
    expect_identical(q$outputs$population[q$outputs$output_id == id], as.character(pop))
    expect_identical(report_population(ro_again(q, id), id), as.character(pop))
    expect_identical(any(grepl("population:", ro_file(q, id))), !is.na(pop))
  }
  q <- set_report_population(p, id, "SCRF")
  ro_holds(q, id)
  expect_identical(report_population(q, id), "SCRF")
})

test_that("an analysis's condition rows and calls are its item's own, changed row by row", {
  p <- ro_study()
  id <- "T-14-1-1"
  r <- tflspec::tfl_r
  o <- p$spec$outputs[[id]]
  o$ard$analyses[[2]][c("params", "conditions", "ards")] <- list(
    list("sub", "where"),
    list(list(sub = "Young", where = r("AGE < 65")), list(sub = "Old", where = r("AGE >= 65"))),
    list(list(variables = list("AGE")), list(variables = list("AGE", "WEIGHTBL"))))
  p <- ro_holds(.spec_set_output(p, id, o), id)
  cd <- ard_rows(p, "conditions", id)
  expect_identical(cd$sub, c("Young", "Old"))
  cd$sub[2] <- "65 or more"
  q <- ro_holds(set_ard_rows(p, "conditions", id, cd), id)
  expect_identical(ro_diff(p, q, id), list(out = "- sub: Old", new = "- sub: 65 or more"))
  ar <- ard_rows(q, "ards", id)
  q2 <- ro_holds(set_ard_rows(q, "ards", id, ar[2, ]), id)
  expect_identical(ro_rows(q2, "ards", id)$variables, "AGE | WEIGHTBL")
  # the analysis renamed: its condition rows go with it
  a <- ard_rows(q2, "analyses", id)
  a$analysis_id[2] <- "CONT2"
  q3 <- ro_holds(set_ard_rows(q2, "analyses", id, a), id)
  expect_identical(ro_rows(q3, "conditions", id)$analysis_id, c("CONT2", "CONT2"))
  # ... and out with it
  q4 <- ro_holds(remove_analysis(q3, id, "CONT2"), id)
  expect_identical(nrow(ard_rows(q4, "conditions", id)), 0L)
})

test_that("a listing's data stays when an analysis data is added; a figure's own data is its data:", {
  p <- ro_study()
  id <- "L-16-2-7"
  q <- set_analysis_data(p, id, "adsl_saf", from = "ADSL", population_id = "SAF")
  expect_true(any(grepl("id: adae_sub", ro_file(q, id))))
  expect_true(any(grepl("id: adsl_saf", ro_file(q, id))))
  id <- "F-14-2-1"
  d <- .adata_rows(p, id)
  d$where <- "AGE >= 18"
  q <- ro_holds(set_ard_rows(p, "analysis_data", id, d), id)
  expect_identical(ro_diff(p, q, id), list(out = character(), new = "where: !r AGE >= 18"))
  q <- ro_holds(set_analysis_data(q, id, "advs_sub", from = "ADVS", subjects_in = "adsl_sub"), id)
  expect_identical(.adata_rows(q, id)$data_id, c("adsl_sub", "advs_sub"))
})

test_that("a listing's data rows typed, renamed, added, moved and taken away: it prints its last one, saved and opened again", {
  skip_on_cran()
  p <- ro_study()
  p <- .spec_add_output(p, tflspec::tfl_output("L-9", "listing", label = "New", template = list(name = "tflspec_v1/page_small")),
                        label = "New", population = "SAF")
  prints <- function(p) p$spec$outputs[["L-9"]]$data$data
  p <- set_analysis_data(p, "L-9", "adsl_1", from = "ADSL", population_id = "SAF")
  p <- set_analysis_data(p, "L-9", "adsl_sub", from = "ADSL", population_id = "SAF", old = "adsl_1")
  expect_identical(prints(p), "adsl_sub")
  ro_holds(p, "L-9", "renamed")
  p <- set_analysis_data(p, "L-9", "adae_1", from = "ADAE")
  p <- set_analysis_data(p, "L-9", "adae_x", from = "ADAE", where = "AESEV == \"SEVERE\"", old = "adae_1")
  expect_identical(prints(p), "adae_x")
  ro_holds(p, "L-9", "a second, renamed")
  d <- .ard_rows_of(p$ard$analysis_data, "L-9")
  q <- set_ard_rows(p, "analysis_data", "L-9", d[1L, , drop = FALSE])
  expect_identical(prints(q), "adsl_sub")
  ro_holds(q, "L-9", "the last one gone")
  # a figure's row renamed: its data: and nothing else says it
  p <- .spec_add_output(p, tflspec::tfl_output("F-9", "figure", label = "New", template = list(name = "tflspec_v1/page_small")),
                        label = "New", population = "SAF")
  p <- set_analysis_data(p, "F-9", "adsl_1", from = "ADSL", population_id = "SAF")
  p <- set_analysis_data(p, "F-9", "adsl_sub", from = "ADSL", population_id = "SAF", old = "adsl_1")
  p <- set_analysis_data(p, "F-9", "adtte_sub", from = "ADTTE")
  ro_holds(p, "F-9", "a figure")
  expect_no_match(ro_file(p, "F-9"), "adsl_1|^analysis:")
})

test_that("analyses run together, taken out, moved, copied: the file has them in the screen's order", {
  p <- ro_study()
  id <- "T-14-1-1"
  q <- ro_holds(stack_group(p, id, c("CONT", "CAT")), id, "grouped")
  st <- ro_rows(q, "analyses", id)
  expect_identical(st$parent[st$analysis_id %in% c("CONT", "CAT")], rep("STACK", 2L))
  a <- ard_rows(q, "analyses", id)
  a$analysis_id[a$analysis_id == "STACK"] <- "ALL"
  a$parent[a$parent %in% "STACK"] <- "ALL"
  q2 <- ro_holds(set_ard_rows(q, "analyses", id, a), id, "renamed")
  expect_true(all(ro_rows(q2, "analyses", id)$parent[-(1:2)] == "ALL"))
  q3 <- ro_holds(stack_move(q2, id, "CAT", -1L), id, "moved")
  expect_identical(utils::tail(ro_rows(q3, "analyses", id)$analysis_id, 2L), c("CAT", "CONT"))
  q4 <- ro_holds(stack_ungroup(q3, id, "ALL"), id, "ungrouped")
  expect_false("parent" %in% names(ro_rows(q4, "analyses", id)))
  q5 <- ro_holds(copy_analysis(p, id, "CONT"), id, "copied")
  expect_identical(nrow(ro_rows(q5, "analyses", id)), 4L)
})

test_that("every report's rows edited at once: each goes to its own file; a template's are refused, the study as it was", {
  p <- ro_study()
  a <- ard_rows(p, "analyses")
  for (id in c("T-14-1-1", "T-14-1-2")) a$label[which(a$output_id == id)[2L]] <- paste("New", id)
  q <- set_ard_rows(p, "analyses", "", a)
  for (id in c("T-14-1-1", "T-14-1-2")) {
    ro_holds(q, id)
    expect_identical(ro_diff(p, q, id)$new, paste("label: New", id))
  }
  same <- setdiff(names(p$spec$where), c("T-14-1-1", "T-14-1-2"))
  expect_identical(q$spec$text[q$spec$where[same]], p$spec$text[p$spec$where[same]])
  a <- ard_rows(p, "analyses")
  a$label[a$output_id == "F-14-2-4"] <- "Mine"
  expect_error(set_ard_rows(p, "analyses", "", a), "^F-14-2-4: the analyses and their data are the template's",
               class = "tflplanner_template_rows")
})

test_that("Undo puts the report's object back as it was, and leaves what was changed meanwhile", {
  p <- ro_study()
  id <- "T-14-1-1"
  o <- p$spec$outputs[[id]]
  o$ard$analyses[[2]]$note <- "agreed"
  p <- .spec_set_output(p, id, o)
  # an analysis deleted: back with the note the tables cannot say
  q <- remove_analysis(p, id, "CONT")
  back <- .form_restore(q, p, q)
  expect_identical(back$spec$outputs[[id]], p$spec$outputs[[id]])
  expect_true(.same_planner(back, p))
  ro_holds(back, id)
  # another report changed meanwhile, and this one's page: both stay
  mine <- set_analysis_data(p, id, "adsl_x", from = "ADSL", population_id = "SCRF", old = "adsl_saf")
  now <- set_analysis_data(mine, "T-14-1-2", "adae_x", from = "ADAE")
  pg <- now$spec$outputs[[id]]
  pg$note <- "changed meanwhile"
  now <- .spec_set_output(now, id, pg)
  back <- ro_holds(.form_restore(now, p, mine), id)
  expect_identical(.adata_rows(back, id), .adata_rows(p, id), ignore_attr = TRUE)
  expect_identical(ro_rows(back, "analyses", id), ro_rows(p, "analyses", id))
  expect_true("adae_x" %in% .adata_rows(back, "T-14-1-2")$data_id)
  expect_true(any(grepl("changed meanwhile", ro_file(back, id))))
  expect_identical(report_population(back, id), "SAF")
})

test_that("analysis data imported from another report go into the report's own object", {
  p <- ro_study()
  q <- import_analysis_data(p, "T-14-3-1", "T-14-1-1")
  ro_holds(q, "T-14-1-1")
  new <- attr(q, "copied")
  expect_true(length(new) > 0L)
  # ... into a report just added as well, its set taken off before the save
  a <- import_analysis_data(add_output(p, "T-14-9-1", "New"), "T-14-1-1", "T-14-9-1")
  expect_identical(.adata_rows(a, "T-14-9-1")$population_id, "SAF")
  a <- ro_holds(ro_none(a, "T-14-9-1"), "T-14-9-1")
  b <- ro_saved(a)
  expect_identical(report_population(b, "T-14-9-1"), NA_character_)
  expect_identical(.adata_rows(b, "T-14-9-1")$population_id, NA_character_)
})

test_that("a changed map of single values stays a map", {
  r <- tflspec::tfl_r
  expect_identical(.same_form(list(mean = 2L, sd = "xx.x"), list("mean=3", "sd=xx.x", "p=1")),
                   list(mean = 3L, sd = "xx.x", p = 1L))
  expect_identical(.same_form(list(A = r("B + 1")), r("A = B + 2")), list(A = r("B + 2")))
  expect_identical(.same_form(list(mean = 2L), list("mean")), list("mean"))
  expect_identical(.same_form("x", list("mean=3")), list("mean=3"))
})

test_that("a report just added, copied or taken from a TOC: its set taken off before the first save stays off", {
  p <- ro_study()
  # added, its data made, the set taken off
  a <- set_report_population(add_output(p, "T-14-9-1", "New", population = "SAF"), "T-14-9-1", "SAF")
  expect_identical(.adata_rows(a, "T-14-9-1")$population_id, "SAF")
  # ... and copied, from a report with a set
  a <- copy_output(ro_none(a, "T-14-9-1"), "T-14-1-1", "T-14-9-2")
  a <- ro_none(a, "T-14-9-2")
  # ... and from a TOC, with the data of its datasets
  f <- tempfile(fileext = ".csv")
  writeLines(c("No.,Kind,Title,Data", "T-14-9-3,Table,From the TOC,\"ADSL, ADAE\""), f)
  toc <- tflspec::tfl_read_toc(f, map = c(output_id = "No.", type = "Kind", title = "Title", datasets = "Data"))
  a <- toc_apply(a, toc, toc_changes(a, toc), populations = c("T-14-9-3" = "SAF"), make_data = TRUE)
  expect_true("SAF" %in% .adata_rows(a, "T-14-9-3")$population_id)
  a <- ro_none(a, "T-14-9-3")
  b <- ro_saved(a)
  for (id in paste0("T-14-9-", 1:3)) {
    ro_holds(a, id)
    expect_true(all(is.na(.adata_rows(a, id)$population_id)), label = id)
    expect_identical(.adata_rows(b, id), .adata_rows(a, id), label = paste(id, "saved"), ignore_attr = TRUE)
    expect_identical(report_population(b, id), NA_character_, label = paste(id, "set"))
    expect_identical(b$outputs$population[b$outputs$output_id == id], NA_character_, label = paste(id, "list"))
  }
  # (the report copied keeps its own)
  expect_identical(report_population(b, "T-14-1-1"), "SAF")
})

test_that("Undo takes back the form's change alone: the report list's other changes stay", {
  p <- ro_study()
  id <- "T-14-1-1"
  d <- .adata_rows(p, id)
  d$population_id[1L] <- "SCRF"
  mine <- set_ard_rows(p, "analysis_data", id, d)
  set_of <- function(x) x$outputs$population[x$outputs$output_id == id]
  expect_false(identical(set_of(mine), set_of(p)))
  # meanwhile: labels (another report's, this one's), a code step, the order, a report added, one gone
  now <- .set_report_label(.set_report_label(mine, "T-14-1-2", "Another label"), id, "This one's label")
  now$outputs$process_code <- NA_character_
  now$outputs$process_code[now$outputs$output_id == "T-14-1-5"] <- "x <- x"
  now <- remove_output(add_output(now, "T-14-9-9", "New", type = "table"), "T-14-1-6")
  now$outputs <- now$outputs[rev(seq_len(nrow(now$outputs))), ]
  back <- .form_restore(now, p, mine)
  want <- now$outputs
  want$population[want$output_id == id] <- set_of(p)
  expect_identical(back$outputs, want)
  expect_identical(.adata_rows(back, id), .adata_rows(p, id), ignore_attr = TRUE)
  expect_true("T-14-9-9" %in% names(back$spec$outputs))
  expect_false("T-14-1-6" %in% names(back$spec$outputs))
  ro_holds(back, id)
  b <- ro_saved(back)
  expect_identical(b$outputs$output_id, want$output_id)
  expect_identical(b$outputs$description, want$description)
  expect_identical(set_of(b), set_of(p))
})

test_that("a sheet's rows go back report by report when they cannot be found one by one", {
  s <- function(id, v) data.frame(output_id = id, left = v)
  x0 <- s(c("A", "A", "B"), c("x", "x", "b"))
  x1 <- s(c("A", "B"), c("new", "b"))
  now <- s(c("C", "A", "B", "B"), c("c", "new", "b", "typed since"))
  now$note <- c("n", NA, NA, NA)
  out <- .form_rows_back(now, x0, x1)
  expect_identical(out$output_id, c("C", "A", "A", "B", "B"))
  expect_identical(out$left, c("c", "x", "x", "b", "typed since"))
  expect_identical(out$note, c("n", NA, NA, NA, NA))
})

test_that("an analysis's first condition row and call are taken, and its last one goes", {
  p <- ro_study()
  id <- "T-14-1-1"
  a <- ard_rows(p, "analyses", id)
  one <- a$analysis_id[1L]
  a$params[1L] <- "sub | where"
  p <- set_ard_rows(p, "analyses", id, a)
  cond <- data.frame(analysis_id = one, row = "1", sub = "Young", where = "AGE < 65")
  q <- ro_holds(set_ard_rows(p, "conditions", id, cond), id)
  item <- function(x) x$spec$outputs[[id]]$ard$analyses[[1L]]
  expect_length(item(q)$conditions, 1L)
  expect_identical(item(q)$conditions[[1L]]$sub, "Young")
  g <- ro_holds(set_ard_rows(q, "conditions", id, ard_rows(q, "conditions", id)[0L, ]), id)
  expect_null(item(g)$conditions)
  expect_identical(g$spec$text, p$spec$text)
  call <- data.frame(analysis_id = one, row = "1", variables = "AGE")
  q <- ro_holds(set_ard_rows(p, "ards", id, call), id)
  expect_length(item(q)$ards, 1L)
  g <- ro_holds(set_ard_rows(q, "ards", id, ard_rows(q, "ards", id)[0L, ]), id)
  expect_null(item(g)$ards)
  expect_identical(g$spec$text, p$spec$text)
})

test_that("a TOC taken in again makes no data for a template's report, and takes in the rest", {
  own <- "T-14-1-2"
  tpl <- "T-14-9-1"
  p <- .spec_in_step(add_output(ro_study(), tpl, "From a template", type = "table", population = "SAF"))
  o <- p$spec$outputs[[tpl]]
  o$template <- list(name = "tflspec_v1/t_dm_baseline", population = "SAF")
  p <- .spec_set_output(p, tpl, o)
  expect_false(is.null(.tpl_of(p, tpl)))
  f <- tempfile(fileext = ".csv")
  writeLines(c("No.,Kind,Title,Data", sprintf("%s,Table,From the TOC,\"ADSL, ADAE\"", c(own, tpl, "T-14-9-3"))), f)
  toc <- tflspec::tfl_read_toc(f, map = c(output_id = "No.", type = "Kind", title = "Title", datasets = "Data"))
  q <- toc_apply(p, toc, toc_changes(p, toc), populations = c("T-14-9-3" = "SAF"), make_data = TRUE, again = TRUE)
  expect_identical(attr(q, "of_template"), tpl)
  expect_identical(.adata_rows(q, tpl), .adata_rows(p, tpl))
  expect_true("ADAE" %in% .adata_rows(q, "T-14-9-3")$from)
  expect_true("ADAE" %in% .adata_rows(q, own)$from)
})

test_that("a row typed before its output_id is one row, also when its report is given", {
  p <- ro_study()
  id <- "T-14-1-1"
  a <- ard_rows(p, "analyses", id)
  a$params[a$analysis_id == "CONT"] <- "sub | where"
  p <- set_ard_rows(p, "analyses", id, a)
  new <- list(analysis_data = list(data_id = "adsl_x", from = "ADSL"),
              analyses = list(analysis_id = "NEW", method = "continuous", variables = "AGE"),
              conditions = list(analysis_id = "CONT", row = "1", sub = "Young"),
              ards = list(analysis_id = "CONT", row = "1", variables = "AGE"))
  expect_setequal(names(new), .ard_item_sheets())
  for (s in names(new)) {
    add <- function(d, out) {
      d <- .ard_with_cols(d, union(names(d), c("output_id", names(new[[s]]))))
      n <- nrow(d) + 1L
      d[n, ] <- NA
      for (k in names(new[[s]])) d[[k]][n] <- new[[s]][[k]]
      d$output_id[n] <- out
      d
    }
    d <- p$ard[[s]]
    q <- set_ard_rows(p, s, "", add(d, NA))
    expect_identical(sum(is.na(q$ard[[s]]$output_id)), 1L, label = s)
    # (another report's cell changed meanwhile: the row stays)
    a <- ard_rows(q, "analyses", "T-14-1-2")
    a$label[1L] <- "Another label"
    q <- set_ard_rows(q, "analyses", "T-14-1-2", a)
    expect_identical(sum(is.na(q$ard[[s]]$output_id)), 1L, label = s)
    e <- q$ard[[s]]
    e$output_id[is.na(e$output_id)] <- id
    g <- ro_holds(set_ard_rows(q, s, "", e), id)
    expect_identical(sum(is.na(g$ard[[s]]$output_id)), 0L, label = s)
    expect_identical(NROW(.ard_rows_of(g$ard[[s]], id)), NROW(.ard_rows_of(d, id)) + 1L, label = s)
  }
})

test_that("a changed set or label is one value of toc.yml: planned reports, keys and comments by hand stay", {
  ro_study()
  s <- open_study("SAMPLE-01")
  f <- file.path(s$path, "spec", "toc.yml")
  x <- readLines(f)
  at <- function(id) grep(paste0("id: ", id, "$"), x)
  x <- append(x, c("    # agreed on 12-01", "    programmer: A"), at("T-14-1-2"))
  x <- append(x, c("  # planned", "  - id: T-14-8-1", "    kind: table", "    label: 'A planned one'"), at("T-14-1-4") - 1L)
  x <- c("# the TOC of the study", x)
  x[at("T-14-1-1") + 3L] <- "    population: SAF   # as in the SAP"
  writeLines(x, f)
  s <- open_study("SAMPLE-01")
  toc <- function(p) .spec_sync(p, p$spec$meta)$spec$text[["spec/toc.yml"]]
  only <- function(p, new, gone, info) {
    expect_identical(setdiff(toc(p), x), new, label = paste(info, "new"))
    expect_identical(setdiff(x, toc(p)), gone, label = paste(info, "gone"))
    s <- open_study("SAMPLE-01")
    s$planner <- p
    suppressMessages(save_study(s))
    expect_identical(readLines(f), toc(p), label = paste(info, "saved"))
    writeLines(x, f)
  }
  p <- s$planner
  id <- "T-14-1-1"
  d <- .adata_rows(p, id)
  d$population_id[1L] <- "SCRF"
  was <- "    population: SAF   # as in the SAP"
  new <- "    population: SCRF   # as in the SAP"
  only(set_ard_rows(p, "analysis_data", id, d), new, was, "data")
  only(set_report_population(p, id, "SCRF"), new, was, "list")
  only(set_report_population(p, id, NA), character(), was, "none")
  # a label in the list, then an analysis: the list's one line
  a <- ard_rows(p, "analyses", id)
  a$label[1L] <- "Another"
  q <- set_ard_rows(.set_report_label(p, "T-14-1-2", "Changed"), "analyses", id, a)
  only(q, "    label: Changed", "    label: Subject disposition", "label")
  # a report added, one gone, the order
  q <- remove_output(add_output(p, "T-14-9-9", "New", type = "table"), "T-14-1-3")
  ids <- .toc_ids(.yaml_strict(toc(q))$outputs)
  expect_true(all(c("T-14-8-1", "T-14-9-9") %in% ids))
  expect_false("T-14-1-3" %in% ids)
  expect_true(all(c("# the TOC of the study", "  # planned", "    programmer: A", "    # agreed on 12-01") %in% toc(q)))
  q <- p
  q$outputs <- q$outputs[rev(seq_len(nrow(q$outputs))), ]
  ids <- .toc_ids(.yaml_strict(toc(q))$outputs)
  expect_identical(setdiff(ids, "T-14-8-1"), q$outputs$output_id)
  expect_true("T-14-8-1" %in% ids)
})

test_that(".yaml_lines_changed() on a toc.yml: another indent, a key added and one gone; a text of another build is the writer's", {
  old <- c("outputs:", "- id: A", "  kind: table", "  # why", "  population: SAF", "", "- id: B", "  kind: table", "", "note: x")
  toc <- .yaml_strict(old)
  w <- function(toc) strsplit(yaml::as.yaml(toc, indent.mapping.sequence = TRUE), "\n")[[1L]]
  expect_identical(.yaml_lines_changed(w(toc), old), old)
  toc$outputs[[1L]]$population <- NULL
  toc$outputs[[2L]]$label <- "b"
  expect_identical(.yaml_lines_changed(w(toc), old),
                   c("outputs:", "- id: A", "  kind: table", "", "- id: B", "  kind: table", "  label: b", "", "note: x"))
  flow <- c("outputs:", "  - {id: A, kind: table}")
  toc <- list(outputs = list(list(id = "A", kind = "figure")))
  expect_identical(as.character(.yaml_lines_changed(w(toc), flow)), w(toc))
})

test_that("a set taken to none and back: the program and the counts are those of before", {
  p <- ro_study()
  prog <- function(p, id) paste(program_code(p, id), collapse = "\n")
  # own reports: every one with a set, from the list, the data form's write and the grid's
  own <- p$outputs$output_id[!is.na(p$outputs$population)]
  own <- own[vapply(own, function(i) is.null(.tpl_of(p, i)) && report_info(p, i)$type != "listing", NA)]
  expect_gt(length(own), 8L)
  for (id in own) {
    set <- report_population(p, id)
    q <- set_report_population(p, id, NA)
    expect_identical(report_population(q, id), NA_character_, label = id)
    b <- set_report_population(q, id, set)
    expect_length(attr(b, "made"), 0L)
    expect_identical(.adata_rows(b, id), .adata_rows(p, id), ignore_attr = TRUE, label = id)
    expect_identical(ro_file(b, id), ro_file(p, id), label = id)
    expect_identical(prog(b, id), prog(p, id), label = id)
    expect_identical(ro_toc_set(b, id), set, label = id)
  }
  id <- "T-14-1-1"
  d <- .adata_rows(p, id)
  b <- set_ard_rows(ro_none(p, id), "analysis_data", id, d)
  expect_identical(prog(b, id), prog(p, id))
  # taken off in the data, put back in the list, and the other way round
  b <- set_report_population(ro_none(p, id), id, "SAF")
  expect_identical(prog(b, id), prog(p, id))
  b <- set_ard_rows(set_report_population(p, id, NA), "analysis_data", id, d)
  expect_identical(prog(b, id), prog(p, id))
  # its records of all subjects are named, not kept to the set in silence
  d2 <- rbind(.adata_rows(p, id), .adata_rows(p, id))
  d2$data_id[2L] <- "adae_all"
  d2$from[2L] <- "ADAE"
  d2$population_id[2L] <- NA
  q <- set_ard_rows(p, "analysis_data", id, d2)
  b <- set_report_population(set_report_population(q, id, NA), id, "SAF")
  expect_identical(attr(b, "left"), "adae_all")
})

test_that("a template's report and a listing, their set to none and back", {
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  p <- s$planner
  prog <- function(p, id) paste(program_code(p, id), collapse = "\n")
  for (id in c("14.3.1.2", "16.2.1")) {
    set <- report_population(p, id)
    expect_false(is.na(set), label = id)
    b <- set_report_population(set_report_population(p, id, NA), id, set)
    expect_identical(prog(b, id), prog(p, id), label = id)
    expect_identical(report_population(b, id), set, label = id)
  }
  x <- suppressMessages(.create_sample01(run = FALSE))$planner
  id <- "L-16-2-7"
  set <- report_population(x, id)
  none <- set_report_population(x, id, NA)
  expect_identical(report_population(none, id), NA_character_)
  b <- set_report_population(none, id, set)
  expect_identical(prog(b, id), prog(x, id))
  # (no data made beside its own)
  expect_length(attr(b, "made"), 0L)
  expect_identical(ro_file(b, id), ro_file(x, id))
})

test_that("a template that needs a set refuses none at once, with the reason", {
  local_home()
  ja <- function(e) .error_text(e, function(x) tr(x, "ja"))
  p <- suppressMessages(tflplanner::create_sample_study(run = FALSE))$planner
  x <- suppressMessages(.create_sample01(run = FALSE))$planner
  for (id in c("14.1.2", "14.2.2.1")) {
    e <- expect_error(set_report_population(p, id, NA), "needs an analysis set", class = "tflplanner_said")
    expect_match(ja(e), id, fixed = TRUE)
    expect_false(grepl("needs an", ja(e), fixed = TRUE))
  }
  expect_error(set_report_population(x, "F-14-2-3", NA), "needs an analysis set", class = "tflplanner_said")
  # none is the template's default: taken where the study has it, else refused
  e <- expect_error(set_report_population(x, "F-14-2-4", NA), "takes the analysis set FAS", class = "tflplanner_said")
  expect_match(ja(e), "FAS", fixed = TRUE)
  expect_identical(report_population(set_report_population(p, "14.2.3.1", NA), "14.2.3.1"), "FAS")
  # several at once: one refused, none written
  expect_error(set_report_population(p, c("14.3.1.2", "14.1.2"), NA), "One report at a time")
})

test_that("a set to none and back in the list: the ARD's counts are the set's", {
  skip_on_cran()
  p <- ro_study()
  s <- open_study("SAMPLE-01")
  id <- "T-14-1-5"
  # (the safety set leaves out the screen failures the table has a column for)
  p <- set_report_population(p, id, "SAF")
  n <- function(p) {
    s$planner <- p
    r <- run_ard(suppressMessages(save_study(s)), id)
    expect_null(r$error)
    v <- r$ard[r$ard$stat_name %in% c("n", "N"), c("analysis_id", "variable", "stat_name", "stat")]
    lapply(v, function(z) unname(vapply(z, function(e) format(e[[1L]]), "")))
  }
  set <- report_population(p, id)
  was <- n(p)
  none <- set_report_population(p, id, NA)
  expect_false(identical(n(none), was))
  expect_identical(n(set_report_population(none, id, set)), was)
})

test_that("a refused none on the screen: the reason, and the field keeps the set", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  said <- character()
  local_mocked_bindings(showNotification = function(ui, ..., type = "default") {
    said <<- c(said, paste(type, as.character(ui)))
    invisible("id")
  }, .package = "shiny")
  suppressMessages(suppressWarnings(shiny::testServer(server_for(s$meta$study_id), {
    session$setInputs(nav = "make", step = "ard", target = "14.1.2")
    rv <- session$userData$rv
    was <- report_population(rv$p, "14.1.2")
    session$setInputs(ard_report_pop_pick_by = list(report = "14.1.2", value = ""))
    expect_identical(report_population(rv$p, "14.1.2"), was)
    expect_match(as.character(output$ard_report_pop$html), sprintf("value=\"%s\" selected", was), fixed = TRUE)
    # none on a template with a default set: the field shows the default
    session$setInputs(target = "14.3.1.2")
    session$setInputs(ard_report_pop_pick_by = list(report = "14.3.1.2", value = "FAS"))
    expect_identical(report_population(rv$p, "14.3.1.2"), "FAS")
    session$setInputs(ard_report_pop_pick_by = list(report = "14.3.1.2", value = ""))
    expect_identical(report_population(rv$p, "14.3.1.2"), "SAF")
    expect_match(as.character(output$ard_report_pop$html), "value=\"SAF\" selected", fixed = TRUE)
  })))
  expect_match(said, "error.*(needs an analysis set)", all = FALSE)
})

test_that("more than one data with the report's set: none is refused, nothing changed", {
  p <- ro_study()
  id <- "T-14-1-1"
  more <- function(from, name) {
    d <- .adata_rows(p, id)
    d <- rbind(d, d[1L, ])
    d$data_id[nrow(d)] <- name
    d$from[nrow(d)] <- from
    set_ard_rows(p, "analysis_data", id, d)
  }
  for (q in list(more("ADSL", "adsl_two"), more("ADAE", "adae_two"))) {
    d <- .adata_rows(q, id)
    expect_identical(d$population_id, c("SAF", "SAF"))
    e <- expect_error(set_report_population(q, id, NA), paste0("more than one place (", paste(d$data_id, collapse = ", ")),
                      fixed = TRUE, class = "tflplanner_said")
    said <- .error_text(e, function(x) tr(x, "ja"))
    expect_match(said, d$data_id[2L], fixed = TRUE)
    expect_false(grepl("more than one", said, fixed = TRUE))
    # another set moves both, and back is the start
    b <- set_report_population(q, id, "ENR")
    expect_identical(.adata_rows(b, id)$population_id, c("ENR", "ENR"))
    b <- set_report_population(b, id, "SAF")
    expect_identical(ro_file(b, id), ro_file(q, id))
    # with one taken off in its own form, none is free again
    d$population_id[2L] <- NA
    q <- set_ard_rows(q, "analysis_data", id, d)
    b <- set_report_population(set_report_population(q, id, NA), id, "SAF")
    expect_identical(.adata_rows(b, id)$population_id, c("SAF", NA))
  }
})

test_that("analyses that name the report's set themselves are counted with its data", {
  p <- ro_study()
  id <- "T-14-1-1"
  a <- ard_rows(p, "analyses", id)
  k <- which(a$analysis_id != "BIGN")[1L]
  with_own <- function(p, col, set) {
    a[[col]][k] <- set
    if (col == "population_id") a$data[k] <- NA
    if (col == "population_id") a$dataset[k] <- "ADSL"
    set_ard_rows(p, "analyses", id, a)
  }
  own <- function(q, col) ard_rows(q, "analyses", id)[[col]][k]
  for (col in c("population_id", "denominator")) {
    q <- with_own(p, col, "SAF")
    # none: two places have the set, both named
    expect_error(set_report_population(q, id, NA), paste0("(adsl_saf, ", a$analysis_id[k], ")"), fixed = TRUE,
                 class = "tflplanner_said")
    # another set, and back: both move
    b <- set_report_population(q, id, "ENR")
    expect_identical(own(b, col), "ENR")
    expect_identical(.adata_rows(b, id)$population_id, "ENR")
    b <- set_report_population(b, id, "SAF")
    expect_identical(ro_file(b, id), ro_file(q, id), label = col)
    # one of another set on purpose: it stays, and is named when the report gets its set
    q <- with_own(p, col, "ENR")
    b <- set_report_population(set_report_population(q, id, NA), id, "SAF")
    expect_identical(own(b, col), "ENR")
    expect_identical(attr(b, "left"), a$analysis_id[k])
    expect_identical(ro_file(b, id), ro_file(q, id), label = col)
  }
  # no data of its own, every analysis of the safety set: another set moves all
  b <- a
  b$data <- b$denominator <- NA
  b$dataset <- "ADSL"
  b$population_id <- "SAF"
  q <- set_ard_rows(set_ard_rows(p, "analyses", id, b), "analysis_data", id, .adata_rows(p, id)[0L, ])
  q <- set_report_population(q, id, "ENR")
  expect_identical(report_population(q, id), "ENR")
  expect_true(all(ard_rows(q, "analyses", id)$population_id %in% "ENR"))
})

test_that("none and back with two subjects' data: the set goes on BIGN's alone, another's set is never changed", {
  p <- ro_study()
  id <- "T-14-1-1"
  two <- function(set) {
    d <- .adata_rows(p, id)
    d <- rbind(d, d[1L, ])
    d$data_id[nrow(d)] <- "adsl_all"
    d$population_id[nrow(d)] <- set
    set_ard_rows(p, "analysis_data", id, d)
  }
  sets <- function(q) {
    d <- .adata_rows(q, id)
    stats::setNames(d$population_id, d$data_id)
  }
  # one left without a set on purpose: it stays so, and is named
  q <- two(NA)
  b <- set_report_population(set_report_population(q, id, NA), id, "SAF")
  expect_identical(sets(b), sets(q))
  expect_identical(attr(b, "left"), "adsl_all")
  f <- tempfile(fileext = ".csv")
  writeLines(c("No.,Kind,Title", paste0(id, ",Table,Demographics")), f)
  toc <- tflspec::tfl_read_toc(f, map = c(output_id = "No.", type = "Kind", title = "Title"))
  none <- set_report_population(q, id, NA)
  b <- toc_apply(none, toc, toc_changes(none, toc), populations = stats::setNames("SAF", id))
  expect_identical(attr(b, "left"), paste0(id, ": adsl_all"))
  expect_identical(ro_file(b, id), ro_file(q, id))
  # one of another set: "none" is refused, nothing changed; another set moves the report's alone
  q <- two("ENR")
  e <- expect_error(set_report_population(q, id, NA), "adsl_all: ENR", class = "tflplanner_said")
  ja <- .error_text(e, function(x) tr(x, "ja"))
  expect_match(ja, "adsl_all: ENR", fixed = TRUE)
  expect_false(grepl("another analysis set", ja, fixed = TRUE))
  b <- set_report_population(q, id, "SCRF")
  expect_identical(sets(b)[["adsl_all"]], "ENR")
  expect_identical(report_population(b, id), "SCRF")
  # no BIGN to say which: asked for, not guessed
  q <- ro_none(two(NA), id)
  a <- ard_rows(q, "analyses", id)
  q <- set_ard_rows(q, "analyses", id, a[a$analysis_id != "BIGN", ])
  expect_error(set_report_population(q, id, "SAF"), "several data of all subjects", class = "tflplanner_said")
})
