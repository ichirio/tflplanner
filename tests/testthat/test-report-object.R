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
