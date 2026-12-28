# A report that adds processing, written in the app: the cases of tflspec's
# inst/validation/added-processing/cases.yml, each by the screen's forms
# (shiny::testServer(): the inputs a browser sends) and by the sheet
# (set_ard_rows(), what a grid's edit calls).

ap_kind <- function(id) c(T = "table", L = "listing", F = "figure")[[substr(id, 1L, 1L)]]

# a case's report as its file says it
ap_output <- function(case) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("spec_version: 3", paste("id:", case$id), paste("kind:", ap_kind(case$id)), paste("label:", case$id), case$report), f)
  tflspec::tfl_read_output(f)
}
# its parts: the data rows, analyses and content it writes itself
# (a listing's `data:` is read as the row it prints and its ARD's rows)
ap_parts <- function(o) list(data = .dcard_own(o) %||% o$ard$analysis_data %||% list(), analyses = o$ard$analyses %||% list(),
                             content = o$content)
# the report before anything is added: its template with its arguments
ap_base <- function(o) {
  o$data <- o$ard <- NULL
  o["content"] <- list(NULL)
  o
}

ap_text <- function(v) if (is.null(v)) NULL else if (is.list(v) && !is.object(v)) vapply(v, function(x) as.character(unlist(x))[1L], "") else as.character(unclass(v))

# ---- by the forms ------------------------------------------------------------

# the inputs of a drawn form sent as the page sends them
ap_html <- function(x) tryCatch(paste(as.character(x$html), collapse = ""), error = function(e) "")
ap_echo <- function(session, h, re) {
  ids <- unique(sub('^id="(.*)"$', "\\1", regmatches(h, gregexpr(paste0('id="', re, '"'), h))[[1L]]))
  inp <- list()
  for (i in ids) {
    v <- sent_value(h, i)
    if (!is.null(v)) inp[i] <- list(v)
  }
  if (length(inp)) do.call(session$setInputs, inp)
  invisible(names(inp))
}
ap_set <- function(session, id, v) do.call(session$setInputs, stats::setNames(list(v), id))

# a first-level listing's own form (the data it reads: dataset, condition, order; the columns' grid): the rows of the
# case that it has fields for; what it has none for is returned (the subjects row is the report's set; derive and
# then are the data step's rework, in R)
ap_form_listing <- function(session, output, o, w) {
  printed <- Filter(function(r) !is.null(r$from) && is.null(r$population), w$data)[[1L]]
  h <- paste(ap_html(output$lf_data_form), ap_html(output$lf_form))
  n <- sub("^lf([0-9]+)_dataset$", "\\1", regmatches(h, regexpr("lf[0-9]+_dataset", h)))
  ap_echo(session, h, "lf[0-9]+_[a-z_]*")
  f <- function(x) paste0("lf", n, "_", x)
  ap_set(session, f("dataset"), printed$from)
  if (!is.null(printed$where)) ap_set(session, f("where"), ap_text(printed$where))
  if (!is.null(printed$arrange)) ap_set(session, f("sort"), paste(ap_text(printed$arrange), collapse = " | "))
  session$elapse(1000)
  c(if (length(setdiff(names(printed), c("id", "from", "where", "arrange")))) paste0(printed$id, ": ", paste(setdiff(names(printed), c("id", "from", "where", "arrange")), collapse = ",")))
}

# a first-level listing's columns typed in its columns' grid (the input the page sends, what the grid's edit calls)
ap_form_columns <- function(session, output, cols) {
  w <- jsonlite::fromJSON(output$hot_lf_cols, simplifyVector = FALSE)$x
  hdr <- unlist(w$colHeaders)
  cls <- unlist(w$rColClasses)
  cell <- function(v, k) if (identical(unname(cls[k]), "numeric")) suppressWarnings(as.numeric(v)) else v
  data <- lapply(seq_along(cols), function(i) {
    lapply(seq_along(hdr), function(k) {
      v <- cols[[i]]$args[[hdr[k]]]
      if (is.null(v)) NULL else cell(paste(ap_text(v), collapse = " | "), k)
    })
  })
  ch <- list()
  for (i in seq_along(cols)) for (k in seq_along(hdr)) if (!is.null(data[[i]][[k]])) ch[[length(ch) + 1L]] <- list(i - 1L, hdr[k], "", data[[i]][[k]])
  session$setInputs(hot_lf_cols = list(
    data = data, changes = list(event = "afterChange", changes = ch),
    params = list(planner_key = w$planner_key, rClass = "data.frame", rColHeaders = as.list(hdr),
                  rColClasses = w$rColClasses, rDataDim = list(length(data), length(hdr)))))
  session$elapse(500)
  invisible()
}

# a data row in step 1's form (a report of level 1); what it has no field for: returned
ap_form_row <- function(session, output, r, n) {
  session$setInputs(ard_adata_new = n)
  ap_echo(session, ap_html(output$adata_detail), "adata_[a-z_]*")
  if (!is.null(r$code)) {
    session$setInputs(adata_id = r$id, adata_from = r$from, adata_code = ap_text(r$code))
    return(character())
  }
  session$setInputs(adata_from = r$from)
  if (isTRUE(getOption("ap.leave_set"))) {
    h <- ap_html(output$adata_detail)
    cat("OFFERED SET of row", r$id, ": sent =", format(sent_value(h, "adata_pop")), "| shown =", format(shown_value(h, "adata_pop")), "\n")
  } else session$setInputs(adata_pop = if (is.null(r$population)) ".none" else paste0("pop:", r$population))
  if (identical(as.character(r$subjects_in), "none")) session$setInputs(adata_subj_on = FALSE) else
    if (!is.null(r$subjects_in)) session$setInputs(adata_subj_on = TRUE, adata_subj = as.character(r$subjects_in))
  session$setInputs(adata_id = r$id)
  if (!is.null(r$where)) {
    session$setInputs(`adata_cond-to_raw` = n)
    session$setInputs(`adata_cond-raw` = ap_text(r$where))
    session$elapse(1000)
  }
  if (!is.null(r$derive)) {
    d <- r$derive
    session$setInputs(adata_derive = if (is.list(d)) paste(names(d), "=", ap_text(d), collapse = " | ") else ap_text(d))
    session$elapse(500)
  }
  setdiff(names(r), c("id", "from", "population", "subjects_in", "where", "derive", "code"))
}
# an analysis in step 2's form
ap_form_analysis <- function(session, output, a, n) {
  session$setInputs(step = "ard", ard_an_new = n)
  session$elapse(300)
  st <- function(x) paste0("st", session$userData$st_env$n, "_", x)
  echo <- function() for (o in c("ard_stat_ui", "ard_an_vars", "ard_an_args", "ard_stat_part")) {
    ap_echo(session, ap_html(output[[o]]), paste0("st", session$userData$st_env$n, "_[A-Za-z_0-9.]*"))
  }
  echo()
  ap_set(session, st("fn_pick"), as.character(a$method))
  session$elapse(300)
  echo()
  ap_set(session, st("data"), paste0("@", a$data))
  echo()
  ap_set(session, st("id"), a$id)
  if (!is.null(a$variables)) ap_set(session, st("vars"), ap_text(a$variables))
  ap_set(session, st("by"), if (length(a$by) && !inherits(a$by, "tfl_unset")) ap_text(a$by))
  if (!is.null(a$denominator)) ap_set(session, st("den"), as.character(a$denominator))
  if (!is.null(a$where)) ap_set(session, st("where"), ap_text(a$where))
  if (!is.null(a$statistics)) ap_set(session, st("pick"), ap_text(a$statistics))
  if (!is.null(a$code)) ap_set(session, st("code"), ap_text(a$code))
  session$elapse(300)
  setdiff(names(a), c("id", "method", "data", "variables", "by", "denominator", "where", "statistics", "code", "type"))
}
# a data row in the data step's cards of a report of level 2 or 3
ap_card_row <- function(session, output, r, own) {
  defs <- .dcard_defs()
  card <- function() {
    h <- ap_html(output$tpl_card_data)
    session$flushReact()
    ids <- unique(regmatches(h, gregexpr('id="tpl_dc[0-9]+__id"', h))[[1L]])
    ids <- sub('^id="(.*)__id"$', "\\1", ids)
    stats::setNames(ids, vapply(ids, function(i) shown_value(h, paste0(i, "__id")) %||% "", ""))
  }
  # (a card the page has drawn already is not sent again: the cards seen are kept for the report)
  seen <- session$userData$ap_cards <- session$userData$ap_cards %||% new.env()
  rid <- shiny::isolate(session$userData$current())
  c0 <- card()
  if (length(c0)) seen[[rid]] <- c0 else c0 <- seen[[rid]] %||% c0
  if (r$id %in% names(c0)) cid <- c0[[r$id]] else {
    k <- .dcard_kinds(defs)
    ap_set(session, if ("records" %in% k) "tpl_dc_add__records" else "tpl_dc_add", stats::runif(1L))
    c1 <- card()
    cid <- unname(c1[!c1 %in% c0])[1L]
    if (is.na(cid)) return("the row (no card came)")
    ap_set(session, paste0(cid, "__id"), r$id)
    seen[[rid]] <- c(c0, stats::setNames(cid, r$id))
    card()
  }
  no <- character()
  for (k in setdiff(names(r), "id")) {
    def <- .arg_def(defs, k)
    v <- r[[k]]
    # (`derive:` is read as one line, `NAME = value | ...`: typed as its rows)
    if (k == "derive" && is.character(v) && is.null(names(v))) {
      w <- tflspec::.split_bar(as.character(unclass(v)))
      v <- stats::setNames(lapply(sub("^[^=]*= *", "", w), tflspec::tfl_r), trimws(sub("=.*$", "", w)))
    }
    x <- if (identical(.def_input(def), "table")) {
      sp <- .tbl_spec(def$type, def, value = v)
      if (is.null(sp) || !.tbl_holds(sp, v)) NULL else .tbl_state(sp, v)
    } else ap_text(v)
    if (is.null(x)) {
      no <- c(no, k)
      next
    }
    ap_set(session, paste0(cid, "__", k), if (is.list(x)) jsonlite::toJSON(x, auto_unbox = FALSE) else x)
    card()
  }
  no
}

# ---- by the sheet ------------------------------------------------------------

ap_cell <- function(v, key) {
  if (is.null(v)) return(NA_character_)
  if (inherits(v, "tfl_unset")) return("!unset")
  if (inherits(v, "tfl_r")) return(as.character(unclass(v)))
  if (is.list(v) && !is.null(names(v))) return(paste(names(v), "=", ap_text(v), collapse = " | "))
  paste(ap_text(v), collapse = " | ")
}
ap_rows_of <- function(items, sheet) {
  cn <- c(id = if (sheet == "analysis_data") "data_id" else "analysis_id", population = "population_id")
  rows <- lapply(items, function(r) {
    x <- lapply(stats::setNames(nm = names(r)), function(k) ap_cell(r[[k]], k))
    names(x) <- ifelse(names(x) %in% names(cn), cn[names(x)], names(x))
    as.data.frame(x, stringsAsFactors = FALSE, optional = TRUE)
  })
  k <- unique(unlist(lapply(rows, names)))
  do.call(rbind, lapply(rows, function(d) {
    for (n in setdiff(k, names(d))) d[[n]] <- NA_character_
    d[k]
  }))
}
ap_sheet <- function(p, id, parts) {
  if (length(parts$data)) p <- set_ard_rows(p, "analysis_data", id, ap_rows_of(parts$data, "analysis_data"))
  if (length(parts$analyses)) p <- set_ard_rows(p, "analyses", id, ap_rows_of(parts$analyses, "analyses"))
  p
}

# the content by its cards' own write (.builder_item_write(), what the content step's cards call), or as own R
ap_content <- function(p, id, content) {
  if (is.null(content)) return(p)
  if (inherits(content, "tfl_r")) return(set_step_code(p, id, "content", as.character(unclass(content))))
  for (it in content) p <- .builder_item_write(p, id, as.character(it$fn), it$args)
  p
}

# ---- the programs ------------------------------------------------------------

# The programs the app wrote for the reports `ids` of study `s`, each report's
# ARD program, then its own, run by an R of their own from the study folder:
# its ARD, its content (a figure) and its RTF's rows; or what stopped
ap_run <- function(s, ids) {
  f <- file.path(s$path, "ap_run.R")
  # (one R for each report: the study's setup keeps state in an R)
  writeLines(c(
    "id <- commandArgs(TRUE)[1L]",
    # (the plot as the program places it, kept: an rtfplot has its picture only)
    "rtfplot <- function(p, ...) { drawn <<- p; rtfreporter::rtfplot(p, ...) }",
    paste(c("legend_of <-", deparse(ap_legend)), collapse = "\n"),
    "drawn <- NULL",
    "e <- new.env(parent = globalenv())",
    "r <- tryCatch({",
    "  for (f in file.path('programs', c('ard', 'tfl'), paste0(id, '.R'))) if (file.exists(f)) suppressMessages(suppressWarnings(sys.source(f, e)))",
    "  list(content = drawn, legend = legend_of(drawn))",
    "}, error = function(err) list(error = conditionMessage(err)))",
    "saveRDS(r, paste0('ap_', id, '.rds'))"), f)
  withr::local_envvar(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  outs <- lapply(stats::setNames(nm = ids), function(id) {
    unlink(file.path(s$path, paste0("ap_", id, ".rds")))
    processx::run(file.path(R.home("bin"), "Rscript"), c(basename(f), id), wd = s$path, error_on_status = FALSE,
                  stderr_to_stdout = TRUE)$stdout
  })
  lapply(stats::setNames(nm = ids), function(id) {
    if (!file.exists(file.path(s$path, "programs", "tfl", paste0(id, ".R")))) return(list(error = "no program written"))
    g <- file.path(s$path, paste0("ap_", id, ".rds"))
    r <- if (file.exists(g)) readRDS(g) else list(error = utils::tail(strsplit(outs[[id]], "\n")[[1L]], 5L))
    a <- file.path(s$path, .report_ard_rel(id))
    if (file.exists(a)) r$ard <- readRDS(a)
    r$rows <- ap_rows(list.files(file.path(s$path, "output"), paste0("^", id, "[.]rtf$"), recursive = TRUE, full.names = TRUE)[1L])
    r
  })
}

# The study of the cases: tflspec's sample data, ten treated subjects outside SAF
ap_app_study <- function(sid = "ADD-1") {
  s <- suppressMessages(create_study(sid, series = "tflspec_v1")); d <- file.path(s$path, "data", "adam"); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  chr <- function(x) { for (n in names(x)) if (is.factor(x[[n]])) x[[n]] <- as.character(x[[n]]); x }
  adam <- lapply(setNames(nm = c("adsl","adae","adtte","advs")), function(x) chr(as.data.frame(getExportedValue("tflspec", x))))
  adam$adsl$SAFFL[which(adam$adsl$SAFFL == "Y")[seq(1L, by = 9L, length.out = 10L)]] <- "N"
  for (x in names(adam)) haven::write_xpt(adam[[x]], file.path(d, paste0(x, ".xpt")))
  p <- s$planner
  p <- set_ard_rows(p, "datasets", "", data.frame(dataset = toupper(names(adam)), path = file.path("data/adam", paste0(names(adam), ".xpt"))))
  p <- set_ard_rows(p, "populations", "", data.frame(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\"", label = "Safety Analysis Set"))
  s$planner <- p; s <- suppressMessages(save_study(s)); adam$saf <- adam$adsl[adam$adsl$SAFFL == "Y", ]
  list(s = s, adam = adam)
}
