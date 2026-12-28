# The cases of a report that adds processing, entered by the app's forms
# (shiny::testServer(): the inputs a browser sends), saved by the Save input,
# the study opened again, the app's programs run, the numbers against plain R.

ap_cases_all <- function() {
  f <- system.file("validation", "added-processing", "cases.yml", package = "tflspec")
  testthat::skip_if(!nzchar(f), "this tflspec has no cases of added processing")
  x <- yaml::read_yaml(f)$cases
  stats::setNames(x, vapply(x, `[[`, "", "id"))
}

# the report's file as text, content left aside (a form run writes none)
ap_file_text <- function(o, content = FALSE) {
  if (!content && !is.null(o)) o["content"] <- list(NULL)
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  tflspec::tfl_write_output(o, f)
  readLines(f)
}
ap_diff <- function(want, got) {
  a <- tempfile()
  b <- tempfile()
  on.exit(unlink(c(a, b)))
  writeLines(want, a)
  writeLines(got, b)
  d <- suppressWarnings(system2("diff", c("-U0", a, b), stdout = TRUE))
  if (length(d)) d[-(1:2)] else character()
}

# template arguments that name a row the case adds (an event's `data:`, the heads' data): typed after the row
ap_late_args <- function(o) {
  new <- vapply(Filter(function(r) !is.null(r$from), ap_parts(o)$data), function(r) as.character(r$id), "")
  a <- o$template$args
  Filter(function(k) any(as.character(unlist(a[[k]])) %in% new), names(a))
}
ap_early <- function(o) {
  late <- ap_late_args(o)
  new <- vapply(Filter(function(r) !is.null(r$from), ap_parts(o)$data), function(r) as.character(r$id), "")
  for (k in late) {
    v <- o$template$args[[k]]
    # (rows of a table keep what the Add dialog asks: the row, not its data)
    o$template$args[[k]] <- if (is.list(v) && is.null(names(v)) && all(vapply(v, is.list, NA))) {
      lapply(v, function(r) {
        if (isTRUE(as.character(unlist(r$data))[1L] %in% new)) r$data <- NULL
        r
      })
    }
  }
  o
}
# a template argument in its card, as the page sends it
ap_tpl_arg <- function(session, rid, k, v) {
  tp <- .tpl_of(shiny::isolate(session$userData$rv$p), rid)
  prm <- .tpl_params(tp$name)[[k]]
  type <- .tpl_type(prm, character())
  x <- if (identical(type, "table")) {
    sp <- .tbl_spec(prm$def$type, prm$def, value = v)
    if (is.null(sp) || !.tbl_holds(sp, v)) return(FALSE)
    jsonlite::toJSON(.tbl_state(sp, v), auto_unbox = FALSE)
  } else ap_text(v)
  ap_set(session, paste0("tpl_", .tpl_id_part(tp$name), "__", .tpl_id_part(k)), x)
  TRUE
}

# Drive `cases` (named list) through the forms; returns per case: what the forms had no field for,
# the file's difference to the case, and the numbers of the programs against plain R.
ap_drive <- function(cases, log = NULL, content = TRUE) {
  say <- function(...) if (!is.null(log)) cat(..., "\n", file = log, append = TRUE)
  z <- ap_app_study()
  s <- z$s
  O <- lapply(cases, ap_output)
  for (id in names(cases)) s$planner <- .spec_add_output(s$planner, ap_base(ap_early(O[[id]])), label = id, population = "SAF")
  s <- suppressMessages(save_study(s))
  nofield <- new.env()
  rens <- new.env()
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    k <- 0L
    for (id in names(cases)) {
      w <- ap_parts(O[[id]])
      no <- character()
      L1 <- is.null(.tpl_of(rv$p, id))
      t1 <- Sys.time()
      r <- tryCatch({
        open_report(session, id, nav = "make", step = "data")
        session$elapse(200)
        if (L1 && ap_kind(id) == "listing") {
          e <- ap_form_listing(session, output, O[[id]], w)
          no <- c(no, e)
        } else if (L1) {
          ren <- if (ap_kind(id) != "table") new.env()
          rens[[id]] <- ren
          for (d in w$data) {
            k <- k + 1L
            e <- ap_form_row(session, output, d, k, ren = ren, first = identical(d, w$data[[1L]]))
            if (length(e)) no <- c(no, paste0(d$id, ": ", paste(e, collapse = ",")))
          }
          for (a in w$analyses) {
            k <- k + 1L
            e <- ap_form_analysis(session, output, a, k)
            if (length(e)) no <- c(no, paste0(a$id, ": ", paste(e, collapse = ",")))
          }
        } else {
          tpl_reopen(session, id)
          for (d in w$data) {
            e <- ap_card_row(session, output, d)
            if (length(e)) no <- c(no, paste0(d$id, ": ", paste(e, collapse = ",")))
          }
          for (k in ap_late_args(O[[id]])) if (!isTRUE(ap_tpl_arg(session, id, k, O[[id]]$template$args[[k]]))) no <- c(no, paste("template argument", k))
          if (length(w$analyses)) no <- c(no, "analyses: no place on the screen")
        }
        # the content (the cards' own write: no form of it is driven here), before Save as the page is used
        if (content && !is.null(w$content) ) rv$p <- ap_content(rv$p, id, w$content)
        NULL
      }, error = function(e) conditionMessage(e))
      if (!is.null(r)) no <- c(no, paste("STOPPED:", r))
      nofield[[id]] <- no
      say(id, sprintf("%.0fs", as.numeric(Sys.time() - t1, units = "secs")), "no field/stop:", paste(no, collapse = "; "))
    }
    session$setInputs(save = 1L)
    # (a report whose program would stop, as one with data rows and no content yet: the app asks first; Save anyway)
    session$setInputs(save_stops_ok = 1L)
    session$flushReact()
  })
  # opened again: what the file says
  s2 <- open_study(s$meta$study_id)
  diff0 <- lapply(stats::setNames(nm = names(cases)), function(id) ap_diff(ap_file_text(O[[id]]), ap_file_text(s2$planner$spec$outputs[[id]])))
  # what the form has no field for (a first-level report's `then:`, `arrange:`, `join:`, `levels:`): the
  # sheet of its rows takes it, as a grid edit does; said in `by_sheet`
  by_sheet <- list()
  for (id in names(cases)) {
    left <- nofield[[id]][grepl("^[A-Za-z_0-9]+: ", nofield[[id]]) & !grepl("^analyses:", nofield[[id]])]
    # (a first-level listing's form is its own, with no rows to write again: what it lacks stays missing)
    if (!length(left) || !is.null(.tpl_of(s2$planner, id)) || ap_kind(id) == "listing") next
    w <- ap_parts(O[[id]])
    # (the first row kept the id the form suggested: the same in the rows written again)
    w$data <- lapply(w$data, function(r) {
      if (!is.null(rens[[id]][[r$id]])) r$id <- rens[[id]][[r$id]]
      if (!is.null(r$subjects_in) && !is.null(rens[[id]][[as.character(r$subjects_in)]])) r$subjects_in <- rens[[id]][[as.character(r$subjects_in)]]
      r
    })
    lid <- sub(": .*$", "", left)
    if (any(lid %in% vapply(w$data, function(r) as.character(r$id), ""))) s2$planner <- set_ard_rows(s2$planner, "analysis_data", id, ap_rows_of(w$data, "analysis_data"))
    if (any(lid %in% vapply(w$analyses, function(r) as.character(r$id), ""))) s2$planner <- set_ard_rows(s2$planner, "analyses", id, ap_rows_of(w$analyses, "analyses"))
    by_sheet[[id]] <- sub("^[^:]*: ", "", left)
  }
  if (length(by_sheet)) {
    s2 <- suppressMessages(save_study(s2))
    s2 <- open_study(s$meta$study_id)
  }
  got <- ap_run(s2, names(cases))
  keep <- Sys.getenv("AP_KEEP", "")
  if (nzchar(keep)) file.copy(s2$path, keep, recursive = TRUE)
  lapply(stats::setNames(nm = names(cases)), function(id) {
    x <- cases[[id]]
    fo <- s2$planner$spec$outputs[[id]]
    is <- tryCatch(ap_read(x, got[[id]]), error = function(e) paste("read failed:", conditionMessage(e)))
    want <- ap_plain(x, z$adam)
    list(nofield = nofield[[id]], diff_forms = diff0[[id]], by_sheet = by_sheet[[id]], diff = ap_diff(ap_file_text(O[[id]]), ap_file_text(fo)),
         same = isTRUE(tryCatch(ap_same(is, want), error = function(e) FALSE)), is = is, want = want, run = got[[id]]$error)
  })
}
