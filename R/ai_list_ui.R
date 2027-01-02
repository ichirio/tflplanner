# The AI drafts tab's step 4, the list (tflplanner::tfl_ai_outputs()): every
# report the AI was asked for, its draft (ai/spec/outputs) and whether it
# is adopted into the study (spec/outputs).  A row's RTF opens from here;
# the reports ticked -- at first the drafts new to the study or newer than
# its report -- are adopted (copied, tflplanner::tfl_ai_adopt()).  One
# confirmation lists them: the ones the study has already are overwritten
# only by their own button, beside the warning of what may be lost, with
# what changes (tfl_ai_adopted_diff()).  The study is read again, so the
# adopted reports are on the Report list.
# Design: _archive/ai-list-corrections-tab-design-2026-10-26.md.

# The list as the table shows it (NULL: no study, or tflspec cannot list)
.ai_list <- function(dir) {
  if (is.null(dir) || !dir.exists(dir)) return(NULL)
  d <- tryCatch(suppressWarnings(tfl_ai_outputs(dir)), error = function(e) NULL)
  if (!is.data.frame(d)) return(NULL)
  for (k in c("output_id", "title", "population", "split", "status", "adopted", "rtf", "problem",
              "questions", "file", "toc_id", "request")) {
    if (is.null(d[[k]])) d[[k]] <- rep(NA_character_, nrow(d))
  }
  # (the draft's state, 6-5-1-8: one function, the copy's too.  A draft that
  # reads is WARNING at worst -- an error finding of the check does not stop
  # its copy; one that does not read is ERROR, not copied; one whose R calls
  # a function a draft may not is not adoptable, the function and the place
  # its problem when the check gave it none, 6-1-6-3)
  d$refused <- rep(NA_character_, nrow(d))
  d$noprog <- rep(FALSE, nrow(d))
  has <- which(!is.na(d$file) & nzchar(d$file))
  if (length(has)) {
    stt <- tryCatch(.ai_draft_state(dir, .ai_area(dir) %||% tflspec::.study_path("outputs"), d$output_id[has]),
                    error = function(e) NULL)
    if (is.data.frame(stt)) {
      # (a finding that still stops a program: WARNING says so, 6-5-1-8)
      d$noprog[has] <- d$status[has] %in% "error" & stt$state %in% "reads"
      d$status[has] <- .ai_shown_level(d$status[has], stt$state)
      bad <- has[stt$kind %in% "unreadable"]
      d$status[bad] <- "error"
      if (length(bad) && any(is.na(d$problem[bad]))) {
        why <- stt$why[stt$kind %in% "unreadable"]
        d$problem[bad] <- ifelse(is.na(d$problem[bad]), why, d$problem[bad])
      }
      rf <- stt$kind %in% "refused"
      hit <- has[rf]
      d$refused[hit] <- stt$why[rf]
      # (a report the collection marked error says the collection's problem)
      say <- is.na(d$problem[hit]) & !as.character(d$status[hit]) %in% "error"
      d$problem[hit[say]] <- stt$why[rf][say]
    }
  }
  d$rtf <- .ai_list_rtf(dir, d$output_id, d$rtf)
  d
}

# Each report's RTF as step 4 opens it (#1185): the latest official run's
# (runs/<id>/output/tfl, .latest_ok(): the one reader of the runs), else
# the agent's build's (ai/built.csv, output/tfl) while that file is there;
# NA when neither is.  `rtf`: tfl_ai_outputs()'s, relative to the study.
# The run's file: the same relative path in the batch folder, else the
# report's own name there ({output_id}.rtf, the default file).
.ai_list_rtf <- function(dir, ids, rtf) {
  ids <- as.character(ids)
  rtf <- as.character(rtf)
  if (!length(ids)) return(rtf)
  ok <- tryCatch(.latest_ok(list(path = dir), ids), error = function(e) NULL)
  out <- rep(NA_character_, length(ids))
  for (i in seq_along(ids)) {
    b <- if (is.null(ok)) NA_character_ else ok$path[i]
    if (!is.na(b)) {
      cand <- c(if (!is.na(rtf[i]) && nzchar(rtf[i])) file.path(b, rtf[i]),
                file.path(b, "output", "tfl", paste0(ids[i], ".rtf")))
      cand <- cand[file.exists(cand)]
      if (length(cand)) {
        out[i] <- cand[1L]
        next
      }
    }
    if (!is.na(rtf[i]) && nzchar(rtf[i]) && file.exists(file.path(dir, rtf[i]))) out[i] <- rtf[i]
  }
  out
}

# A file opened by the OS (`opener`, the app's): NULL when it went, else
# why not -- the opener stopped or warned, or (Linux) there is no
# xdg-open to hand it to
.ai_open_file <- function(full, opener) {
  if (identical(opener, .external_browser) && .Platform$OS.type != "windows" &&
      !identical(Sys.info()[["sysname"]], "Darwin") &&
      !nzchar(Sys.which(Sys.getenv("R_BROWSER", "xdg-open")))) {
    return("no program to open it")
  }
  tryCatch({
    opener(full)
    NULL
  }, warning = function(w) conditionMessage(w), error = function(e) conditionMessage(e))
}

# What adopting the rows would do, or NULL when it cannot say: output_id,
# status (new / replace / same / no draft)
.ai_adopt_plan <- function(dir, ids) {
  p <- tryCatch(tfl_ai_adopt(dir, outputs = ids, dry_run = TRUE), error = function(e) NULL)
  if (!is.data.frame(p)) return(NULL)
  p
}

# The differences of the reports adopting replaces
# (tflplanner::tfl_ai_adopted_diff()), or NULL
.ai_adopt_diff <- function(dir, ids) {
  if (!length(ids)) return(NULL)
  each <- tryCatch(lapply(ids, function(id) tfl_ai_adopted_diff(dir, id)), error = function(e) NULL)
  d <- if (!is.null(each)) do.call(rbind, each)
  if (!is.data.frame(d) || !nrow(d)) return(NULL)
  same <- tryCatch(do.call(rbind, lapply(ids, function(id) .ai_diff_same(dir, id))), error = function(e) NULL)
  if (is.data.frame(same) && nrow(same)) attr(d, "same") <- same
  d
}

# The entries of a map the draft and the report agree on, where others of it
# differ (`cells`: only Mean (SD) differs, or rows were added or taken away):
# a list of only the changed ones reads as if the draft had no others.  A
# data frame (output_id, where = the map's path, names = its equal entries,
# one a line); no row when there is none.  Not a difference: it is not one
# of the table's rows.
.ai_diff_same <- function(dir, id) {
  d <- tfl_ai_adopted_diff(dir, id)
  a <- .ai_area(dir)
  out <- data.frame(output_id = character(), where = character(), names = character(),
                    stringsAsFactors = FALSE)
  if (!nrow(d) || is.null(a)) return(out)
  old <- .ai_yaml_paths(file.path(tflspec::.spec_dir(dir), "outputs", paste0(id, ".yml")))
  new <- .ai_yaml_paths(file.path(dir, a, paste0(id, ".yml")))
  both <- intersect(names(old), names(new))
  same <- both[old[both] == new[both]]
  parent <- function(x) sub("[.][^.]+$", "", x)
  par <- unique(parent(d$where[grepl("[.]", d$where)]))
  for (p in par) {
    k <- same[parent(same) == p & !grepl("[.]", substring(same, nchar(p) + 2L))]
    if (length(k)) {
      out[nrow(out) + 1L, ] <- list(id, p, paste(substring(k, nchar(p) + 2L), collapse = "\n"))
    }
  }
  out
}

# What the copy will add to the drafts, as the lines under step 4's
# differences (.ai_adopt_adds()); `t` the screen's translation
.ai_adds_lines <- function(adds, t = tr) {
  c(if (length(adds$widths)) sprintf(t("Column widths (the usual proportions, the draft has none): %s"), paste(adds$widths, collapse = ", ")),
    if (length(adds$overall)) sprintf(t("over_variables = TRUE for the overall row, which needs it: %s"), paste(adds$overall, collapse = ", ")))
}

# The line under the differences for one map: The other 3 rows are the same:
# "n", "Median", "Min, Max" (the names when they are up to five, else the
# count; one row, the singular); `t` the screen's translation.  The names are
# the map's own, a comma in one is part of it.
.ai_same_line <- function(where, names_text, t = tr) {
  k <- strsplit(names_text, "\n", fixed = TRUE)[[1L]]
  q <- vapply(k, function(x) sprintf(t("\"%s\""), x), "")
  say <- if (length(k) > 5L) sprintf(t("The other %d rows are the same"), length(k))
         else if (length(k) == 1L) sprintf(t("The other row is the same: %s"), q)
         else sprintf(t("The other %d rows are the same: %s"), length(k), paste(q, collapse = t(", ")))
  paste0(where, ": ", say)
}

#' @noRd
ai_list_panel <- function(ns, t) {
  bslib::nav_panel(
    .ai_step_title("4", t("Copy into the study"), "tfl_ai_adopt"), value = "list",
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-center mb-2",
      shiny::h6(class = "mb-0 me-auto", with_tip(
        paste0(t("The AI's reports"), " (tfl_ai_outputs)"),
        t("Every report the AI was asked for: its draft (ai/spec/outputs) and whether it is in the study (spec/outputs). Adopt (copy) puts the reports ticked on the study's Report list. At first only the drafts not adopted yet are ticked."))),
      shiny::uiOutput(ns("list_count"), inline = TRUE),
      .btn(ns("list_reread"), t("Read again"))),
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-center mb-2",
      .btn(ns("list_all"), t("Tick all")),
      .btn(ns("list_none"), t("Untick all")),
      .btn(ns("list_new"), t("Tick only those not in the study yet")),
      .btn(ns("list_newer"), t("Tick only the updated drafts")),
      .btn(ns("list_changed"), t("Tick only the changed ones")),
      shiny::uiOutput(ns("list_ticked"), inline = TRUE),
      .btn(ns("adopt"), paste0(t("Adopt (copy) the reports ticked into the study"), " (tfl_ai_adopt)"),
           class = "btn-sm btn-primary ms-auto")),
    # (the table within the window: its columns' widths fixed, a long text
    # cut to two lines -- .ai_clamp_cells())
    shiny::tags$style(shiny::HTML(
      "table.ai-list-fixed { table-layout: fixed; width: 100% !important; }
       table.ai-list-fixed td, table.ai-list-fixed th { vertical-align: top; white-space: normal !important; }
       table.ai-list-fixed td { overflow-wrap: anywhere; }
       table.ai-list-fixed th { word-break: keep-all; }
       .ai-clamp2 { display: -webkit-box; -webkit-line-clamp: 2; line-clamp: 2;
         -webkit-box-orient: vertical; overflow: hidden; }")),
    # (the message slot, empty while there is a list, and the table in one
    # box: the panel's 24 px gap once, not again for the empty slot, G17)
    shiny::div(shiny::uiOutput(ns("list_empty")), DT::DTOutput(ns("list_table"))),
    shiny::tags$script(shiny::HTML(
      "$(document).off('click.airtf').on('click.airtf', '.ai-open-rtf', function(e) {
         e.preventDefault();
         Shiny.setInputValue(this.dataset.ns + 'open_rtf', {file: this.dataset.file, id: this.dataset.id, n: Date.now()},
                             {priority: 'event'});
       });
       $(document).off('change.aick').on('change.aick', '.ai-adopt-ck', function() {
         Shiny.setInputValue(this.dataset.ns + 'ck_toggle', {id: this.dataset.id, on: this.checked, n: Date.now()},
                             {priority: 'event'});
       });")))
}

# The rows a draft can be adopted from (its file, a state not an error)
# and, of them, the ones the list ticks at first: not adopted yet
.ai_adoptable <- function(d) {
  !is.na(d$file) & nzchar(d$file) & !(as.character(d$status) %in% c("error", "no answer")) &
    (if (is.null(d$refused)) TRUE else is.na(d$refused))
}
# A report's copy state: "new" (not in the study), "replace" (the draft is
# newer), "changed" (the study's file was edited since the copy, or is the
# study's own: copying drops that; never ticked but by the person), "same", or
# NA (no draft to copy).  `plan` is .ai_adopt_plan()'s
# data frame; NULL (tflspec cannot say): `adopted` of the list says it.
.ai_copy_state <- function(d, plan) {
  ok <- .ai_adoptable(d)
  if (is.data.frame(plan) && all(c("output_id", "status") %in% names(plan))) {
    st <- as.character(plan$status)[match(d$output_id, plan$output_id)]
    st[!st %in% c("new", "replace", "same")] <- NA_character_
    st[st %in% "replace" & as.character(d$adopted) %in% c("no", "yes, changed in the study")] <- "changed"
  } else {
    a <- as.character(d$adopted)
    st <- ifelse(is.na(a) | a == "no", "new", ifelse(a == "yes, draft newer", "replace",
                                                     ifelse(a == "yes, changed in the study", "changed",
                                                            ifelse(a == "yes", "same", NA_character_))))
  }
  st[!ok] <- NA_character_
  st
}
# the rows the list ticks at first: the drafts to copy, new or newer
.ai_ticked_first <- function(d, state) {
  d$output_id[.ai_adoptable(d) & state %in% c("new", "replace")]
}

# Whether step 4 has been opened in this session (`input$step`, the steps'
# tabs, once "list"): TRUE from then on.  The list is read only from then:
# it checks every draft's R, many seconds with a hundred reports, and is
# not wanted at every start.
.ai_list_opened <- function(input) {
  opened <- shiny::reactiveVal(FALSE)
  o <- shiny::observe({
    if (identical(input$step, "list")) {
      opened(TRUE)
      o$destroy()
    }
  })
  opened
}

# The server part: `path()` the study's folder, `ver()` bumped when the
# answers are checked again, `reload_now()` the app's.  `shown()`: whether
# step 4 has been opened (.ai_list_opened()); until then the list is not
# read (NULL, as with no study).
#' @noRd
ai_list_server <- function(input, output, session, path, ver, reload_now, notify, guarded, t,
                           dirty = function() FALSE, levels = function() NULL,
                           shown = function() TRUE) {
  ns <- session$ns
  again <- shiny::reactiveVal(0L)
  shiny::observeEvent(input$list_reread, again(again() + 1L))
  listed <- shiny::reactive({
    if (!isTRUE(shown())) return(NULL)
    ver()
    again()
    # (the levels step 3 shows laid over it: one level a report)
    .ai_list_levels(.ai_list(path()), shiny::isolate(levels()))
  })
  # what copying each adoptable report would do (the plan asked once)
  copy_state <- shiny::reactive({
    d <- listed()
    if (is.null(d)) return(NULL)
    ids <- d$output_id[.ai_adoptable(d)]
    .ai_copy_state(d, if (length(ids)) .ai_adopt_plan(path(), ids))
  })
  # the reports ticked: at first the drafts new to the study or newer; the boxes, the
  # buttons change it (the table drawn again only for the buttons)
  ticked <- shiny::reactiveVal(character())
  redraw <- shiny::reactiveVal(0L)
  # (the list read again: the ticks the person left kept, the drafts new
  # to the list ticked as at first; 6-5-1-9: what the person unticked, `off`,
  # only the person ticks again -- also a draft that was at ERROR in between)
  seen <- new.env()
  shiny::observeEvent(listed(), {
    d <- listed()
    if (is.null(d)) {
      seen$ids <- NULL
      return(ticked(character()))
    }
    first <- setdiff(.ai_ticked_first(d, copy_state()), seen$off)
    # (a report edited in the study since the list was read: its tick goes,
    # which was for the draft; the person's own, given since, stays)
    changed <- d$output_id[copy_state() %in% "changed"]
    ticked(if (is.null(seen$ids)) first
           else union(setdiff(intersect(ticked(), d$output_id[.ai_adoptable(d)]), setdiff(changed, seen$changed)),
                      setdiff(first, seen$ids)))
    seen$changed <- changed
    # (a report with no draft yet -- "not answered" -- is not seen: its draft,
    # when it comes, is ticked)
    seen$ids <- d$output_id[.ai_adoptable(d)]
  }, ignoreNULL = FALSE)
  # (another study: its own ticks, before its list is read; the same one read
  # again keeps them)
  shiny::observeEvent(path(), {
    if (!is.null(seen$path) && !identical(seen$path, path())) seen$ids <- seen$off <- NULL
    seen$path <- path()
  }, priority = 1)
  shiny::observeEvent(input$ck_toggle, {
    id <- input$ck_toggle$id
    on <- isTRUE(input$ck_toggle$on)
    seen$off <- if (on) setdiff(seen$off, id) else union(seen$off, id)
    ticked(if (on) union(ticked(), id) else setdiff(ticked(), id))
  })
  # (a button: what it leaves out is unticked by the person, too)
  set_ticked <- function(ids) {
    d <- listed()
    seen$off <- setdiff(union(seen$off, if (!is.null(d)) d$output_id[.ai_adoptable(d)]), ids)
    ticked(ids)
    redraw(redraw() + 1L)
  }
  shiny::observeEvent(input$list_all, {
    d <- listed()
    if (!is.null(d)) set_ticked(d$output_id[.ai_adoptable(d)])
  })
  shiny::observeEvent(input$list_none, set_ticked(character()))
  shiny::observeEvent(input$list_new, {
    d <- listed()
    if (!is.null(d)) set_ticked(d$output_id[.ai_adoptable(d) & copy_state() %in% "new"])
  })
  shiny::observeEvent(input$list_newer, {
    d <- listed()
    if (!is.null(d)) set_ticked(d$output_id[.ai_adoptable(d) & copy_state() %in% "replace"])
  })
  shiny::observeEvent(input$list_changed, {
    d <- listed()
    if (!is.null(d)) set_ticked(.ai_ticked_first(d, copy_state()))
  })
  output$list_count <- shiny::renderUI({
    d <- listed()
    if (is.null(d) || !nrow(d)) return(NULL)
    n_draft <- sum(!is.na(d$file) & nzchar(d$file))
    n_adopt <- sum(startsWith(as.character(d$adopted %||% ""), "yes"), na.rm = TRUE)
    shiny::span(class = "small text-muted", sprintf(t("%d reports, %d drafts, %d adopted"),
                                                    nrow(d), n_draft, n_adopt))
  })
  output$list_ticked <- shiny::renderUI({
    if (is.null(listed())) return(NULL)
    shiny::span(class = "small", sprintf(t("%d ticked"), length(ticked())))
  })
  output$list_empty <- shiny::renderUI({
    d <- listed()
    if (is.null(d) || !nrow(d)) {
      shiny::p(class = "small text-muted",
               t("No report listed yet: write the requests (step 1), then check the AI's SPEC drafts (step 3)."))
    }
  })
  output$list_table <- DT::renderDT({
    d <- listed()
    redraw()
    shiny::req(!is.null(d), nrow(d) > 0L)
    on <- shiny::isolate(ticked())
    ok <- .ai_adoptable(d)
    ck <- sprintf("<input type=\"checkbox\" class=\"ai-adopt-ck\" data-ns=\"%s\" data-id=\"%s\"%s%s>",
                  ns(""), htmltools::htmlEscape(d$output_id, attribute = TRUE),
                  ifelse(d$output_id %in% on, " checked", ""), ifelse(ok, "", " disabled"))
    # (no RTF: a dash that says why when clicked, not an empty cell)
    has_rtf <- !is.na(d$rtf) & nzchar(d$rtf)
    rtf <- sprintf(
      "<a href=\"#\" class=\"ai-open-rtf%s\" data-ns=\"%s\" data-id=\"%s\" data-file=\"%s\">%s</a>",
      ifelse(has_rtf, "", " text-muted"), ns(""), htmltools::htmlEscape(d$output_id, attribute = TRUE),
      htmltools::htmlEscape(ifelse(has_rtf, d$rtf, ""), attribute = TRUE),
      ifelse(has_rtf, t("Open"), "\u2014"))
    # (tflspec's words in the app's language: the state, adopted)
    tw <- function(x) ifelse(is.na(x) | !nzchar(x), "", vapply(as.character(x), t, ""))
    # (what copying would do, in plain words)
    state_words <- c(new = t("Not copied"), replace = t("The draft is newer (can overwrite)"),
                     changed = t("Changed in the study (copying overwrites it)"),
                     same = t("Copied (same)"))
    copy_cell <- unname(state_words[as.character(copy_state())])
    # (a draft refused for its R: not adoptable, said in the row)
    copy_cell[!is.na(d$refused)] <- t("Not adoptable: its R calls a function a draft may not use")
    # (a report's status in this list's words: "ok" and "error" are kept in
    # English elsewhere, as program states)
    # (the check's three levels: ERROR, WARNING, OK -- step 3's words)
    tw_status <- function(x) {
      x <- as.character(x)
      lv <- .ai_check_level(x)
      out <- tw(x)
      has <- !is.na(lv)
      out[has] <- vapply(lv[has], t, "", USE.NAMES = FALSE)
      # (WARNING whose finding still stops a program: said so, 6-5-1-8)
      np <- as.logical(d$noprog) %in% TRUE & x %in% "warning"
      out[np] <- t("WARNING (no program yet)")
      out
    }
    # (a warning's or an error's reason under it, from ai/manifest.csv)
    v <- data.frame(ck, d$output_id, .ai_clamp_cells(d$title), d$population, d$split,
                    .ai_status_cells(tw_status(d$status), d$status, d$output_id,
                                     .ai_manifest_reasons(path()), t),
                    copy_cell, rtf, .ai_clamp_cells(d$problem), stringsAsFactors = FALSE)
    names(v) <- c(t("Tick to copy"), t("Report ID (output_id)"), t("Title (title)"),
                  t("Analysis set (population)"), t("Split (split)"), t("Check"), paste0(t("Adopted"), " (adopted)"), "RTF",
                  t("First problem"))
    v[is.na(v)] <- ""
    # (the boxes, the RTF links and the cells cut to two lines: HTML made
    # here, their texts escaped)
    html <- c(t("Tick to copy"), t("Title (title)"), t("Check"), "RTF", t("First problem"))
    # (within 1100 px: the columns' widths fixed, a long text two lines and
    # its whole on hover)
    DT::datatable(v, rownames = FALSE, escape = which(!names(v) %in% html),
                  selection = "none", class = "display compact ai-list-fixed",
                  style = "default", width = "100%",
                  options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = FALSE,
                                 autoWidth = FALSE,
                                 columnDefs = .ai_list_col_defs(problems = any(nzchar(v[[ncol(v)]])),
                                                                rtf = any(has_rtf))))
  })
  shiny::observeEvent(input$open_rtf, {
    f <- input$open_rtf$file %||% ""
    p <- path()
    if (is.null(p)) return()
    if (!nzchar(f)) {
      return(notify(sprintf(t("%s has no RTF yet: copy it into the study, then make an official run."),
                            input$open_rtf$id %||% ""), "warning"))
    }
    full <- if (grepl("^(/|[A-Za-z]:)", f)) f else file.path(p, f)
    if (!file.exists(full)) return(notify(sprintf(t("No file %s."), f), "warning"))
    full <- normalizePath(full)
    why <- .ai_open_file(full, getOption("tflplanner.open_folder", .external_browser))
    if (!is.null(why)) notify(sprintf(t("The RTF could not be opened (%s): it is %s"), why, full), "warning")
  })
  # the reports ticked, apart: those not in the study yet, those it has
  # with an older draft (copying overwrites the study's), and the same ones
  split_ticked <- function() {
    d <- listed()
    ids <- intersect(ticked(), d$output_id[.ai_adoptable(d)])
    # (asked again at the click: the study may have changed since the list was read)
    st <- stats::setNames(.ai_copy_state(d, .ai_adopt_plan(path(), ids)), d$output_id)
    list(fresh = ids[st[ids] %in% "new"], over = ids[st[ids] %in% c("replace", "changed")],
         same = ids[st[ids] %in% "same"])
  }
  pending <- shiny::reactiveVal(NULL)
  table_of <- function(d, cols, heads) {
    # (one line a row, within the dialog: a cell too long is cut, its full
    # text on hover)
    cell <- function(x) shiny::tags$td(class = "text-truncate", title = as.character(x), as.character(x))
    shiny::tags$table(class = "table table-sm small mb-2", style = "table-layout: fixed; width: 100%",
                      shiny::tags$thead(shiny::tags$tr(lapply(heads, shiny::tags$th))),
                      shiny::tags$tbody(lapply(seq_len(nrow(d)), function(r)
                        shiny::tags$tr(lapply(d[r, cols], cell)))))
  }
  # (not while the study has unsaved changes: the adopted files would be
  # taken in over them, or the study left apart from its files)
  unsaved <- function() {
    if (!isTRUE(dirty())) return(FALSE)
    notify(t("Save first: the study has unsaved changes."), "warning")
    TRUE
  }
  shiny::observeEvent(input$adopt, {
    if (unsaved()) return()
    if (!length(ticked())) return(notify(t("Tick the reports to adopt."), "warning"))
    s <- split_ticked()
    pending(s)
    if (!length(s$fresh) && !length(s$over)) {
      return(notify(t("The reports ticked are in the study as they are: nothing to adopt."), "message"))
    }
    diff <- .ai_adopt_diff(path(), s$over)
    if (!is.null(diff)) diff$change <- vapply(diff$change, t, "", USE.NAMES = FALSE)
    # (6-4-1-7: the check writes nothing into a draft, the copy does: said here)
    adds <- .ai_adopt_adds(path(), c(s$fresh, s$over))
    adds <- .ai_adds_lines(adds, t)
    shiny::showModal(shiny::modalDialog(
      title = t("Adopt (copy) into the study"),
      if (length(s$fresh)) shiny::p(sprintf(t("Not in the study yet, copied to its Report list (%d): %s"),
                                            length(s$fresh), paste(s$fresh, collapse = ", "))),
      if (length(s$over)) shiny::div(
        class = "alert alert-warning py-2 small",
        shiny::strong(sprintf(t("In the study already (%d): %s"), length(s$over), paste(s$over, collapse = ", "))),
        shiny::p(class = "mb-1", t("Copying these replaces the study's reports with the AI's drafts: settings made on the screen may be lost. What was set for them in the study and not in the drafts may be lost too. They are left as they are unless you overwrite them.")),
        if (!is.null(diff)) shiny::tags$details(
          open = NA, shiny::tags$summary(sprintf(t("What replacing changes (%d)"), nrow(diff))),
          table_of(diff, c("output_id", "where", "change", "adopted", "draft"),
                   c(t("Report ID (output_id)"), t("Where"), t("Change"), t("In the study"), t("Draft"))),
          # (not differences: what is left as it is, under the table)
          if (!is.null(attr(diff, "same"))) lapply(seq_len(nrow(attr(diff, "same"))), function(i) {
            x <- attr(diff, "same")[i, ]
            shiny::p(class = "small text-muted mb-0", paste0(x$output_id, " ", .ai_same_line(x$where, x$names, t)))
          }))),
      if (length(adds)) shiny::div(
        class = "small", t("The copy also adds, to the draft and to the study's report:"),
        shiny::tags$ul(class = "mb-0", lapply(adds, shiny::tags$li))),
      footer = shiny::tagList(
        shiny::modalButton(t("Cancel")),
        if (length(s$over)) .btn(ns("adopt_over"), sprintf(t("Overwrite %d and copy"), length(s$over)),
                                 class = "btn-danger"),
        if (length(s$fresh)) .btn(ns("adopt_fresh"), sprintf(t("Copy the %d not in the study yet"), length(s$fresh)),
                                  class = "btn-primary")),
      size = "xl", easyClose = TRUE))
  })
  # One adopt at a time: the button off and a progress bar while it runs
  # (the messages go out as they are sent, before the run ends), on again
  # when it ends, on an error too
  adopting <- FALSE
  do_adopt <- function(fresh, over) {
    shiny::removeModal()
    if (adopting) return()
    if (unsaved()) return()
    adopting <<- TRUE
    session$sendCustomMessage("ai-disable", list(id = ns("adopt"), on = TRUE))
    on.exit({
      adopting <<- FALSE
      session$sendCustomMessage("ai-disable", list(id = ns("adopt"), on = FALSE))
    }, add = TRUE)
    shiny::withProgress(message = t("Adopt (copy) into the study"),
                        .do_adopt_run(fresh, over))
  }
  .do_adopt_run <- function(fresh, over) {
    p <- path()
    # (each call NULL when it failed: guarded() said why)
    r_fresh <- if (length(fresh)) guarded(tfl_ai_adopt(p, outputs = fresh, overwrite = FALSE))
    r_over <- if (length(over)) guarded(tfl_ai_adopt(p, outputs = over, overwrite = TRUE))
    again(again() + 1L)
    # (a draft with an ERROR is not copied: tflspec says which, and why)
    skipped <- c(.ai_adopt_skipped(r_fresh), .ai_adopt_skipped(r_over))
    if (length(skipped)) {
      notify(paste0(sprintf(t("%d drafts were not copied: they have an ERROR (fix them in step 3 and check again)."),
                            length(skipped)), " ",
                    paste0(names(skipped), ": ", skipped, collapse = "; ")),
             "error")
    }
    # (a draft with no `label:`: the title the list of reports gave it, or none)
    for (r in list(r_fresh, r_over)) {
      fl <- .ai_adopt_filled(r)
      if (length(fl)) {
        notify(paste0(t("A report had no title (label): the list of reports' title was filled in:"), " ",
                      paste0(names(fl), ": \"", fl, "\"", collapse = "; ")), "message")
      }
      ms <- .ai_adopt_untitled(r)
      if (length(ms)) {
        notify(paste0(t("No title in the list of reports either; copied without. Write the report's Description (the Check shows the ERROR):"),
                      " ", paste(ms, collapse = ", ")), "warning")
      }
    }
    fresh <- setdiff(if (!is.null(r_fresh)) fresh, names(skipped))
    over <- setdiff(if (!is.null(r_over)) over, names(skipped))
    n_fresh <- length(fresh)
    n_over <- length(over)
    if (!(n_fresh + n_over)) return()
    # (saved too: their programs and batch.R written, for a run)
    adopted <- c(fresh, over)
    ok <- reload_now(save = TRUE, after = function(x) .ai_apply_toc_batches(x, p, adopted))
    but <- .saved_but(ok, t)
    if (!is.null(but)) notify(but, "warning")
    saved <- isTRUE(ok) || !is.null(but)
    notify(if (saved) sprintf(t("%d reports adopted (copied) into the study, %d of them replaced: on the Report list."),
                              n_fresh + n_over, n_over)
           else sprintf(t("%d reports adopted (copied) into the study, but the study was not saved: save it to write their programs."),
                        n_fresh + n_over),
           if (saved) "message" else "warning")
  }
  shiny::observeEvent(input$adopt_fresh, {
    s <- pending()
    if (!is.null(s)) do_adopt(s$fresh, character())
  })
  shiny::observeEvent(input$adopt_over, {
    s <- pending()
    if (!is.null(s) && length(s$over)) do_adopt(s$fresh, s$over)
  })
  invisible(listed)
}

# The drafts tflplanner::tfl_ai_adopt() did not copy because they have an
# ERROR (status "skipped (error)"), each its first problem, named by the
# report; none: character()
.ai_adopt_skipped <- function(res) {
  if (!is.data.frame(res) || !all(c("output_id", "status") %in% names(res))) return(character())
  i <- res$status %in% "skipped (error)"
  if (!any(i)) return(character())
  why <- if ("problem" %in% names(res)) as.character(res$problem[i]) else rep(NA_character_, sum(i))
  why[is.na(why) | !nzchar(why)] <- "ERROR"
  stats::setNames(why, as.character(res$output_id[i]))
}

# The titles tfl_ai_adopt() filled in from the list of reports, named by the
# report; none: character()
.ai_adopt_filled <- function(res) {
  if (!is.data.frame(res) || !all(c("output_id", "title", "label") %in% names(res))) return(character())
  i <- res$title %in% "filled"
  if (!any(i)) return(character())
  stats::setNames(as.character(res$label[i]), as.character(res$output_id[i]))
}

# The reports copied with no title at all (a draft with no `label:`, the list
# of reports with none either)
.ai_adopt_untitled <- function(res) {
  if (!is.data.frame(res) || !all(c("output_id", "title") %in% names(res))) return(character())
  as.character(res$output_id[res$title %in% "missing"])
}

# Whether a report's file (from the study folder) is the study's own,
# spec/outputs -- not a draft in the AI's area, ai/spec/outputs
.ai_in_study_spec <- function(f) {
  f <- as.character(f)
  !is.na(f) & startsWith(gsub("\\\\", "/", f), "spec/")
}

# ---- the batches of the TOC (Topline, ...) of the reports adopted ----------
# The one place the AI's TOC gives the report sets: spec/toc.yml, each
# output's `sets` (tflspec: a TOC_<batch> sheet or a column of marks) or
# `batches` (a name or a list of them), or a top-level `batches` map,
# name -> ids.

# toc.yml's batches: a data frame batch, output_id (none: no row)
.ai_toc_batches <- function(p) {
  none <- data.frame(batch = character(), output_id = character(), stringsAsFactors = FALSE)
  f <- if (!is.null(p)) tflspec::.study_path("toc", p)
  if (is.null(f) || !file.exists(f)) return(none)
  y <- tryCatch(yaml::read_yaml(f), error = function(e) NULL)
  if (!is.list(y)) return(none)
  names_of <- function(b) {
    b <- unlist(b, use.names = FALSE)
    b <- unlist(strsplit(as.character(b), "|", fixed = TRUE))
    b <- trimws(b)
    b[!is.na(b) & nzchar(b)]
  }
  rows <- list()
  for (o in y$outputs %||% list()) {
    if (!is.list(o) || is.null(o$id)) next
    b <- names_of(c(o$sets, o$batches))
    if (length(b)) rows[[length(rows) + 1L]] <- data.frame(batch = b, output_id = as.character(o$id),
                                                           stringsAsFactors = FALSE)
  }
  top <- y$batches
  if (is.list(top) && !is.null(names(top))) {
    for (n in names(top)) {
      ids <- names_of(top[[n]])
      if (length(ids)) rows[[length(rows) + 1L]] <- data.frame(batch = n, output_id = ids,
                                                               stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(none)
  out <- unique(do.call(rbind, rows))
  rownames(out) <- NULL
  out
}

# The planner with the reports `ids` in their TOC batches (a report's
# batches set already are kept; a name a batch folder cannot carry is left)
.ai_apply_toc_batches <- function(x, p, ids) {
  b <- .ai_toc_batches(p)
  if (!nrow(b) || !length(ids)) return(x)
  have <- x$outputs$batches %||% rep(NA_character_, nrow(x$outputs))
  sets <- list()
  for (id in intersect(ids, output_ids(x))) {
    i <- match(id, output_ids(x))
    if (!is.na(have[i]) && nzchar(have[i])) next
    n <- b$batch[b$output_id == id]
    n <- n[vapply(n, function(v) !inherits(tryCatch(.check_batch_name(v), error = function(e) e), "error"), NA)]
    if (length(n)) sets[[id]] <- n
  }
  if (length(sets)) .set_report_batches(x, sets) else x
}

# The AI's reports among `ids` an official run should say before it runs:
# `newer` (their draft changed since adopted), `confirm` (places the AI
# left to confirm); NULL study: none
.ai_run_warnings <- function(p, ids) {
  none <- list(newer = character(), confirm = character())
  if (is.null(p) || !length(ids) || !dir.exists(file.path(p, "ai"))) return(none)
  m <- .ai_adopted_marks(p, ids)
  # (the study's reports with places still to confirm: tfl_ai_confirm())
  cf <- tryCatch(tfl_ai_confirm(p, where = "adopted"), error = function(e) NULL)
  confirm <- if (is.data.frame(cf) && nrow(cf)) intersect(ids, unique(cf$output_id)) else character()
  list(newer = names(m)[m == "newer"], confirm = confirm)
}

# The reason a warning or an error report carries: ai/manifest.csv's
# `reason` column (tflspec's collect writes it; a manifest of before has no
# such column: no reason, NULL).  A named character vector, output_id ->
# reason, the rows that have one.
.ai_manifest_reasons <- function(dir) {
  f <- if (is.null(dir)) NULL else file.path(dir, "ai", "manifest.csv")
  if (is.null(f) || !file.exists(f)) return(NULL)
  m <- tryCatch(utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character",
                                encoding = "UTF-8", na.strings = character(), check.names = FALSE),
                error = function(e) NULL)
  if (is.null(m) || !all(c("output_id", "reason") %in% names(m))) return(NULL)
  m <- m[nzchar(trimws(m$reason)) & nzchar(trimws(m$output_id)), , drop = FALSE]
  m <- m[!duplicated(m$output_id), , drop = FALSE]
  if (!nrow(m)) return(NULL)
  stats::setNames(trimws(m$reason), m$output_id)
}

# Step 4's columns' widths (percent of the table: the table fits a window
# 1100 px wide, 6-6-6-5), in the order of the list's columns
.ai_list_col_defs <- function(problems = TRUE, rtf = TRUE) {
  # (a column no row has anything in -- no report with a problem, no RTF
  # yet -- is not shown, its room the title's; a heading not broken inside
  # a word; the tick's column as narrow as its heading, #1203 G17)
  w <- c(5, 10, 14, 11, 7, 17, 11, 5, 20)
  hide <- c(rep(FALSE, 7L), !rtf, !problems)
  w[3L] <- w[3L] + sum(w[hide])
  w[hide] <- 0
  d <- lapply(seq_along(w), function(i) list(targets = i - 1L, width = paste0(w[[i]], "%")))
  for (i in which(hide)) d[[i]]$visible <- FALSE
  d
}

# A long text cut to two lines in its cell, the whole of it on hover
# (HTML, escaped; NA or empty: "")
.ai_clamp_cells <- function(x) {
  x <- as.character(x)
  out <- rep("", length(x))
  has <- !is.na(x) & nzchar(x)
  e <- htmltools::htmlEscape(x[has], attribute = TRUE)
  out[has] <- sprintf("<div class=\"ai-clamp2\" title=\"%s\">%s</div>", e, e)
  out
}

# "WARNING (no program yet)" as a cell: WARNING on its first line, the bracket
# on its own line, whole (the first problem's text gives way)
.ai_noprog_cell <- function(x) {
  m <- regmatches(x, regexec("^(WARNING)\\s*(.*)$", x))[[1L]]
  if (length(m) != 3L) return(x)
  list(m[[2L]], shiny::tags$br(), shiny::span(class = "text-break", m[[3L]]))
}

# The Check cell of step 4's list: the status, and under it the reason of a
# warning or an error (HTML; the texts escaped).  `status`: the cell's words,
# `raw`: the report's status (ok / warning / error ...), `reason`: the
# reasons, as .ai_manifest_reasons() gives them, or NULL.
.ai_status_cells <- function(status, raw, ids, reason, t = identity) {
  out <- htmltools::htmlEscape(status)
  # (a warning whose program cannot be made yet: the bracket on its own line, whole)
  np <- grepl("^WARNING\\s*\\S", status)
  out[np] <- sub("^(WARNING)\\s*(.*)$", "\\1<br><span class=\"text-break\">\\2</span>", out[np])
  if (is.null(reason)) return(out)
  why <- .ai_reason_words(unname(reason[match(ids, names(reason))]), t)
  show <- as.character(raw) %in% c("warning", "error") & !is.na(why)
  out[show] <- sprintf("%s<div class=\"small text-muted ai-reason ai-clamp2\" title=\"%s\">%s</div>", out[show],
                       htmltools::htmlEscape(why[show], attribute = TRUE), htmltools::htmlEscape(why[show]))
  out
}

# A reason of the collection's own (ai/manifest.csv, the check's `first`)
# in the app's words; a check's problem (a draft's place and what is wrong
# there) stays as the check wrote it
.ai_reason_words <- function(x, t = identity) {
  x <- as.character(x)
  fixed <- c("listed in the answer's `reports`, but the answer has no report file for it",
             "no draft has been written for it yet", .ai_no_reason_text, .ai_check_stopped_text, .ai_not_checked_text)
  words <- c(t("listed in the answer's `reports`, but the answer has no report file for it"),
             t("no draft has been written for it yet"), t("the check gave no reason: check again"),
             t("the check stopped before it was done with this draft: check again"), t("Not checked yet."))
  i <- match(x, fixed)
  x[!is.na(i)] <- words[i[!is.na(i)]]
  pat <- "^another draft of request (.+) has an error: fix it, then check again$"
  o <- !is.na(x) & grepl(pat, x)
  x[o] <- sprintf(t("another draft of request %s has an error: fix it, then check again"),
                  sub(pat, "\\1", x[o]))
  # (a report with no title: where its title comes from, after the problem, 6-5-1-7)
  n1 <- " -- the list of reports has no title for it either: write the report's Description"
  o <- !is.na(x) & endsWith(x, n1)
  x[o] <- paste0(substr(x[o], 1L, nchar(x[o]) - nchar(n1)), " -- ",
                 t("the list of reports has no title for it either: write the report's Description"))
  pat2 <- " -- the list of reports' title \"(.*)\" is filled in when it is copied$"
  o <- !is.na(x) & grepl(pat2, x)
  x[o] <- paste0(sub(pat2, "", x[o]), " -- ",
                 sprintf(t("the list of reports' title \"%s\" is filled in when it is copied"),
                         sub(paste0(".*", pat2), "\\1", x[o])))
  x
}
