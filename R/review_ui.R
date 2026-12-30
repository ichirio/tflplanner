# ============================================================================
#  The Check tab (#288 phase 2)
# ----------------------------------------------------------------------------
#  A module: the toolbar (check, with the data too, as the programs read
#  it), the levels with their counts, the area and a search; on the left the
#  reports (the report picker, each with its three counts), on the right the
#  items.  A click on an item goes to it (the app's `jump`): the report
#  chosen, the page, the grid's row flashed.  The import dialog (phase 3)
#  uses the same module on a draft's review.
# ============================================================================

.review_areas <- c("report", "codelists", "ard", "ard_run", "table", "listing",
                   "figure", "data", "program", "spec")
.review_area_words <- c(report = "Report list", codelists = "Code lists",
                        ard = "ARD definition", ard_run = "ARD run",
                        table = "Table", listing = "Listing", figure = "Figure",
                        data = "Data", program = "Programs", spec = "Definition files")
.review_level_words <- c(error = "errors", check = "to check", hand = "to set by hand")
# the same, counted ("2 to check")
.review_count_words <- c(error = "%d errors", check = "%d to check", hand = "%d to set by hand")
.review_count <- function(n, level, t) sprintf(t(.review_count_words[[level]]), n)
.review_level_class <- c(error = "text-danger", check = "text-warning",
                         hand = "text-secondary")
# the level's words as text (a dot keeps the plain class above)
.review_level_text_class <- c(error = "text-danger", check = "text-warning-emphasis",
                              hand = "text-secondary")

#' @noRd
review_ui <- function(id, lang = "en") {
  ns <- shiny::NS(id)
  t <- function(x) tr(x, lang)
  shiny::tagList(
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-center mb-2",
      .btn(ns("light"), t("Check now"), class = "btn-sm btn-outline-primary"),
      .btn(ns("data"), t("Check with the data too"), class = "btn-sm btn-primary"),
      .btn(ns("deep"), t("Check as the programs read it"),
           class = "btn-sm btn-outline-secondary"),
      shiny::uiOutput(ns("facts"), inline = TRUE),
      shiny::uiOutput(ns("checking"), inline = TRUE)),
    shiny::div(
      class = "d-flex flex-wrap gap-3 align-items-center mb-2 rp-review-bar",
      shiny::checkboxGroupInput(ns("levels"), NULL, inline = TRUE,
                                choiceNames = unname(t(.review_level_words)),
                                choiceValues = names(.review_level_words),
                                selected = names(.review_level_words)),
      shiny::selectInput(ns("area"), NULL, width = "190px", selectize = FALSE,
                         choices = c(stats::setNames("all", t("Every area")),
                                     stats::setNames(.review_areas,
                                                     t(unname(.review_area_words[.review_areas]))))),
      shiny::textInput(ns("q"), NULL, width = "220px", placeholder = t("Search the items")),
      shiny::uiOutput(ns("off"), inline = TRUE)),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(3, 9)),
      shiny::div(class = "rp-review-reports", report_picker_ui(ns("pick"), lang)),
      shiny::div(
        shiny::uiOutput(ns("empty")),
        DT::DTOutput(ns("table")))))
}

# Where each row of a review is, as the list shows it: "analysis . id . field"
.review_where <- function(r, t = tr) {
  vapply(seq_len(nrow(r)), function(i) {
    # (the scope word in the app's language: "review-scope:<word>" in the
    # translations; as it is when there is none, as a sheet's name)
    sc <- r$sheet[i]
    k <- paste0("review-scope:", sc)
    if (!identical(t(k), k)) sc <- t(k)
    p <- c(sc, r$row[i], r$field[i])
    paste(p[nzchar(p)], collapse = " \u00b7 ")
  }, "")
}

# The errors of a report's analyses in a review, as its list says them:
# "where: message" (none: character()); `r`: .review_of_report()
.review_ard_errors <- function(r, output_id, t = tr) {
  if (is.null(r) || !nrow(r)) return(character())
  r <- r[r$level == "error" & r$area == "ard" & r$output_id %in% output_id, , drop = FALSE]
  if (!nrow(r)) return(character())
  unique(paste0(.review_where(r, t), ": ", gsub("\n\\s*", " ", r$message)))
}

# What the review's rules of the ARD say of the definition of report
# `output_id` alone, as the study is now (no data file and no ARD read): the
# rows its own forms show.  `kept` (an environment): the last ones asked for,
# with what they were made from
.review_of_report <- function(study, output_id, lang, kept) {
  p <- study$planner
  # safe: the rules judge the view's sheets (tfl_review_spec()); nothing is written
  one <- .sheets_only(list(planner = p$outputs, ard = p$ard, listing = p$lf), output_id)
  facts <- review_facts(study, read = FALSE)
  key <- list(one, facts, .series_copy_state(study$path))
  if (identical(kept$key, key)) return(kept$rows)
  # (the rows its spec says too: the part of the view is no edit of it)
  p[c("outputs", "ard", "lf")] <- one[c("planner", "ard", "listing")]
  p <- .spec_rebase(p, study$meta)
  # (by the ARD methods of the study's copy of its series, as .review_planner())
  r <- .with_study_catalogs(study$path, .review_with_data(
    tflspec::tfl_review_spec(ard = one$ard), .review_data_rows(ard = one$ard, facts = facts), facts))
  kept$rows <- .review_language(.review_off(.review_bind(list(r, .rules_ard_list(p)))), lang)
  kept$key <- key
  kept$rows
}

# The module's server.  `review()` the review (a tfl_review in the app's
# language; the last check's, NULL for none), `rows()` the report list's rows
# (the picker's); `jump(row)`, `run_light()`, `run_data()`, `run_deep()` the app's; `state()` the last
# check: list(at = its time, NULL for none; changed = the study edited since;
# running; left = the reports checked so far, c(done, total), while tflspec's
# check of them goes on (R/check_bg.R)), NULL with no study; `counts()` the
# picker's (.review_counts(); NULL: those of `review()`, of every report).
# Gives list(set_filter = function(output_id, level)).
#' @noRd
review_server <- function(id, review, rows, jump, run_light, run_data,
                          run_deep, state = function() list(at = Sys.time()), counts = NULL, lang = "en") {
  shiny::moduleServer(id, function(input, output, session) {
    t <- function(x) tr(x, lang)
    sel <- shiny::reactiveVal(".all")
    if (is.null(counts)) counts <- shiny::reactive({
      r <- review()
      if (!is.null(r)) .review_counts(r, c(".study", rows()$output_id))
    })
    report_picker_server(
      "pick", rows, now = sel, pick = function(v) sel(v),
      fixed = stats::setNames(list(t("(all)"), t("(the study)")), c(".all", ".study")),
      lang = lang, counts = counts)
    # the levels, each with its count
    shiny::observe({
      r <- review()
      # (none yet: the words with no count)
      n <- vapply(names(.review_level_words), function(l) sum(r$level == l), 1L)
      say <- function(l) if (is.null(r)) t(.review_level_words[[l]]) else .review_count(n[[l]], l, t)
      shiny::updateCheckboxGroupInput(
        session, "levels",
        choiceNames = lapply(names(.review_level_words), function(l) shiny::span(
          shiny::span(class = .review_level_class[[l]], "\u25cf"), " ",
          say(l))),
        choiceValues = names(.review_level_words),
        selected = shiny::isolate(input$levels) %||% names(.review_level_words),
        inline = TRUE)
    })
    shown <- shiny::reactive({
      r <- review()
      if (is.null(r) || !nrow(r)) return(r)
      # (none sent yet: every level)
      k <- r$level %in% (input$levels %||% names(.review_level_words))
      s <- sel()
      if (identical(s, ".study")) k <- k & is.na(r$output_id) else
        if (!identical(s, ".all")) k <- k & r$output_id %in% s
      a <- input$area %||% "all"
      if (!identical(a, "all")) k <- k & r$area == a
      q <- tolower(trimws(input$q %||% ""))
      if (nzchar(q)) {
        hay <- tolower(paste(r$output_id, r$sheet, r$row, r$field, r$message, r$hint, r$rule))
        k <- k & grepl(q, hay, fixed = TRUE)
      }
      r[k, , drop = FALSE]
    })
    # The list is drawn, errors first, for what the user chooses and for a new
    # check; the rows that come while a check goes on are put after those there,
    # which stay where they are with the scroll and the page (8-7-10-4).
    # `on_page`: the rows as the page has them, `drawn_for` what was chosen
    chosen <- shiny::reactive(list(sel(), input$levels, input$area, input$q))
    on_page <- drawn_for <- NULL
    redraw <- shiny::reactiveVal(0L)
    row_key <- function(r) paste(r$output_id, r$level, r$sheet, r$row, r$field, r$message, sep = "\r")
    shiny::observeEvent(shown(), {
      r <- shown()
      if (!identical(chosen(), drawn_for)) return()
      if (is.null(r) || is.null(on_page) || length(setdiff(row_key(on_page), row_key(r)))) {
        return(redraw(redraw() + 1L))
      }
      new <- r[!row_key(r) %in% row_key(on_page), , drop = FALSE]
      if (!nrow(new)) return()
      on_page <<- rbind(on_page, new[names(on_page)])
      d <- cells(new)
      proxy <- DT::dataTableProxy("table", session)
      for (i in seq_len(nrow(d))) DT::addRow(proxy, d[i, , drop = FALSE], resetPaging = FALSE)
    }, ignoreNULL = FALSE)
    cells <- function(r) {
      where <- .review_where(r, t)
      dot <- sprintf('<span class="%s" title="%s">\u25cf</span>',
                     .review_level_class[r$level], htmltools::htmlEscape(t(.review_level_words[r$level])))
      d <- data.frame(level = dot,
                      report = ifelse(is.na(r$output_id), t("(the study)"), r$output_id),
                      where = htmltools::htmlEscape(where),
                      message = htmltools::htmlEscape(gsub("\n\\s*", " ", r$message)),
                      hint = sprintf('<span class="text-muted small">%s</span>',
                                     htmltools::htmlEscape(r$hint)),
                      stringsAsFactors = FALSE)
      names(d) <- c("", t("Report"), t("Location"), t("Item"), t("Hint"))
      d
    }
    output$table <- DT::renderDT({
      redraw()
      drawn_for <<- chosen()
      r <- shiny::isolate(shown())
      on_page <<- r
      shiny::req(!is.null(r))
      DT::datatable(cells(r), rownames = FALSE, escape = FALSE, selection = "single",
                    options = list(dom = "tip", pageLength = 50, ordering = FALSE,
                                   autoWidth = FALSE,
                                   columnDefs = list(
                                     list(width = "1.2em", targets = 0),
                                     list(width = "9em", targets = 1),
                                     list(width = "16%", targets = 2),
                                     list(width = "38%", targets = 3),
                                     list(width = "32%", targets = 4)),
                                   language = list(
                                     emptyTable = t("Nothing found."),
                                     info = t("_START_ to _END_ of _TOTAL_ items"),
                                     infoEmpty = "", infoFiltered = "",
                                     paginate = list(previous = t("Previous"), `next` = t("Next")))))
    }, server = FALSE)
    output$empty <- shiny::renderUI({
      r <- review()
      now <- state()
      if (is.null(now)) return(shiny::p(class = "small text-muted", t("Open a study to check it.")))
      # (no "nothing found" while the reports are still being checked)
      if (isTRUE(now$running) && !NROW(r)) return(NULL)
      if (is.null(now$at) && !isTRUE(now$running)) return(shiny::p(t("Not checked yet.")))
      if (!nrow(r)) return(shiny::div(class = "alert alert-success py-2 small",
                                       t("Nothing found: no error, nothing to check, nothing to set by hand.")))
      NULL
    })
    output$facts <- shiny::renderUI({
      r <- review()
      now <- state()
      if (is.null(r) || is.null(now$at)) return(NULL)
      last <- if (!is.null(now$at)) shiny::span(
        class = "small", sprintf(t("Last check: %s"), format(now$at, "%Y-%m-%d %H:%M")),
        if (isTRUE(now$changed) && !isTRUE(now$running)) {
          shiny::span(class = "text-warning", t("The study has changed since."))
        })
      made <- attr(r, "facts_made")
      of <- attr(r, "facts_of") %||% character()
      if (is.null(made) || all(is.na(made)) || !length(of)) {
        return(shiny::tagList(last, shiny::span(
          class = "small text-muted",
          t("The checks against the data have not run yet. Press [Check with the data too] to read the datasets once (not again until a file changes)."))))
      }
      shiny::tagList(last, shiny::span(
        class = "small text-muted",
        sprintf(t("Against the data as read %s (%s)"),
                format(made, "%Y-%m-%d %H:%M"), paste(of, collapse = ", "))))
    })
    output$checking <- shiny::renderUI({
      if (!isTRUE(state()$running)) return(NULL)
      n <- state()$left
      if (is.null(n)) return(shiny::span(class = "small text-muted", t("Checking ...")))
      shiny::span(class = "small text-muted",
                  sprintf(t("Checking report by report: %d of %d"), n[["done"]], n[["total"]]))
    })
    output$off <- shiny::renderUI({
      off <- attr(review(), "off") %||% character()
      if (!length(off)) return(NULL)
      shiny::span(class = "small text-muted",
                  sprintf(t("Rules off in the company standards: %s"), paste(off, collapse = ", ")))
    })
    # a click on an item (every click: the same one again goes there again)
    shiny::observeEvent(input$table_cell_clicked, {
      i <- input$table_cell_clicked$row
      r <- on_page
      shiny::req(length(i) == 1L, !is.null(r), i >= 1L, i <= nrow(r))
      jump(r[i, , drop = FALSE])
    })
    shiny::observeEvent(input$light, run_light())
    shiny::observeEvent(input$data, run_data())
    shiny::observeEvent(input$deep, run_deep())
    list(set_filter = function(output_id, level = NULL) {
      sel(output_id %||% ".all")
      if (!is.null(level)) shiny::updateCheckboxGroupInput(session, "levels", selected = level)
    })
  })
}

# output_id x level counts of the reports `ids` known, 0 too (the study's rows
# under ".study").  One that is not there is not known to have none
.count_unknown_words <- "Not checked, or changed since the last check (Check tab)"
.review_counts <- function(r, ids) {
  id <- ifelse(is.na(r$output_id), ".study", r$output_id)
  out <- data.frame(output_id = ids, stringsAsFactors = FALSE)
  for (l in names(.review_level_words)) {
    out[[l]] <- vapply(ids, function(i) sum(id == i & r$level == l), 1L, USE.NAMES = FALSE)
  }
  out
}

# Where a review's row is in the app: the page (`go`), the tabs to choose,
# the inputs to set (in order), and the grid to flash with the columns that
# make its key
.review_target <- function(r, p) {
  sheet <- r$sheet
  area <- r$area
  key <- r$row
  id <- r$output_id
  keys <- list(variables = "variable", codelists = c("variable", "value"),
               cells = c("variable", "context", "row"),
               digits = c("variable", "statistic"), columns = "column",
               header = "line", footer = "line", titles = "line",
               footnotes = "line", tokens = "name", datasets = "dataset",
               populations = "population_id")
  out <- list(go = NULL, nav = list(), inputs = list(), grid = NULL,
              keycols = character(), key = key, field = r$field, row_index = NA)
  if (sheet %in% setdiff(table_sheets(), "codelists")) {
    out$go <- "tables"
    # (`tables` has no grid: its cards are in the content step)
    if (sheet != "tables") {
      out$nav <- list(table_right = "spec", table_sheet = sheet)
      out$grid <- paste0("hot_", sheet)
      out$keycols <- keys[[sheet]] %||% character()
    }
  } else if (identical(area, "figure") && identical(sheet, "report")) {
    # a figure's ARD source and its analyses: the figure's step 2
    out$go <- "ard"
  } else if (identical(sheet, "file")) {
    # a file the opening could not read: the Study page lists them, with the
    # button that reads them again
    out$nav <- list(nav = "study")
  } else if (identical(area, "spec") && identical(sheet, "report") && !is.na(id)) {
    # tflspec's check of the template's arguments: the content step
    out$go <- "content"
  } else if (sheet %in% report_sheets()) {
    out$go <- "report_spec"
    out$nav <- list(page_right = "spec", page_sheet = sheet)
    out$grid <- paste0("hot_", sheet)
    out$keycols <- keys[[sheet]] %||% character()
  } else if (identical(sheet, "codelists")) {
    out$go <- "adata"
    out$inputs <- list(rep_cl_pick = sub(" / .*$", "", key))
    out$grid <- "rep_cl_hot"
    out$keycols <- "value"
    out$key <- if (grepl(" / ", key, fixed = TRUE)) sub("^.*? / ", "", key) else ""
  } else if (sheet %in% c("datasets", "populations") || identical(area, "data")) {
    s <- if (sheet %in% c("datasets", "populations")) sheet else "datasets"
    out$nav <- list(nav = "study_data", data_nav = s)
    out$grid <- paste0("hot_ard_", s)
    out$keycols <- keys[[s]]
  } else if (identical(sheet, "analysis_data")) {
    out$go <- "adata"
    if (nzchar(key)) out$inputs <- list(ard_adata_pick = key)
  } else if (identical(sheet, "analyses")) {
    out$go <- "ard"
    if (nzchar(key)) out$inputs <- list(ard_ol_pick = key)
  } else if (sheet %in% c("listings", "listing_cols")) {
    out$go <- "lf"
    out$nav <- list(lf_right = "spec")
    out$grid <- if (identical(sheet, "listings")) "hot_lf_listings" else "hot_lf_cols"
    out$row_index <- if (identical(sheet, "listing_cols")) suppressWarnings(as.integer(key)) else 1L
  } else if (identical(sheet, "design")) {
    # (a figure is made in the content step, as a table is)
    out$go <- "content"
  } else if (identical(sheet, "_tflplanner")) {
    out$nav <- list(nav = "outputs")
  } else if (identical(area, "program")) {
    out$go <- "report_spec"
  } else if (is.na(id)) {
    # (tflspec's check of the study's own settings, its files)
    out$nav <- list(nav = "study")
  } else {
    # (its row of a card with no sheet here: the content step)
    out$go <- "content"
  }
  out
}

# A row's place, flashed: the inputs set one after the other (an analysis
# data chosen, then a code list opened), then the grid found -- retried
# while it is drawn -- its row by the key's cells, the field's cell chosen
# and flashed
.review_js <- "
$(document).on('shiny:connected', function() {
  Shiny.addCustomMessageHandler('review-focus', function(x) {
    var inputs = x.inputs || {};
    var names = Object.keys(inputs);
    var k = 0;
    function focus(tries) {
      if (!x.grid) return;
      var el = document.getElementById(x.grid);
      // (a grid in a folded box is drawn once the box is open: gone on with
      // when it has been, not with the rows of the time before)
      var box = el && el.closest('details');
      if (box && !box.open) {
        var on = function(e) {
          if (e.name !== x.grid) return;
          $(document).off('shiny:value', on);
          setTimeout(function() { focus(0); }, 50);
        };
        $(document).on('shiny:value', on);
        box.open = true;
        return;
      }
      var w = el && window.HTMLWidgets ? HTMLWidgets.find('#' + x.grid) : null;
      var hot = w && w.hot;
      if (!hot || !el.offsetParent) {
        if (tries < 20) setTimeout(function() { focus(tries + 1); }, 200);
        return;
      }
      var hdr = hot.getColHeader();
      var row = -1;
      if (x.row_index) {
        row = x.row_index - 1;
      } else if (x.keycols && x.keycols.length) {
        var parts = (x.key || '').split(' / ');
        var n = hot.countRows();
        for (var r = 0; r < n && row < 0; r++) {
          var ok = true;
          for (var j = 0; j < x.keycols.length; j++) {
            var want = parts[j] === undefined ? '' : parts[j];
            if (want === '') continue;
            var c = hdr.indexOf(x.keycols[j]);
            if (c < 0) continue;
            var have = hot.getDataAtCell(r, c);
            if (String(have === null || have === undefined ? '' : have) !== want) { ok = false; break; }
          }
          if (ok) row = r;
        }
      } else {
        row = 0;
      }
      el.scrollIntoView({block: 'center'});
      if (row < 0) return;
      var col = Math.max(0, hdr.indexOf(x.field));
      hot.selectCell(row, col);
      hot.scrollViewportTo(row, col);
      var td = hot.getCell(row, col);
      if (td) {
        td.classList.remove('rp-flash');
        void td.offsetWidth;
        td.classList.add('rp-flash');
        setTimeout(function() { td.classList.remove('rp-flash'); }, 1600);
      }
    }
    function next() {
      if (k < names.length) {
        var nm = names[k++];
        var v = inputs[nm];
        if (v && typeof v === 'object') v.n = Math.random();
        Shiny.setInputValue(nm, v, {priority: 'event'});
        setTimeout(next, 450);
      } else {
        focus(0);
      }
    }
    next();
  });
});
"

.review_css <- "
@keyframes rp-flash { from { background-color: #ffe58a; } to { background-color: transparent; } }
.rp-flash { animation: rp-flash 1.5s ease-out; }
.rp-review-bar .shiny-input-container { margin-bottom: 0; }
.rp-review-bar .checkbox-inline { margin-right: .8rem; }
#review-table tbody tr { cursor: pointer; }
"
