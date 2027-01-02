# The reports to choose from, for a study of 100 to 200 of them: a list
# to search (ID, title, analysis set, data -- the function search's
# normalization: case, full / half width, kana), folded by the TOC's
# sections, filtered by state, moved through with the arrow keys; the
# study defaults and every report's rows first.  Folded away, a small
# chooser with a search takes its place.  The rows and the search are
# plain functions, so the report list and the runs table search the same
# way.

# A report's section of the TOC: its heading when the report list has one
# (`section`, from the TOC or written in the app), else the numbers of its
# ID after the letters (T-14-1-1 -> 14.1), else its kind
.report_section <- function(output_id, type, heading = NULL) {
  num <- regmatches(output_id, regexpr("[0-9]+([^0-9]+[0-9]+)?", output_id))
  out <- rep(NA_character_, length(output_id))
  has <- regexpr("[0-9]+([^0-9]+[0-9]+)?", output_id) > 0
  out[has] <- gsub("[^0-9]+", ".", num)
  out[!has] <- type[!has]
  if (!is.null(heading)) {
    h <- !is.na(heading) & nzchar(trimws(heading))
    out[h] <- trimws(heading[h])
  }
  out
}

# A report's short title: the title of its information ({OUTPUT_TITLE},
# step 3), else its own title line that is not its number nor its analysis
# set, else its description
.report_short_title <- function(x, output_id) {
  own <- .own_title_token(x$spec$outputs[[output_id]])
  if (nzchar(own)) return(own)
  lines <- .title_lines(x, output_id)
  lines <- trimws(lines[!grepl("^(Table|Figure|Listing)\\s|^<.*>$", trimws(lines))])
  d <- x$outputs$description[match(output_id, output_ids(x))]
  if (length(lines)) lines[[1L]] else if (!is.na(d)) d else ""
}

# Each report's state from the latest official run, from its files only
# (the list's mark, for 200 reports at a glance): "error" (the latest run of
# it failed, later than its last good run), "not run" (no run made it),
# "outdated" (its program, or a file it sources, is not the run's, or it was
# made with another study setup, or the ARD it prints changed), "not known"
# (a later run does not read), "ok".  The
# same reader as study_status() (.report_run_state()); the ARD's own state is
# the list's to add (.report_state()), study_status() has it in; it says
# more (a program edited by hand, a definition not saved yet) by writing
# every program again, which takes a while for a big study.  `preview_error`:
# the last preview failed (a design aid's fact, shown in the tooltip only).
# safe: only which reports there are is read
.report_run_light <- function(study, ids = output_ids(study$planner)) {
  d <- .report_run_state(study, ids)
  data.frame(output_id = ids, status = d$state, preview_error = .preview_failed(study, ids),
             stringsAsFactors = FALSE)
}

# sections in the TOC's order: by their numbers (14.2 before 14.10; a
# heading by the number it starts with, "14.1 Demographics"), those
# without numbers after them
.section_order <- function(secs) {
  lead <- regmatches(secs, regexpr("^[0-9]+(\\.[0-9]+)*", secs))
  num <- grepl("^[0-9]+(\\.[0-9]+)*", secs)
  key <- rep(NA_character_, length(secs))
  key[num] <- vapply(strsplit(lead, ".", fixed = TRUE), function(v)
    paste(sprintf("%06d", suppressWarnings(as.integer(v))), collapse = "."), "")
  key[num] <- paste(key[num], secs[num])
  key[!num] <- secs[!num]
  secs[order(!num, key, method = "radix")]
}

# One state for a report, from its ARD's and its run's: "error",
# "outdated" (to make again), "not built", "not known" (nothing of these is
# known, and one of the two could not be read: its state says so, or it is
# NULL, whose reader stopped), or "ok".  An ARD's NA: the report has none
.report_state <- function(ard, run) {
  ard <- ard %||% "not known"
  run <- run %||% "not known"
  ard[is.na(ard)] <- ""
  run[is.na(run)] <- "not known"
  ifelse(ard == "error" | run == "error", "error",
         ifelse(ard == "outdated" | run %in% c("outdated", "unsaved"), "outdated",
                ifelse(ard == "not built" | run %in% c("not run", "no program", "todo"),
                       "not built",
                       ifelse(ard == "not known" | run == "not known", "not known", "ok"))))
}

# Whether a report is a template report whose template has no argument of
# role population (.tpl_role_arg()): no analysis set.  FALSE for any other
# report, and for a template not found
.report_tpl_no_set <- function(x, output_id) {
  tp <- tryCatch(.tpl_of(x, output_id), error = function(e) NULL)
  if (is.null(tp)) return(FALSE)
  prm <- tryCatch(.tpl_params(tp$name), error = function(e) list())
  length(prm) > 0L && is.null(.tpl_role_arg(prm))
}

# The rows of the list: `output_id`, `title`, `type`, `section`,
# `population`, `datasets`, `state`, `preview_error`; `ard` ard_status(), `run`
# study_status() or .report_run_light() (either NULL: it could not be read;
# an ARD state not asked for is a data frame without the row).  The screens
# pass the ARD of the latest official run (`ard_status(from = "run")`).  `ids`:
# the reports to give a row, in the list's order.
# safe: only which reports there are is read
.report_rows <- function(x, ard = NULL, run = NULL, ids = output_ids(x)) {
  if (!length(ids)) {
    return(data.frame(output_id = character(), title = character(), type = character(),
                      section = character(), population = character(),
                      datasets = character(), state = character(),
                      preview_error = logical(), stringsAsFactors = FALSE))
  }
  type <- vapply(ids, function(id) report_info(x, id)$type, "")
  # the report's analysis set (the report list's, the TOC's); else those
  # its analyses have (their own, or their analysis data's).  A template
  # report whose template has no argument of role population has no set:
  # a dash, the same in every language
  a <- x$ard$analyses
  pop <- vapply(ids, function(id) {
    if (.report_tpl_no_set(x, id)) return("\u2014")
    ad <- .adata_rows(x, id)
    own <- report_population(x, id)
    if (!is.na(own)) return(own)
    k <- !is.na(a$output_id) & a$output_id == id
    v <- a$population_id[k]
    d <- if (!is.null(a$data)) a$data[k] else character()
    v <- c(v, vapply(d[!is.na(d) & d %in% ad$data_id], function(i) .adata_pop(ad, i), ""))
    paste(unique(stats::na.omit(v)), collapse = " | ")
  }, "")
  # the datasets the report reads; until its definition names them, the
  # TOC's
  at <- match(ids, output_ids(x))
  toc_ds <- if (is.null(x$outputs$datasets)) rep(NA_character_, length(ids)) else
    x$outputs$datasets[at]
  ds <- vapply(seq_along(ids), function(i) {
    v <- tryCatch(.report_datasets(x, ids[i], type[i]), error = function(e) character())
    v <- paste(unique(stats::na.omit(v)), collapse = " | ")
    if (!nzchar(v) && !is.na(toc_ds[i])) toc_ds[i] else v
  }, "")
  st <- .report_state(if (!is.null(ard)) ard$state[match(ids, ard$output_id)],
                      if (!is.null(run)) run$status[match(ids, run$output_id)])
  data.frame(output_id = ids,
             title = vapply(ids, function(id) .report_short_title(x, id), ""),
             type = unname(type),
             section = .report_section(ids, unname(type), x$outputs$section[at]),
             population = pop, datasets = ds, state = st,
             preview_error = if (!is.null(run) && "preview_error" %in% names(run))
               run$preview_error[match(ids, run$output_id)] %in% TRUE else
                 rep(FALSE, length(ids)),
             stringsAsFactors = FALSE, row.names = NULL)
}

# The words of a search as typed (split at blanks, not at the signs of
# an ID: "T-14-3" is one word), each normalized as the function search
# does (case, full / half width, kana) and with its blanks taken out
.report_query <- function(q) {
  w <- unlist(strsplit(trimws(q %||% ""), "[[:space:]\u3000]+"))
  w <- gsub(" ", "", .fn_norm(w), fixed = TRUE)
  w[nzchar(w)]
}

# Each row's text to search: its ID, title, analysis set, data and
# section, each normalized and without blanks, a blank between them (a
# word does not run from one into the next)
.report_hay <- function(rows) {
  cols <- intersect(c("output_id", "title", "population", "datasets", "section"), names(rows))
  if (!nrow(rows)) return(character())
  parts <- lapply(cols, function(k) gsub(" ", "", .fn_norm(rows[[k]]), fixed = TRUE))
  do.call(paste, parts)
}

# The rows a search finds (every word somewhere in the ID, title,
# analysis set or data), of a state ("all", "outdated", "not built",
# "error")
.report_filter <- function(rows, q = "", state = "all") {
  if (!identical(state, "all") && !is.null(state)) rows <- rows[rows$state == state, , drop = FALSE]
  words <- .report_query(q)
  if (!length(words) || !nrow(rows)) return(rows)
  hay <- .report_hay(rows)
  hit <- Reduce(`&`, lapply(words, function(w) grepl(w, hay, fixed = TRUE)), TRUE)
  rows[hit, , drop = FALSE]
}

# the text a table's hidden column holds for its search (DT's own search,
# whose words are ANDed: the rows keep their numbers), and the search it
# is given (.report_query()'s words)
.report_search_keys <- function(rows, ids) {
  key <- .report_hay(rows)
  out <- key[match(ids, rows$output_id)]
  miss <- is.na(out)
  out[miss] <- gsub(" ", "", .fn_norm(ids[miss]), fixed = TRUE)
  out
}
.report_dt_search <- function(q) paste(.report_query(q), collapse = " ")

# a table's search set (DT's own updateSearch() needs its search box)
.report_dt_set_search <- function(session, id, q) {
  session$sendCustomMessage("rp-dt-search", list(id = id, q = .report_dt_search(q)))
}

.report_state_marks <- c(ok = "\u25cf", outdated = "\u27f3", `not built` = "\u25cb",
                         error = "!", `not known` = "?")
.report_state_class <- c(ok = "text-success", outdated = "text-warning",
                         `not built` = "text-muted", error = "text-danger",
                         `not known` = "text-muted")
.report_state_words <- c(ok = "Made", outdated = "To make again",
                         `not built` = "Not made yet", error = "Error",
                         `not known` = "Not known: its run or its ARD could not be read")
# (added to a report's tooltip: a preview is a design aid, apart from the
# state, which is the latest official run's)
.preview_error_words <- "The last preview failed (see Preview)."

# a search box for a table of reports (the report list, the runs)
report_search_ui <- function(id, lang = "en") {
  shiny::div(
    class = "rp-search mb-1", style = "max-width: 22rem",
    shiny::textInput(id, NULL, "", width = "100%",
                     placeholder = tr("Search: ID, title, population, data", lang)))
}

.report_picker_css <- "
.rp-picker .rp-list { max-height: calc(100vh - 16rem); overflow-y: auto; }
.rp-picker .rp-item { display: flex; gap: .35rem; align-items: baseline; width: 100%;
  border: 0; background: none; text-align: left; padding: .1rem .3rem;
  font-size: .85rem; border-radius: .25rem; white-space: nowrap; }
.rp-picker .rp-item:hover, .rp-picker .rp-item.rp-focus { background: var(--bs-tertiary-bg, #eef1f5); }
.rp-picker .rp-item.rp-now { font-weight: 600; background: var(--bs-primary-bg-subtle, #dbe7ff); }
.rp-picker .rp-id { flex: none; }
.rp-picker .rp-title { flex: 1 1 auto; overflow: hidden; text-overflow: ellipsis; color: var(--bs-secondary-color, #6b7280); }
.rp-picker .rp-review-n { flex: 0 0 auto; margin-left: .3rem; font-variant-numeric: tabular-nums; white-space: nowrap; }
.rp-picker .rp-review-n[data-goto] { cursor: pointer; }
.rp-picker .rp-mark { flex: none; }
.rp-picker details > summary { font-size: .8rem; color: var(--bs-secondary-color, #6b7280); cursor: pointer; }
.rp-picker .rp-fixed { border-bottom: 1px solid var(--bs-border-color, #dee2e6); margin-bottom: .25rem; padding-bottom: .25rem; }
.rp-compact { display: none; }
.bslib-sidebar-layout.sidebar-collapsed .rp-compact { display: block; }
"

# the arrow keys move through the rows shown, Enter chooses; a click
# chooses; the folded sections and the search stay as they were when the
# list is drawn again
.report_picker_js <- "
$(document).on('click', '.rp-picker .rp-item', function(e) {
  var p = $(this).closest('.rp-picker');
  // (its count: its items of the last check)
  var n = $(e.target).closest('.rp-review-n[data-goto]').attr('data-goto');
  if (n) return Shiny.setInputValue(n, {id: $(this).attr('data-id')}, {priority: 'event'});
  Shiny.setInputValue(p.data('pick'), $(this).data('id'), {priority: 'event'});
});
// the list folded or not, remembered by the browser (if it lets us: a
// browser that keeps nothing shows the list open, as before)
(function() {
  var KEY = 'tflplanner.reportList';
  function get() { try { return window.localStorage.getItem(KEY); } catch (e) { return null; } }
  function put(v) { try { window.localStorage.setItem(KEY, v); } catch (e) {} }
  $(document).on('click', '.bslib-sidebar-layout:has(.rp-picker) > .collapse-toggle', function() {
    var lay = $(this).closest('.bslib-sidebar-layout');
    setTimeout(function() { put(lay.hasClass('sidebar-collapsed') ? 'folded' : 'open'); }, 50);
  });
  $(document).on('shiny:connected', function() {
    if (get() !== 'folded') return;
    var lay = $('.rp-picker').closest('.bslib-sidebar-layout');
    if (lay.length && !lay.hasClass('sidebar-collapsed')) lay.children('.collapse-toggle').click();
  });
})();
// the marks of a run that went on in the background: changed in place, the
// list not drawn again (the page never greys while a run goes on)
Shiny.addCustomMessageHandler('rp-marks', function(m) {
  $('.rp-picker .rp-item').each(function() {
    var k = m[$(this).attr('data-id')];
    if (!k) return;
    var el = $(this).children('.rp-mark');
    if (!el.length) el = $('<span></span>').appendTo(this);
    el.attr('class', k.cls).attr('title', k.title).text(k.mark);
  });
});
// the ARD's state of each report, in the study's list: on hover, whichever
// page of the table is drawn
(function() {
  var tips = {};
  Shiny.addCustomMessageHandler('ard-tips', function(m) { tips = m; });
  $(document).on('mouseenter', '.ard-tip', function() {
    $(this).attr('title', tips[$(this).attr('data-ard')] || null);
  });
})();
// the check's counts (`none`: of a row with none known), in the rows of one
// list, in place too: a click on a row is not lost to a new one
Shiny.addCustomMessageHandler('rp-review', function(m) {
  $(document.getElementById(m.box)).find('.rp-item').each(function() {
    var h = m.n[$(this).attr('data-id')] || m.none;
    $(this).children('.rp-review-n').replaceWith(h);
  });
});
// the report chosen: marked in place, kept in sight in the list's own scroll
Shiny.addCustomMessageHandler('rp-now', function(m) {
  var box = $(document.getElementById(m.box));
  box.find('.rp-item').each(function() {
    $(this).toggleClass('rp-now', $(this).attr('data-id') === m.id);
  });
  var n = box.find('.rp-now')[0];
  if (n) rpInBox(n);
});
// the folded chooser set by the server, silently: no change event, so the
// server's own value does not come back as a choice of the person
Shiny.addCustomMessageHandler('rp-compact-set', function(m) {
  var el = document.getElementById(m.id), s = el && el.selectize;
  if (!s) return;
  if (m.options) {
    s.clear(true); s.clearOptions(true);
    m.options.forEach(function(o) { s.addOption({value: o.value, label: o.label}); });
    s.refreshOptions(false);
  }
  var cur = m.value || s.getValue();
  if (cur && s.options[cur]) s.setValue(cur, true);
  else if (m.options) s.clear(true);
});
// a choice of the person in the folded chooser: an event of its own (the
// chooser's normal input would send nothing for the value it sent last,
// after the server set another one silently, and the click would do nothing)
$(document).on('change', '.rp-compact select', function() {
  var v = $(this).val();
  if (v) Shiny.setInputValue(this.id + '_pick', {value: v, n: Date.now()}, {priority: 'event'});
});
// a table's search (the report list, the runs), set without a search box
Shiny.addCustomMessageHandler('rp-dt-search', function(m) {
  var el = $('#' + m.id + ' table.dataTable');
  if (el.length) el.DataTable().search(m.q).draw();
});
// drawn again: the report chosen in sight -- in the list's own scroll
// only, never the page's (an edit elsewhere draws the list again, and the
// page would jump to it)
function rpInBox(n) {
  var box = n.parentElement;
  while (box && box !== document.body) {
    var oy = getComputedStyle(box).overflowY;
    if ((oy === 'auto' || oy === 'scroll') && box.scrollHeight > box.clientHeight) break;
    box = box.parentElement;
  }
  if (!box || box === document.body) return;
  var b = box.getBoundingClientRect(), r = n.getBoundingClientRect();
  if (r.top < b.top) box.scrollTop -= b.top - r.top;
  else if (r.bottom > b.bottom) box.scrollTop += r.bottom - b.bottom;
}
$(document).on('shiny:value', function(e) {
  var el = $(e.target);
  if (!el.parent().hasClass('rp-picker')) return;
  setTimeout(function() {
    var n = el.find('.rp-now')[0];
    if (n) rpInBox(n);
  }, 0);
});
$(document).on('keydown', '.rp-picker', function(e) {
  if (['ArrowDown', 'ArrowUp', 'Enter'].indexOf(e.key) < 0) return;
  // (a key of the conversion of a Japanese, Chinese or Korean input: its own)
  if (e.originalEvent.isComposing || e.keyCode === 229) return;
  var items = $(this).find('.rp-item:visible');
  if (!items.length) return;
  var i = items.index(items.filter('.rp-focus'));
  if (i < 0) i = items.index(items.filter('.rp-now'));
  // nothing marked: the first report found (the fixed row above it)
  var first = items.index($(this).find('.rp-list .rp-item:visible').first());
  if (e.key === 'Enter') {
    var k = i >= 0 ? i : first;
    if (k >= 0) items.eq(k).click();
    e.preventDefault(); return;
  }
  if (i < 0) i = e.key === 'ArrowDown' ? first : Math.max(first, 0);
  else i = e.key === 'ArrowDown' ? Math.min(i + 1, items.length - 1) : Math.max(i - 1, 0);
  items.removeClass('rp-focus'); items.eq(i).addClass('rp-focus')[0].scrollIntoView({block: 'nearest'});
  e.preventDefault();
});
"

#' @noRd
report_picker_ui <- function(id, lang = "en") {
  ns <- shiny::NS(id)
  shiny::div(
    class = "rp-picker", `data-pick` = ns("pick"), tabindex = "0",
    shiny::tags$style(shiny::HTML(.report_picker_css)),
    shiny::tags$script(shiny::HTML(.report_picker_js)),
    shiny::textInput(ns("q"), NULL, "", width = "100%",
                     placeholder = tr("Search: ID, title, population, data", lang)),
    shiny::selectInput(ns("state"), NULL, width = "100%", selectize = FALSE,
                       stats::setNames(c("all", "outdated", "not built", "error"),
                                       tr(c("All", "To make again", "Not made yet", "Error"), lang))),
    shiny::uiOutput(ns("list")))
}

# when the sidebar is folded: a chooser with a search, at the top of the page
report_picker_compact_ui <- function(id, lang = "en") {
  ns <- shiny::NS(id)
  shiny::div(class = "rp-compact mb-2", style = "max-width: 32rem",
             shiny::selectizeInput(ns("compact"), NULL, choices = NULL, width = "100%",
                                   options = list(placeholder = tr("Search: ID, title, population, data", lang))))
}

# `rows` a reactive of .report_rows(), `now` the value chosen (an output id,
# or the study defaults), `pick` called with the value the user chose;
# `fixed` the rows always first (value = label);
# `marks` the marks a run in the background changed since `rows` was made
# (a list: `seq`, `marks` by output id), put in place without drawing the
# list again; `again` a reactive that changes when the chooser is to show
# `now` again (a choice that was refused); `counts` a reactive of the last
# check's (.review_counts(); NULL: the list has none), `goto` the app's input a
# click on one sets (list(id))
report_picker_server <- function(id, rows, now, pick, fixed, lang = "en",
                                 counts = NULL, goto = NULL,
                                 marks = shiny::reactive(NULL),
                                 again = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    t <- function(x) tr(x, lang)
    # what the last check found in a report: its errors, checks and what to set
    # by hand, apart from the run's mark; a dash when that is not known
    review_n <- function(value, cn) {
      k <- match(value, cn$output_id)
      if (!length(k) || is.na(k)) {
        return(shiny::span(class = "rp-review-n small text-muted", title = t(.count_unknown_words), "\u2013"))
      }
      n <- c(cn$error[k], cn$check[k], cn$hand[k])
      txt <- as.character(n)
      shiny::span(
        class = "rp-review-n small", `data-goto` = goto,
        title = sprintf(t("%d errors, %d to check, %d to set by hand"), n[1L], n[2L], n[3L]),
        shiny::span(class = if (n[1L]) "text-danger fw-bold" else "text-muted", txt[1L]), "/",
        shiny::span(class = if (n[2L]) "text-warning" else "text-muted", txt[2L]), "/",
        shiny::span(class = "text-muted", txt[3L]))
    }
    item <- function(value, label, title = "", state = NA, now_v = "", cn = NULL,
                     preview_error = FALSE) {
      mark <- if (!is.na(state)) shiny::span(
        class = paste("rp-mark", .report_state_class[[state]]),
        title = paste(c(t(.report_state_words[[state]]),
                        if (isTRUE(preview_error)) t(.preview_error_words)),
                      collapse = "\n"),
        .report_state_marks[[state]])
      shiny::tags$button(
        type = "button", class = paste("rp-item", if (identical(value, now_v)) "rp-now"),
        `data-id` = value, title = if (nzchar(title)) paste(label, title) else label,
        shiny::span(class = "rp-id", label),
        shiny::span(class = "rp-title", title),
        # (the rows of no report: the study's alone has a count)
        if (!is.null(counts) && (!value %in% names(fixed) || identical(value, ".study"))) review_n(value, cn),
        mark)
    }
    # The list is drawn again only when what it shows besides the reports'
    # marks changes; a report whose mark changed (its ARD made, a preview
    # failed) has its mark put in place (#1203: the whole list was drawn
    # again after each preview).  While the list is filtered by its marks,
    # it is drawn again.
    last <- new.env(parent = emptyenv())
    redraw <- shiny::reactiveVal(0L)
    shiny::observe({
      d <- rows()
      old <- last$d
      last$d <- d
      ch <- .report_marks_only(old, d)
      if (is.null(ch) || !identical(shiny::isolate(input$state) %||% "all", "all")) {
        redraw(shiny::isolate(redraw()) + 1L)
      } else if (length(ch)) {
        session$sendCustomMessage("rp-marks", .report_mark_msg(
          stats::setNames(d$state, d$output_id)[ch], t,
          errors = d$output_id[d$output_id %in% ch & d$preview_error %in% TRUE]))
      }
    })
    # (the check's counts, passed on only when they change: a reactiveVal
    # keeps an identical value without invalidating)
    counts_now <- shiny::reactiveVal(NULL)
    if (!is.null(counts)) shiny::observe(counts_now(counts()), priority = 100)
    # (put in place, as the marks are, once what this flush draws is sent: a
    # list drawn in it for another reason has them already)
    shiny::observeEvent(counts_now(), session$onFlushed(function() {
      cn <- shiny::isolate(counts_now())
      n <- lapply(stats::setNames(nm = cn$output_id), review_n, cn = cn)
      session$sendCustomMessage("rp-review", list(
        box = session$ns("list"),
        none = as.character(review_n("", NULL)), n = lapply(n, as.character)))
    }, once = TRUE), ignoreNULL = FALSE, ignoreInit = TRUE)
    output$list <- shiny::renderUI({
      redraw()
      d <- shiny::isolate(last$d) %||% rows()
      # a run's marks newer than the rows: theirs
      mk <- shiny::isolate(marks())
      if (!is.null(mk) && mk$seq > (attr(d, "seq") %||% 0)) {
        k <- match(names(mk$marks), d$output_id)
        d$state[k[!is.na(k)]] <- unname(mk$marks[!is.na(k)])
      }
      cn <- shiny::isolate(counts_now())
      # (the report chosen: marked in place when it changes, rp-now -- the
      # whole list was drawn again at each report opened, #1203)
      now_v <- shiny::isolate(now()) %||% ""
      f <- .report_filter(d, input$q, input$state %||% "all")
      fixed_rows <- shiny::div(
        class = "rp-fixed",
        lapply(names(fixed), function(v) item(v, fixed[[v]], now_v = now_v, cn = cn)))
      if (!nrow(f)) {
        # (a study with no report: the page says so, not the list)
        return(shiny::tagList(fixed_rows, if (nrow(d)) shiny::p(class = "small text-muted", t("No report matches."))))
      }
      secs <- .section_order(unique(f$section))
      searching <- nzchar(trimws(input$q %||% "")) || !identical(input$state %||% "all", "all")
      shiny::tagList(
        fixed_rows,
        shiny::div(
          class = "rp-list",
          lapply(secs, function(s) {
            g <- f[f$section == s, , drop = FALSE]
            shiny::tags$details(
              open = NA,
              shiny::tags$summary(sprintf("%s (%d)", t(s), nrow(g))),
              lapply(seq_len(nrow(g)), function(i)
                item(g$output_id[i], g$output_id[i], g$title[i], g$state[i], now_v, cn,
                     g$preview_error[i])))
          })),
        if (searching) shiny::p(class = "small text-muted mt-1",
                                sprintf(t("%d of %d reports"), nrow(f), nrow(d))))
    })
    shiny::observeEvent(now(), {
      session$sendCustomMessage("rp-now", list(box = session$ns("list"), id = now() %||% ""))
    }, ignoreNULL = FALSE, ignoreInit = TRUE)
    shiny::observeEvent(input$pick, pick(input$pick))
    shiny::observeEvent(marks(), {
      session$sendCustomMessage("rp-marks", .report_mark_msg(marks()$marks, t))
    })
    # the folded chooser: the same values, its search selectize's own.  It
    # shows what the server has (`now()`) and the server sets it silently (a
    # message, .rp-compact-set above): updateSelectizeInput() would come back
    # as input$compact, taken for a choice, and the two would set each other
    # (the report going round).  input$compact_pick is a choice of the person,
    # sent as an event (.rp-compact-set above).
    set_compact <- function(choices = NULL, selected = NULL) {
      msg <- list(id = session$ns("compact"), value = selected %||% "")
      if (!is.null(choices)) {
        msg$options <- unname(Map(function(v, l) list(value = v, label = l), unname(choices), names(choices)))
      }
      session$sendCustomMessage("rp-compact-set", msg)
    }
    shiny::observe({
      d <- rows()
      lab <- ifelse(nzchar(d$title), paste(d$output_id, d$title), d$output_id)
      ch <- c(stats::setNames(names(fixed), unname(unlist(fixed))),
              stats::setNames(d$output_id, lab))
      if (identical(ch, last$ch)) return()
      last$ch <- ch
      set_compact(choices = ch, selected = shiny::isolate(now()))
    })
    shiny::observeEvent(now(), set_compact(selected = now()), ignoreNULL = TRUE)
    # a choice the server refused (the question about unsaved changes was
    # answered Cancel): `now()` did not change, the chooser shows the server's
    # value again when `again()` changes
    shiny::observeEvent(again(), set_compact(selected = now()), ignoreInit = TRUE, ignoreNULL = TRUE)
    # Always taken, as a click in the list: that the list is folded, and which
    # report is open, reach the server later than the choice may.
    shiny::observeEvent(input$compact_pick, {
      v <- input$compact_pick$value
      if (nzchar(v %||% "")) pick(v)
    }, ignoreInit = TRUE)
  })
}

# What a finished run leaves in a study folder, by modification time, in two
# parts: `runs`, the batches' run.csv, and `done`, their batch.txt (written
# last, once, when a batch ends: the runs the screens read count from it).
# Not the working output/ (previews and hand runs: the screens read the
# runs), not the logs (they change all through a run, and a change of them
# says nothing new).
.run_files_stamp <- function(path) {
  one <- function(f) {
    f <- f[file.exists(f)]
    if (!length(f)) return("")
    paste(length(f), format(max(file.mtime(f)), "%Y%m%d%H%M%OS3"))
  }
  c(runs = one(Sys.glob(file.path(path, "runs", "*", "run.csv"))),
    done = one(Sys.glob(file.path(path, "runs", "*", "batch.txt"))))
}

# The marks of the report list as `.report_rows()` makes them, by output id
# (a run's result read without a reactive: the poll's), from the latest
# official runs
.report_marks <- function(p, study) {
  d <- .report_rows(p, .read_or_say(ard_status(study, from = "run")), .read_or_say(.report_run_light(study)))
  stats::setNames(d$state, d$output_id)
}

# The reports whose mark alone changed from the rows `old` to `new`
# (.report_rows()): character(0) when nothing did; NULL when the list must
# be drawn again -- the first rows, another report or order, any other
# column, or a mark taken away (none to put in its place)
.report_marks_only <- function(old, new) {
  if (is.null(old) || is.null(new) || !identical(names(old), names(new)) ||
      !identical(old$output_id, new$output_id)) return(NULL)
  marks <- c("state", "preview_error")
  rest <- setdiff(names(new), marks)
  plain <- function(d) { d <- as.list(d[rest]); attributes(d) <- list(names = rest); d }
  if (!identical(plain(old), plain(new))) return(NULL)
  ch <- !mapply(identical, as.character(old$state), as.character(new$state)) |
    (old$preview_error %in% TRUE) != (new$preview_error %in% TRUE)
  if (any(ch & (is.na(new$state) | !new$state %in% names(.report_state_marks)))) return(NULL)
  new$output_id[ch]
}

# what the browser puts in a report's place in the list, for each mark
# (`errors`: the reports whose last preview failed, said in the title)
.report_mark_msg <- function(marks, t = identity, errors = character()) {
  marks <- marks[!is.na(marks) & marks %in% names(.report_state_marks)]
  lapply(stats::setNames(nm = names(marks)), function(id) {
    k <- marks[[id]]
    list(cls = paste("rp-mark", .report_state_class[[k]]),
         title = paste(c(t(.report_state_words[[k]]),
                         if (id %in% errors) t(.preview_error_words)), collapse = "\n"),
         mark = .report_state_marks[[k]])
  })
}

# The row of the data a double click on a table's k-th row shown means: the
# tables are drawn on the server (DT's default), so the browser knows only
# the rows it shows -- the k-th of those, filtered by a search -- and DT's
# `<id>_rows_current` says which rows of the data they are, in order
.dt_row_shown <- function(k, current) {
  if (is.null(k) || !length(k) || is.na(k[1L])) return(NA_integer_)
  k <- as.integer(k[1L])
  if (length(current) && k >= 1L && k <= length(current)) return(as.integer(current[k]))
  # (no rows_current yet: the rows shown are the data's)
  k
}
