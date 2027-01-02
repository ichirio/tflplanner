# The Data tab's Code lists (1-7-1-2 to 1-7-1-6): the study's code lists on the
# left, the one clicked on the right, where its values and labels are typed,
# put in order, added and deleted.  R/study_codelists.R reads and writes them.
# Checked for size and speed: 2027-01-02
#
# The rows are the page's own (no Shiny inputs): it adds, moves and takes them
# away itself and sends them all after each change (input$scl_do), so an answer
# is for the rows that are seen and nothing is drawn under the hand.  Rows
# that hold are written to the planner at once; rows refused stay as typed, the
# reason under the row, and are kept until they hold or the changes are discarded.
# What the server itself changes (the data's values added, a value that reports
# pick put back) is drawn again; the page takes no press until it is.

# Where a list comes from, in words (study_codelists()'s `from`)
.scl_from_words <- c(series = "As the series has it", changed = "The series', changed in this study",
                     added = "Added in this study", define = "define.xml")

# The Data tab's page.  (an output has no box of its own: each stands in one)
.scl_page <- function(t, head) {
  title <- t("codelists: code list")
  bslib::nav_panel(
    title, value = "codelists",
    head(title, t("The values of a variable, their order and their labels, for every report of the study. A report with a code list of its own uses its own. A series' list that you change is written whole into the study; the series stays as it is. The colours and shapes of figures are written in spec/defaults.yml.")),
    shiny::tags$style(shiny::HTML(.scl_css)),
    bslib::layout_columns(
      col_widths = c(5, 7),
      shiny::div(.btn("scl_new", t("+ Add a list"), class = "btn-sm btn-primary mb-1"),
                 DT::DTOutput("scl_list", height = "auto", fill = FALSE)),
      shiny::div(class = "card scl-card", shiny::div(shiny::uiOutput("scl_head")), shiny::div(class = "px-3", shiny::uiOutput("scl_used")),
                 shiny::div(class = "px-3 pb-3", shiny::uiOutput("scl_rows")))),
    shiny::tags$script(shiny::HTML(.scl_js)))
}

# The lists as the table shows them
.scl_table <- function(d, t) {
  used <- lengths(strsplit(ifelse(is.na(d$used_by), "", d$used_by), " | ", fixed = TRUE))
  v <- data.frame(d$name, d$n, t(unname(.scl_from_words[d$from])), ifelse(d$from == "define", "-", used), stringsAsFactors = FALSE)
  names(v) <- t(c("Name", "Number of values", "From", "Reports that use it"))
  v
}

# The card's head: the list, where it comes from, and its one button.  `vars`: a
# new list's variables to choose from, or those a define's list can be written for
.scl_head <- function(name, from, vars, t) {
  select <- function(id) shiny::tags$select(id = id, class = "form-select form-select-sm w-auto", lapply(vars, shiny::tags$option))
  shiny::div(
    class = "card-header d-flex align-items-center gap-2",
    if (is.null(name)) shiny::tagList(
      shiny::tags$label(`for` = "scl_var", t("Variable")),
      shiny::selectizeInput("scl_var", NULL, c(stats::setNames("", t("Choose")), vars), width = "16rem")) else shiny::tagList(
        shiny::strong(name), shiny::span(class = "small text-muted", t(unname(.scl_from_words[from])))),
    shiny::span(class = "ms-auto"),
    if (is.null(name)) .btn("scl_cancel", t("Cancel"), class = "btn-sm btn-outline-secondary") else switch(
      from,
      changed = .btn("scl_reset", t("Back to the series' list"), class = "btn-sm btn-outline-secondary"),
      added = .btn("scl_reset", t("Delete"), class = "btn-sm btn-outline-danger"),
      define = if (length(vars)) shiny::tagList(
        if (length(vars) > 1L) select("scl_copy_var"),
        .btn("scl_copy", t("Copy to the study's lists"), class = "btn-sm btn-outline-primary"))))
}

# Which reports use the list: `d`, its row of study_codelists(); `named`, those
# that name it; `unknown`, those whose program was not made yet, so not counted
.scl_used_ui <- function(d, named, unknown, t) {
  used <- if (!is.na(d$used_by)) strsplit(d$used_by, " | ", fixed = TRUE)[[1L]]
  by_name <- if (d$from == "changed") setdiff(used, named)
  ids <- function(x) if (length(x)) paste(x, collapse = ", ") else t("none")
  shiny::tagList(
    shiny::div(class = "small text-muted mt-3", sprintf(t("Reports that use it: %s"), ids(setdiff(used, by_name)))),
    if (length(by_name)) shiny::div(
      class = "alert alert-warning py-1 px-2 my-1 small",
      sprintf(t("It is the study's list now, so these reports use it too: %s"), ids(by_name))),
    if (length(unknown)) shiny::div(
      class = "small text-muted", sprintf(t("%d reports are not counted yet. Save the study to count them."), length(unknown))))
}

# A define's list: shown only, and why.  `own`: the study's lists of its variables
.scl_define_ui <- function(own, t) {
  shiny::div(
    class = "small text-muted mt-3", t("A list of define.xml is shown only."),
    lapply(own, function(nm) {
      link <- shiny::tags$button(type = "button", class = "btn btn-link btn-sm p-0 align-baseline", `data-scl-go` = nm, nm)
      shiny::HTML(sprintf(t("The study has its own list %s."), as.character(link)))
    }))
}

# One row: `was`, its value as the study has it (none: a new row)
.scl_row <- function(value, label, was, error, t) {
  cell <- function(class, x, what) shiny::tags$input(
    type = "text", class = paste("form-control form-control-sm", class, if (nzchar(error) && class == "scl-v") "is-invalid"),
    value = x, `aria-label` = t(what))
  b <- function(do, x, what) shiny::tags$button(
    type = "button", class = "btn btn-sm btn-outline-secondary py-0 px-1", `data-scl` = do, title = t(what), `aria-label` = t(what), x)
  shiny::div(
    class = "scl-row", `data-was` = was, shiny::span(class = "scl-n text-muted"), cell("scl-v", value, "Value"), cell("scl-l", label, "Label"),
    shiny::span(class = "text-nowrap", b("up", "\u2191", "Move up"), b("down", "\u2193", "Move down"), b("del", "\u00d7", "Delete")),
    shiny::div(class = "scl-err text-danger small", error))
}

# The rows `x` (value, label, was, error) and the buttons under them.  `n`: which
# drawing it is, sent back with the rows
.scl_rows_ui <- function(x, n, edit, t) {
  shiny::div(
    id = "scl_box", `data-drawn` = n,
    shiny::div(class = "scl-row scl-top small fw-bold", shiny::span(class = "scl-n"), shiny::span(paste(t("Value"), "(value)")),
               shiny::span(paste(t("Label"), "(label)"))),
    shiny::div(class = "scl-rows", lapply(seq_len(nrow(x)), function(i) {
      if (edit) .scl_row(x$value[i], x$label[i], x$was[i], x$error[i], t) else shiny::div(
        class = "scl-row", shiny::span(class = "scl-n text-muted"), shiny::span(x$value[i]), shiny::span(x$label[i]))
    })),
    if (edit) shiny::div(class = "scl-note text-danger small"),
    if (edit) shiny::tagList(
      shiny::tags$template(.scl_row("", "", "", "", t)),
      shiny::div(class = "d-flex gap-3 mt-2",
                 shiny::tags$button(type = "button", class = "btn btn-sm btn-link px-0", `data-scl` = "add", t("+ Add a row")),
                 shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", `data-scl` = "data", t("Add the data's values")))))
}

# Run in app_server()'s environment (.srv_part())
.srv_study_codelists <- function() {
  # (read when its page is looked at: the planner changes at every edit)
  scl_shown <- shiny::reactive(has_study() && identical(input$nav, "study_data") &&
                                 identical(input$data_nav, "codelists"))
  scl_lists <- shiny::reactive({
    shiny::req(scl_shown())
    d <- guarded(study_codelists(rv$p))
    # (a define's list of the name of one of the study's: that one is the list)
    k <- !duplicated(d$name)
    if (all(k)) d else structure(d[k, , drop = FALSE], uses = attr(d, "uses"), unknown = attr(d, "unknown"))
  })
  # the list on the right: NULL, its name, or "" for a new one
  scl_at <- shiny::reactiveVal(NULL)
  # by list, the rows typed that were refused ("": a new list's)
  scl_typed <- shiny::reactiveVal(list())
  # what the rows are drawn from; `scl_page$rows`: what the page has since
  scl_drawn <- shiny::reactiveVal(NULL)
  scl_page <- new.env(parent = emptyenv())
  scl_of <- function(name) {
    d <- scl_lists()
    d[match(name, d$name), , drop = FALSE]
  }
  scl_have <- function(name) study_codelist(rv$p, name)[c("value", "label")]
  # (a list has no empty name)
  scl_key <- function(name) if (nzchar(name)) name else "new list"
  scl_keep <- function(name, rows) {
    x <- scl_typed()
    x[[scl_key(name)]] <- rows
    scl_typed(x)
  }
  scl_kept <- function(name) scl_typed()[[scl_key(name)]]
  # the page's rows as the study has them: no empty row, a label always
  scl_said <- function(x) {
    x$label <- ifelse(nzchar(trimws(x$label)), x$label, x$value)
    x <- x[nzchar(trimws(x$value)), c("value", "label")]
    rownames(x) <- NULL
    x
  }
  scl_draw <- function(rows) {
    scl_page$rows <- scl_said(rows)
    scl_page$n <- (scl_page$n %||% 0L) + 1L
    scl_drawn(list(rows = rows, n = scl_page$n))
  }
  scl_show <- function(name) {
    scl_at(name)
    if (is.null(name)) return(scl_drawn(NULL))
    rows <- scl_kept(name)
    if (is.null(rows)) {
      rows <- if (nzchar(name)) scl_have(name) else data.frame(value = "", label = "")
      rows$was <- rows$value
      rows$error <- ""
    }
    scl_draw(rows)
  }
  scl_shown_table <- .changed_only(shiny::reactive({
    d <- scl_lists()
    if (!is.null(d)) .scl_table(d, t)
  }))
  output$scl_list <- DT::renderDT({
    d <- scl_shown_table()
    shiny::req(!is.null(d))
    at <- match(shiny::isolate(scl_at()) %||% NA_character_, d[[1L]])
    .dt(d, selection = list(mode = "single", selected = if (!is.na(at)) at),
        language = list(emptyTable = t("The study has no code list.")),
        columnDefs = list(list(className = "dt-right", targets = 3L)))
  })
  shiny::observeEvent(input$scl_list_rows_selected, {
    name <- scl_lists()$name[input$scl_list_rows_selected]
    if (length(name) && !identical(name, scl_at())) scl_show(name)
  })
  # the study's list is another one than the page has (changes discarded, an
  # edit made elsewhere): drawn again; gone: no list
  shiny::observeEvent(scl_lists(), {
    name <- scl_at()
    if (is.null(name) || !nzchar(name)) return()
    if (is.na(scl_of(name)$name)) return(scl_show(NULL))
    if (is.null(scl_kept(name)) && !identical(scl_have(name), scl_page$rows)) scl_show(name)
  })
  shiny::observeEvent(list(study_open(), rv$discard_ver), {
    scl_typed(list())
    scl_show(NULL)
  }, ignoreInit = TRUE)
  # (asked about before the study is left, and said at a save)
  scl_unfinished <- function() {
    x <- scl_typed()
    unlist(lapply(names(x), function(nm) {
      k <- which(nzchar(x[[nm]]$error))
      name <- if (nm == "new list") t("being added") else nm
      if (length(k)) sprintf(t("Row %s of the code list %s is not taken yet."), paste(k, collapse = ", "), name) else
        sprintf(t("The code list %s is not taken yet."), name)
    }))
  }
  # the study's variables with no list of its own, by name, their datasets in words
  scl_vars <- function() {
    ds <- .study_rows(rv$p, "datasets")$dataset
    cols <- lapply(stats::setNames(nm = ds), dataset_columns)
    v <- split(rep(ds, lengths(cols)), factor(unlist(cols), unique(unlist(cols))))
    v <- v[sort(setdiff(names(v), names(rv$p$spec$study$codelists)))]
    stats::setNames(names(v), sprintf("%s (%s)", names(v), vapply(v, paste, "", collapse = ", ")))
  }
  output$scl_head <- shiny::renderUI({
    name <- scl_at()
    if (is.null(name)) return(shiny::p(class = "small text-muted m-3", t("Click a list to see its values.")))
    if (!nzchar(name)) return(.scl_head(NULL, NULL, shiny::isolate(scl_vars()), t))
    d <- scl_of(name)
    shiny::req(!is.na(d$name))
    .scl_head(name, d$from, if (d$from == "define") .scl_define_vars(rv$p, name)$free, t)
  })
  output$scl_used <- shiny::renderUI({
    name <- scl_at()
    shiny::req(name)
    d <- scl_of(name)
    shiny::req(!is.na(d$name))
    if (d$from == "define") return(.scl_define_ui(.scl_define_vars(rv$p, name)$own, t))
    uses <- attr(scl_lists(), "uses")
    .scl_used_ui(d, uses$output_id[uses$list == name], attr(scl_lists(), "unknown"), t)
  })
  output$scl_rows <- shiny::renderUI({
    x <- scl_drawn()
    shiny::req(x)
    name <- shiny::isolate(scl_at())
    .scl_rows_ui(x$rows, x$n, !nzchar(name) || !identical(shiny::isolate(scl_of(name)$from), "define"), t)
  })
  shiny::observeEvent(input$scl_new, {
    scl_show("")
  })
  shiny::observeEvent(input$scl_cancel, {
    scl_keep("", NULL)
    scl_show(NULL)
  })
  # The rows `x` (value, label, was) as the list `name`: written, or why not
  # (`errors`: list(row =, gone =, text =) each; `gone`: a value taken away)
  scl_write <- function(name, x) {
    bad <- function(text, row = NULL, gone = NULL) list(list(row = row, gone = gone, text = text))
    full <- nzchar(trimws(x$value))
    k <- which(!full & nzchar(trimws(x$label)))
    if (length(k)) return(bad(t("Type the value."), row = k[1L]))
    k <- which(full & duplicated(x$value))
    if (length(k)) return(bad(sprintf(t("%s is in the list twice."), x$value[k[1L]]), row = k[1L]))
    if (!any(full)) return(bad(t("A list has at least one value.")))
    tryCatch({
      rv$p <- .scl_set_rows(rv$p, name, x[full, , drop = FALSE])
      NULL
    }, scl_in_use = function(e) lapply(e$codes, function(v) {
      at <- match(v, x$was)
      list(row = if (!is.na(at)) at, gone = if (is.na(at)) v,
           text = sprintf(t("%s stays in the list: the reports %s pick it. Take it out of their code lists first."),
                          v, paste(e$output_id[e$code == v], collapse = ", ")))
    }), error = function(e) bad(.error_text(e, t)))
  }
  # The page's rows taken, or refused and said there.  A list being added is the
  # study's once it has its variable and a value.  `draw`: rows the page has not
  scl_take <- function(x, draw = FALSE) {
    name <- scl_at()
    new <- !nzchar(name)
    to <- if (new) input$scl_var %||% "" else name
    write <- function() if (nzchar(to)) scl_write(to, x) else list(list(text = t("Choose the variable first.")))
    x$error <- rep("", nrow(x))
    errors <- write()
    # (a value taken away that reports pick: put back where it was, its reason
    # with it, and the rest of the change taken)
    back <- Filter(function(e) !is.null(e$gone), errors)
    if (length(back)) {
      have <- scl_have(name)
      for (e in back) {
        k <- match(e$gone, have$value)
        x <- rbind(x[seq_len(nrow(x)) < k, ], data.frame(have[k, ], was = e$gone, error = e$text), x[seq_len(nrow(x)) >= k, ])
      }
      errors <- write()
    }
    for (e in errors) if (!is.null(e$row)) x$error[e$row] <- e$text
    scl_keep(name, if (length(errors)) x)
    if (!length(errors)) {
      scl_page$rows <- scl_said(x)
      if (new) scl_at(to)
    }
    if (draw || length(back)) scl_draw(x) else scl_say(errors)
  }
  # the answer to the page: what is wrong, and where
  scl_say <- function(errors = NULL, taken = !length(errors)) {
    session$sendCustomMessage("scl-said", list(seq = input$scl_do$seq, taken = taken, errors = lapply(errors, function(e) e[lengths(e) > 0L])))
  }
  shiny::observeEvent(input$scl_var, {
    x <- scl_kept("")
    if (identical(scl_at(), "") && nzchar(input$scl_var) && !is.null(x)) scl_take(x, draw = TRUE)
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$scl_do, {
    name <- scl_at()
    # (rows that came after the list, or the study, was another one)
    if (is.null(name) || !has_study() || !identical(as.integer(input$scl_do$drawn), scl_page$n)) return()
    get <- function(k) vapply(input$scl_do$rows, function(r) r[[k]] %||% "", "")
    x <- data.frame(value = get("value"), label = get("label"), was = get("was"), stringsAsFactors = FALSE)
    vars <- if (nzchar(name)) .scl_vars_of(rv$p, name) else input$scl_var
    if (!identical(input$scl_do$do, "data") || !any(nzchar(vars))) return(scl_take(x))
    v <- guarded(.scl_data_values(rv$p, rv$study$path, vars, dataset_columns))
    add <- setdiff(v, x$value)
    if (length(add) && length(add) <= .scl_most) {
      x <- rbind(x[nzchar(trimws(paste0(x$value, x$label))), ], data.frame(value = add, label = add, was = ""))
      return(scl_take(x, draw = TRUE))
    }
    # (nothing added: the page's rows stay as they are)
    scl_say(taken = FALSE)
    if (is.null(v)) return()
    vars <- paste(vars, collapse = ", ")
    if (!length(v)) notify(sprintf(t("No dataset of the study has values of %s."), vars), "warning") else
      if (!length(add)) notify(t("The list has every value of the data.")) else
        notify(sprintf(t("%s has %d values that are not in the list: too many for a code list. Nothing is added."), vars, length(add)), "warning")
  })
  shiny::observeEvent(input$scl_reset, {
    name <- scl_at()
    shiny::req(name)
    p2 <- tryCatch(reset_study_codelist(rv$p, name), scl_in_use = function(e) {
      notify(sprintf(t("%s stays: the reports %s pick it or its values. Take it out of their code lists first."),
                     name, paste(unique(e$output_id), collapse = ", ")), "warning")
      NULL
    }, error = function(e) {
      notify(.error_text(e, t), "error")
      NULL
    })
    if (is.null(p2)) return()
    scl_keep(name, NULL)
    rv$p <- p2
  })
  shiny::observeEvent(input$scl_copy, {
    from <- scl_at()
    vars <- .scl_define_vars(rv$p, from)$free
    to <- if (length(vars) > 1L) input$scl_copy_var else vars
    if (!length(to) || !to %in% vars) return()
    p2 <- guarded(set_study_codelist(rv$p, to, study_codelist(rv$p, from)))
    if (is.null(p2)) return()
    rv$p <- p2
    scl_show(to)
  })
  shiny::observeEvent(input$scl_go, if (input$scl_go %in% scl_lists()$name) scl_show(input$scl_go))
  # (the row of the list on the right, when it was not chosen by a click)
  shiny::observeEvent(list(scl_at(), scl_shown_table()), {
    at <- match(scl_at() %||% NA_character_, scl_shown_table()[[1L]])
    if (!identical(at, input$scl_list_rows_selected %||% NA_integer_)) {
      DT::selectRows(DT::dataTableProxy("scl_list"), if (!is.na(at)) at)
    }
  })
  .srv_keep(environment())
}

.scl_css <- "
.scl-row{display:grid;grid-template-columns:1.5rem 1fr 1fr 5.5rem;gap:.25rem .5rem;align-items:center;margin-top:.35rem}
.scl-n{text-align:right}
.scl-rows{counter-reset:scl}
.scl-rows .scl-n::before{counter-increment:scl;content:counter(scl)}
.scl-err{grid-column:2/-1}
.scl-err:empty,.scl-note:empty{display:none}
.scl-card .card-header .form-group{margin:0}
#scl_list table{font-size:.875rem}
#scl_list td,#scl_list th{padding:.3rem .5rem}"

.scl_js <- "
(function() {
  var sent = {}, seq = 0;
  function rows() { return $('#scl_box .scl-rows > .scl-row').toArray(); }
  function val(r, k) { return r.querySelector(k).value; }
  // (the server may put rows in: no press until it has answered)
  function send(what, waits) {
    var r = rows(), box = document.getElementById('scl_box'); seq += 1;
    sent[seq] = { box: box, rows: r, values: r.map(function(x) { return val(x, '.scl-v'); }) };
    box.inert = !!waits;
    Shiny.setInputValue('scl_do', { do: what, seq: seq, drawn: Number(box.getAttribute('data-drawn')),
      rows: r.map(function(x) { return { value: val(x, '.scl-v'), label: val(x, '.scl-l'), was: x.getAttribute('data-was') }; }) }, { priority: 'event' });
  }
  function say(r, text) {
    r.querySelector('.scl-err').textContent = text;
    r.querySelector('.scl-v').classList.toggle('is-invalid', !!text);
  }
  $(document).off('.scl')
    .on('click.scl', '[data-scl-go]', function() { Shiny.setInputValue('scl_go', this.getAttribute('data-scl-go'), { priority: 'event' }); })
    .on('change.scl', '#scl_box input', function() { send('edit'); })
    .on('click.scl', '#scl_box [data-scl]', function() {
      var what = this.getAttribute('data-scl'), r = this.closest('.scl-row');
      if (what === 'data') return send('data', true);
      if (what === 'add') {
        var n = document.querySelector('#scl_box template').content.firstElementChild.cloneNode(true);
        $('#scl_box .scl-rows').append(n); n.querySelector('.scl-v').focus(); return;
      }
      if (what === 'up') { if (!r.previousElementSibling) return; r.parentNode.insertBefore(r, r.previousElementSibling); }
      if (what === 'down') { if (!r.nextElementSibling) return; r.parentNode.insertBefore(r.nextElementSibling, r); }
      if (what === 'del') r.remove(); else this.focus();
      send('edit', what === 'del');
    });
  Shiny.addCustomMessageHandler('scl-said', function(x) {
    var s = sent[x.seq]; if (!s) return;
    delete sent[x.seq];
    s.box.inert = false;
    if (x.taken) s.rows.forEach(function(r, i) { r.setAttribute('data-was', s.values[i]); });
    else if (!x.errors.length) return;
    rows().forEach(function(r) { say(r, ''); });
    $('#scl_box .scl-note').text('');
    x.errors.forEach(function(e) { if (e.row != null) say(s.rows[e.row - 1], e.text); else $('#scl_box .scl-note').text(e.text); });
  });
})();"
