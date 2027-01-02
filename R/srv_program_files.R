# The Study tab's Program files (1-9-2 to 1-9-4): the study's R files in one
# full-screen dialog, a list on the left and the chosen file's text on the
# right (R/program_files.R reads and writes them).
# Checked for size and speed: 2027-01-02
#
# The text is the page's own (no Shiny input): every button sends what it
# does and the text as it stands (input$pf_do), so an answer is for the text
# that is seen.  A button that leaves a changed text asks first.

.pf_groups <- c(user = "Study code", functions = "ARD functions", company = "Company code",
                made = "Made by tflplanner (read only)")

# A button of the dialog: what it does (`do`), for which file
.pf_btn <- function(do, label, class, file = NULL, ...) {
  shiny::tags$button(type = "button", class = paste("btn btn-sm", class), `data-pf` = do, `data-file` = file, label, ...)
}

.pf_dialog <- function(study_id, t) {
  m <- shiny::modalDialog(
    title = NULL, size = "xl", easyClose = FALSE, footer = NULL,
    shiny::tags$style(shiny::HTML(.pf_css)),
    shiny::div(class = "pf-head", shiny::h5(class = "m-0", t("Program files"), shiny::span(class = "text-muted small", study_id)),
               shiny::tags$button(type = "button", class = "btn-close", `data-pf` = "close", `aria-label` = t("Close"))),
    # (an output has no box of its own: each stands in one)
    shiny::div(class = "pf-body", shiny::div(class = "pf-list", shiny::uiOutput("pf_list")),
               shiny::div(class = "pf-ed", shiny::uiOutput("pf_ask"), shiny::uiOutput("pf_edit"))),
    shiny::tags$script(shiny::HTML(.pf_js)))
  htmltools::tagQuery(m)$find(".modal-dialog")$addClass("modal-fullscreen pf-dialog")$allTags()
}

# The list; `add`: NULL, or the name typed so far and what is wrong with it
.pf_list <- function(files, at, add, t) {
  short <- function(p) substring(p, nchar(dirname(.study_setup_path())) + 2L)
  lapply(names(.pf_groups), function(g) {
    f <- files$path[files$group == g]
    if (!length(f) && g != "user") return(NULL)
    shiny::tagList(
      shiny::h6(t(.pf_groups[[g]]), if (g == "user") .pf_btn("add_form", t("+ Add"), "btn-outline-primary py-0")),
      if (g == "user" && !is.null(add)) shiny::tagList(
        shiny::div(class = "d-flex gap-1 my-1",
                   shiny::tags$input(type = "text", class = "form-control form-control-sm pf-name", `aria-label` = t("File name"),
                                     placeholder = "derive_ady.R", value = add$name, autofocus = NA),
                   .pf_btn("add", t("Add"), "btn-primary text-nowrap")),
        if (!is.null(add$error)) shiny::div(class = "text-danger small", add$error)),
      lapply(f, function(p) shiny::tags$button(
        type = "button", class = paste("pf-f", if (identical(p, at)) "on"), `data-pf` = "open", `data-file` = p, short(p))))
  })
}

# The file's name and buttons, and its text
.pf_edit <- function(x, t) {
  own <- startsWith(x$path, paste0(.user_dir(), "/"))
  shiny::tagList(
    shiny::div(class = "pf-bar", shiny::code(x$path),
               shiny::span(class = "badge text-bg-warning pf-changed", hidden = NA, t("Not saved")),
               shiny::span(class = "ms-auto"),
               if (x$edit) shiny::tagList(
                 if (own) .pf_btn("delete", t("Delete"), "btn-outline-danger", x$path),
                 .pf_btn("revert", t("Revert"), "btn-outline-secondary", disabled = NA),
                 .pf_btn("save", t("Save"), "btn-primary", x$path, disabled = NA))),
    # (the first line end after <textarea> is no part of its text)
    shiny::tags$textarea(class = "form-control pf-text", spellcheck = "false", `aria-label` = x$path, `data-file` = x$path,
                         readonly = if (!x$edit) NA, paste0("\n", x$text)))
}

# What is asked or said above the text.  `k`: "leave" (a changed text is left),
# "delete", "changed" (the file was changed outside), or "note" (`text`)
.pf_ask <- function(k, file, text, t) {
  box <- function(class, words, ...) shiny::div(
    class = paste("alert py-2 px-3 mb-2 d-flex align-items-center gap-2", class), role = "alert",
    shiny::span(class = "me-auto", words), ...)
  switch(k,
    leave = box("alert-warning", sprintf(t("%s has changes that are not saved."), file),
                .pf_btn("leave_save", t("Save"), "btn-primary text-nowrap", file),
                .pf_btn("leave_drop", t("Discard the changes"), "btn-outline-danger text-nowrap", file),
                .pf_btn("stay", t("Cancel"), "btn-outline-secondary text-nowrap", file)),
    delete = box("alert-warning", sprintf(t("Delete %s? Its source() line in study_user.R goes too. A copy stays in programs/.edited/."), file),
                 .pf_btn("delete_ok", t("Delete"), "btn-danger text-nowrap", file),
                 .pf_btn("stay", t("Cancel"), "btn-outline-secondary text-nowrap", file)),
    changed = box("alert-danger", sprintf(t("%s was changed in another program after it was opened here, so it was not saved. Copy what you need from the text below before you read the file again."), file),
                  .pf_btn("reread", t("Read the file again"), "btn-outline-danger text-nowrap", file)),
    note = box("alert-danger", text))
}

# Run in app_server()'s environment (.srv_part())
.srv_program_files <- function() {
  # `file`: the one shown, as read; `ask`: list(kind, file, text), what is asked;
  # `next_do`: the button pressed before the question; `add`: the new file's form
  pf <- shiny::reactiveValues(file = NULL, ask = NULL, next_do = NULL, add = NULL, files = NULL, ver = 0L)
  # the file as last saved: what the next save is held to (pf$file draws the field)
  pf_kept <- shiny::reactiveVal(NULL)
  output$pf_counts <- shiny::renderUI({
    pf$ver
    shiny::req(has_study())
    n <- table(factor(.program_files(rv$study$path)$group, names(.pf_groups)))
    shiny::span(class = "text-muted small", sprintf(t("%d study code, %d ARD functions"), n[["user"]], n[["functions"]]))
  })
  output$pf_list <- shiny::renderUI(.pf_list(pf$files, pf$file$path, pf$add, t))
  output$pf_edit <- shiny::renderUI({
    shiny::req(pf$file)
    .pf_edit(pf$file, t)
  })
  output$pf_ask <- shiny::renderUI(if (!is.null(pf$ask)) .pf_ask(pf$ask$kind, pf$ask$file, pf$ask$text, t))
  pf_show <- function(path) {
    files <- .program_files(rv$study$path)
    if (!nrow(files)) return()
    at <- match(path, files$path)
    # (deleted outside since the list was read: the list says so, the study's own code is shown)
    if (is.na(at)) at <- 1L
    x <- guarded(.program_file_read(rv$study$path, files$path[at], files$group[at]))
    if (is.null(x)) return()
    pf$files <- files
    pf$ask <- pf$next_do <- pf$add <- NULL
    pf$file <- x
    pf_kept(x)
  }
  shiny::observeEvent(input$pf_open, {
    shiny::req(has_study())
    pf$file <- NULL
    pf_show(.study_user_path())
    shiny::showModal(.pf_dialog(rv$study$meta$study_id, t))
  })
  # A file written or taken away: the marks of what runs it, the packages it
  # attaches and the functions list are looked at again
  pf_written <- function() {
    .use_study(rv$study$path)
    .trial_look(current_study())
    trial_ver(trial_ver() + 1L)
    rv$status_ver <- rv$status_ver + 1L
    rv$ard_ver <- rv$ard_ver + 1L
    own_ver(own_ver() + 1L)
    pf$ver <- pf$ver + 1L
  }
  # `expr` done; refused: why, above the text, and FALSE
  pf_try <- function(expr) {
    tryCatch({
      expr
      TRUE
    }, error = function(e) {
      why <- if (inherits(e, "program_file_refused")) e$why else ""
      pf$ask <- if (why == "changed") list(kind = "changed", file = e$file) else list(kind = "note", text = switch(why,
        parse = if (is.null(e$line)) sprintf(t("%s is not saved: the code ends too early. Look for a bracket or a quote that is not closed."), e$file) else
          sprintf(t("%s is not saved: R cannot read line %d (%s)."), e$file, e$line, conditionMessage(e)),
        encoding = sprintf(t("%s is not changed: its text is not UTF-8. Save it as UTF-8 in the editor it was written with."), e$file),
        read = sprintf(t("Not deleted: the study's code still reads %s. Take that out first."), e$file),
        .error_text(e, t)))
      FALSE
    })
  }
  # (the text stays as it is on the page: only what it is compared with is new)
  pf_save <- function(text) {
    now <- NULL
    if (!pf_try(now <- .program_file_write(rv$study$path, pf_kept(), text))) return(FALSE)
    pf$ask <- pf$next_do <- NULL
    pf_kept(now)
    session$sendCustomMessage("pf-saved", text)
    pf_written()
    TRUE
  }
  pf_do <- function(x) {
    root <- rv$study$path
    at <- pf_kept()
    switch(x$do,
      open = pf_show(x$file),
      add_form = {
        pf$ask <- pf$next_do <- NULL
        pf$add <- list(name = "")
      },
      add = {
        name <- .program_file_name(x$name)
        bad <- .program_file_name_problem(root, name)
        if (!is.null(bad)) {
          pf$add <- list(name = x$name, error = t(bad))
          return()
        }
        path <- NULL
        if (!pf_try(path <- .program_file_add(root, name))) return()
        pf_written()
        pf_show(path)
      },
      delete = pf$ask <- list(kind = "delete", file = at$path),
      delete_ok = {
        pf$ask <- NULL
        if (!pf_try(.program_file_delete(root, at$path))) return()
        pf_written()
        pf_show(.study_user_path())
      },
      reread = {
        pf$file <- NULL
        pf_show(at$path)
      },
      close = {
        shiny::removeModal()
        pf$file <- pf$ask <- pf$next_do <- pf$add <- NULL
      })
  }
  shiny::observeEvent(input$pf_do, {
    x <- input$pf_do
    # (no file could be shown: the dialog can be closed)
    if (is.null(pf$file) && identical(x$do, "close")) return(pf_do(x))
    at <- pf_kept()
    # (a press that came after the file, or the study, was another one)
    if (is.null(at) || !has_study() || !identical(x$shown, at$path)) return()
    changed <- at$edit && !identical(x$text, at$text) && !identical(paste0(x$text, "\n"), at$text)
    if (x$do %in% c("open", "add_form", "add", "close") && changed) {
      pf$next_do <- x
      pf$ask <- list(kind = "leave", file = at$path)
      return()
    }
    switch(x$do,
      save = pf_save(x$text),
      stay = pf$ask <- pf$next_do <- NULL,
      leave_save = {
        then <- pf$next_do
        if (!is.null(then) && pf_save(x$text)) pf_do(then)
      },
      leave_drop = {
        then <- pf$next_do
        if (is.null(then)) return()
        # (the field drawn again, with the file as it is on disk)
        pf$file <- NULL
        pf_show(if (identical(then$do, "open")) then$file else at$path)
        if (!identical(then$do, "open")) pf_do(then)
      },
      pf_do(x))
  })
}

.pf_css <- "
.pf-dialog .modal-body{display:flex;flex-direction:column;padding:0}
.pf-head{display:flex;align-items:center;justify-content:space-between;padding:.6rem 1rem}
.pf-head h5 span{margin-left:.5rem}
.pf-body{display:flex;gap:1rem;flex:1;min-height:0;padding:.25rem 1rem .75rem}
.pf-list{flex:0 0 270px;overflow:auto;border-right:1px solid var(--bs-border-color,#dee2e6);padding-right:.75rem}
.pf-list h6{font-size:.8rem;color:#6c757d;margin:.9rem 0 .25rem;display:flex;align-items:center;justify-content:space-between}
.pf-list h6:first-child{margin-top:0}
.pf-f{display:block;width:100%;text-align:left;border:0;background:none;color:inherit;padding:.25rem .5rem;border-radius:.25rem;font-size:.9rem;overflow-wrap:anywhere}
.pf-f:hover{background:var(--bs-tertiary-bg,#f6f7f9)}
.pf-f.on{background:var(--bs-primary,#0d6efd);color:#fff}
.pf-ed{flex:1;min-width:0;display:flex;flex-direction:column}
.pf-ed>#pf_ask,.pf-ed>#pf_edit{display:contents}
.pf-bar{display:flex;align-items:center;gap:.5rem;margin-bottom:.5rem}
.pf-text{flex:1;font-family:Consolas,'DejaVu Sans Mono',monospace;font-size:.85rem;line-height:1.45;resize:none;white-space:pre;overflow:auto}
.pf-text[readonly]{background:#f5f6f7}"

.pf_js <- "
(function() {
  function text() { return document.querySelector('.pf-text'); }
  function look() {
    var x = text(); if (!x) return;
    var changed = x.value !== x.defaultValue;
    $('.pf-changed').prop('hidden', !changed);
    $('.pf-bar [data-pf=revert], .pf-bar [data-pf=save]').prop('disabled', !changed);
  }
  $(document).off('.pf')
    .on('input.pf', '.pf-text', look)
    .on('keydown.pf', '.pf-name', function(e) { if (e.key === 'Enter') $('[data-pf=add]').trigger('click'); })
    .on('click.pf', '[data-pf]', function() {
      var x = text(), what = this.getAttribute('data-pf');
      if (!x && what !== 'close') return;
      if (what === 'revert') { x.value = x.defaultValue; look(); return; }
      Shiny.setInputValue('pf_do', { do: what, file: this.getAttribute('data-file'), shown: x ? x.getAttribute('data-file') : '',
        name: $('.pf-name').val() || '', text: x ? x.value : '' }, { priority: 'event' });
    });
  Shiny.addCustomMessageHandler('pf-saved', function(saved) { var x = text(); if (x) { x.defaultValue = saved; look(); } });
  if (!window.pfLeave && !/RStudio/i.test(navigator.userAgent)) {
    window.pfLeave = true;
    window.addEventListener('beforeunload', function(e) {
      var x = text();
      if (x && x.value !== x.defaultValue) { e.preventDefault(); e.returnValue = ''; }
    });
  }
})();"
