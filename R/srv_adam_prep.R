# The Data tab's ADaM pre-processing (1-11-2): three steps on one card, done in
# their order once a program -- blanks as NA (always), the levels of a define
# (R/adam_levels.R), the R of a dataset (R/dataset_then.R).
# Checked for size and speed: 2027-01-02
#
# Every press and every edit is an edit of the study, written by its save.  The
# ticks are the server's: a press is sent, and the card drawn with what came of
# it.  Code that is refused stays as typed, the reason under it, and is kept
# until it reads or the changes are discarded; the code before it is used.

# The Data tab's page.  (an output has no box of its own: each stands in one)
.adp_page <- function(t) bslib::nav_panel(
  t("ADaM pre-processing"), value = "adam_levels",
  shiny::tags$style(shiny::HTML(.adp_css)),
  bslib::layout_columns(
    col_widths = bslib::breakpoints(sm = 12, lg = 8),
    shiny::div(
      class = "card", id = "adp_card",
      shiny::div(class = "card-header", with_tip(
        t("ADaM pre-processing"),
        t("Done in this order, once in each program, by the study's setup (programs/study_setup.R). The programs read the result, study$adam; study$adam_org is the file as it is. A report's own levels: / labels: apply after it."))),
      shiny::div(class = "card-body",
                 .adp_step("blank", TRUE, t("1. Blanks (\"\") as NA"), always = TRUE),
                 shiny::hr(), shiny::div(shiny::uiOutput("adp_levels")),
                 shiny::hr(), shiny::div(shiny::uiOutput("adp_then"))))),
  shiny::tags$script(shiny::HTML(.adp_js)))

# A step: its tick, its name, and under it what it is set to
.adp_step <- function(id, on, name, ..., always = FALSE) {
  id <- paste0("adp_", id, "_on")
  shiny::div(
    class = "form-check",
    shiny::tags$input(type = "checkbox", class = "form-check-input", id = id, checked = if (on) NA, disabled = if (always) NA),
    shiny::tags$label(class = "form-check-label fw-bold ms-1", `for` = id, name),
    ...)
}

# What step 2 shows: `on`, the file the levels are of (none: NA), whether it
# changed since it was read, the files to choose from, and the levels' variables
# by dataset
.adp_levels_now <- function(p, study_dir) {
  file <- .adam_levels_state(p)$file
  v <- p$spec$study$adam_meta$variables
  ds <- .study_rows(p, "datasets")$dataset
  v <- v[match(toupper(v$dataset), toupper(ds), 0L) > 0L, , drop = FALSE]
  list(on = .study_adam_levels(p) != "none", file = file, changed = .adam_levels_changed(p, study_dir),
       files = .adam_levels_files(study_dir), vars = split(as.character(v$variable), as.character(v$dataset)))
}

# `x`: .adp_levels_now(); `refused`: list(file, why), a file chosen and not read
.adp_levels_ui <- function(x, on, refused, t) {
  file <- refused$file %||% (if (!is.na(x$file)) x$file else "")
  words <- function(ds) {
    v <- x$vars[[ds]]
    sprintf(t("%s: %d variables (%s)"), ds, length(v), paste(c(utils::head(v, 12L), if (length(v) > 12L) "\u2026"), collapse = ", "))
  }
  .adp_step(
    "levels", on, t("2. Levels of a define"),
    if (on) shiny::div(
      class = "mt-2",
      shiny::div(
        class = "d-flex gap-2 align-items-center",
        shiny::tags$label(`for` = "adp_file", class = "text-nowrap", t("File")),
        shiny::div(class = "flex-grow-1", shiny::selectizeInput(
          "adp_file", NULL, c(stats::setNames("", t("Choose")), union(x$files, if (nzchar(file)) file)), file, width = "100%",
          options = list(create = TRUE, createOnBlur = TRUE))),
        if (.ai_dialog_ok()) .btn("adp_browse", t("Browse..."), class = "btn-sm btn-outline-secondary")),
      if (!is.null(refused)) shiny::div(
        class = "d-flex gap-2 align-items-center small mt-1", shiny::span(class = "flex-grow-1 text-danger", refused$why),
        .btn("adp_reread", t("Read it again"), class = "btn-sm btn-outline-secondary text-nowrap")) else if (x$changed) shiny::div(
        class = "alert alert-warning d-flex gap-2 align-items-center py-1 px-2 my-1 small",
        shiny::span(class = "flex-grow-1", t("The file changed after it was read. The levels read before are in use.")),
        .btn("adp_reread", t("Read it again"), class = "btn-sm btn-outline-secondary text-nowrap")),
      if (x$on) shiny::div(class = "text-muted small", if (length(x$vars)) lapply(names(x$vars), function(ds) shiny::div(words(ds))) else
        t("It names no variable of the study's datasets."))))
}

# Step 3: `rows`, a row a dataset with R (dataset, text, error); `more`, the
# study's other datasets
.adp_then_ui <- function(rows, on, more, t) {
  .adp_step(
    "then", on, t("3. Run R code"),
    if (on) shiny::tagList(
      lapply(seq_len(nrow(rows)), function(i) shiny::div(
        class = "adp-set border rounded p-2 mt-2", `data-adp` = rows$dataset[i],
        shiny::div(
          class = "d-flex gap-2 align-items-center mb-1",
          shiny::tags$code(class = "fw-bold text-body me-auto", paste(rows$dataset[i], "|>")),
          shiny::span(class = "adp-said small text-muted"),
          shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary py-0", `data-do` = "try", t("Try")),
          shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary py-0 px-1", `data-do` = "del",
                             title = t("Delete"), `aria-label` = t("Delete"), "\u00d7")),
        shiny::tags$textarea(
          class = paste("form-control form-control-sm font-monospace", if (nzchar(rows$error[i])) "is-invalid"), spellcheck = "false",
          rows = max(3L, lengths(strsplit(rows$text[i], "\n", fixed = TRUE)) + 1L), `aria-label` = paste(rows$dataset[i], "then"), rows$text[i]),
        shiny::div(class = "adp-err text-danger small", rows$error[i]))),
      if (length(more)) shiny::tags$select(
        id = "adp_add", class = "form-select form-select-sm w-auto mt-2", `aria-label` = t("+ Add a dataset"),
        shiny::tags$option(value = "", t("+ Add a dataset")), lapply(more, shiny::tags$option))))
}

# Run in app_server()'s environment (.srv_part())
.srv_adam_prep <- function() {
  adp_shown <- shiny::reactive(has_study() && identical(input$nav, "study_data") && identical(input$data_nav, "adam_levels"))
  # ---- step 2: the levels of a define
  # ticked with no file yet; the file chosen and not read, and why
  adp_wants <- shiny::reactiveVal(FALSE)
  adp_refused <- shiny::reactiveVal(NULL)
  # (read when its page is looked at: the planner changes at every edit)
  adp_levels_now <- .changed_only(shiny::reactive({
    shiny::req(adp_shown())
    .adp_levels_now(rv$p, rv$study$path)
  }))
  output$adp_levels <- shiny::renderUI({
    x <- shiny::req(adp_levels_now())
    .adp_levels_ui(x, x$on || adp_wants(), adp_refused(), t)
  })
  adp_read <- function(file) {
    adp_refused(NULL)
    p2 <- tryCatch(.adam_levels_apply(rv$p, file, rv$study$path, t = t), error = function(e) {
      adp_refused(list(file = file, why = .error_text(e, t)))
      NULL
    })
    if (is.null(p2)) return()
    rv$p <- p2
    adp_untried()
  }
  shiny::observeEvent(input$adp_levels_press, {
    shiny::req(has_study())
    x <- adp_levels_now()
    adp_refused(NULL)
    if (x$on) {
      rv$p <- .adam_levels_clear(rv$p, rv$study$path)
      adp_untried()
    }
    adp_wants(!x$on && !adp_wants())
    # (the one file there is)
    if (adp_wants() && length(x$files) == 1L) adp_read(x$files)
  })
  # (the field drawn again says the file it was drawn with)
  shiny::observeEvent(input$adp_file, {
    if (identical(input$adp_file, adp_levels_now()$file)) return(adp_refused(NULL))
    if (nzchar(input$adp_file) && !identical(input$adp_file, adp_refused()$file)) adp_read(input$adp_file)
  })
  shiny::observeEvent(input$adp_reread, adp_read(adp_refused()$file %||% .adam_levels_state(rv$p)$file))
  shiny::observeEvent(input$adp_browse, {
    start <- .adam_levels_path(.adam_levels_state(rv$p)$file, rv$study$path)
    if (!file.exists(start)) start <- .ai_browse_start("adam", "", study_dir = rv$study$path)
    f <- guarded(.ai_choose_adam_spec(start, caption = t("ADaM levels: a define.xml or a Define Spec"), xls = TRUE))
    if (length(f) == 1L && !is.na(f)) adp_read(.adam_levels_rel(f, rv$study$path))
  })

  # ---- step 3: the R of a dataset
  # the rows of the page (dataset, text, error): `adp$rows`; drawn when `adp_drawn`
  # counts on.  A row with no text is one being added
  adp <- new.env(parent = emptyenv())
  adp_none <- data.frame(dataset = character(), text = character(), error = character())
  adp$rows <- adp_none
  adp_drawn <- shiny::reactiveVal(0L)
  adp_ticked <- shiny::reactiveVal(FALSE)
  # (said again when it changes: what is not taken is asked about before the study is left)
  adp_open <- shiny::reactiveVal(character())
  adp_rows <- function(rows, draw = TRUE) {
    ds <- .study_rows(rv$p, "datasets")$dataset
    rows <- rows[order(match(rows$dataset, ds)), , drop = FALSE]
    rownames(rows) <- NULL
    adp$rows <- rows
    adp_open(rows$dataset[nzchar(rows$error)])
    if (draw) {
      adp_stop()
      adp_drawn(adp_drawn() + 1L)
    }
  }
  adp_unfinished <- function() if (length(adp_open())) {
    sprintf(t("The R code of %s (ADaM pre-processing) is not taken yet."), paste(adp_open(), collapse = ", "))
  }
  output$adp_then <- shiny::renderUI({
    shiny::req(has_study())
    adp_drawn()
    rows <- adp$rows
    .adp_then_ui(rows, adp_ticked() || nrow(rows) > 0L, setdiff(adp_sets(), rows$dataset), t)
  })
  session$userData$adp_unfinished <- adp_unfinished
  adp_sets <- .changed_only(shiny::reactive({
    shiny::req(has_study())
    ds <- .study_rows(rv$p, "datasets")$dataset
    ds[!is.na(ds)]
  }))
  adp_have <- .changed_only(shiny::reactive({
    shiny::req(has_study())
    .dataset_then(rv$p)
  }))
  # the study's code is another than the page has (changes discarded, a dataset
  # renamed or taken out, an edit made elsewhere): drawn again
  shiny::observeEvent(list(adp_have(), adp_sets()), {
    shiny::req(has_study())
    rows <- adp$rows
    have <- adp_have()
    mine <- rows[rows$dataset %in% adp_sets() & (nzchar(rows$error) | (!nzchar(rows$text) & !rows$dataset %in% have$dataset)), , drop = FALSE]
    have <- have[!have$dataset %in% mine$dataset, , drop = FALSE]
    now <- rbind(mine, data.frame(dataset = have$dataset, text = have$then, error = rep("", nrow(have))))
    now <- now[order(match(now$dataset, adp_sets())), , drop = FALSE]
    rownames(now) <- NULL
    if (!identical(now, rows)) adp_rows(now)
  })
  shiny::observeEvent(list(study_open(), rv$discard_ver), {
    adp_wants(FALSE)
    adp_refused(NULL)
    adp_ticked(FALSE)
    adp_rows(adp_none)
    if (!has_study()) return()
    have <- .dataset_then(rv$p)
    adp_rows(data.frame(dataset = have$dataset, text = have$then, error = rep("", nrow(have))))
  }, ignoreInit = TRUE)
  adp_say <- function(dataset, text = "", error = NULL) {
    session$sendCustomMessage("adp-said", list(dataset = dataset, text = text, error = error))
  }
  # what a try said goes from the datasets whose data is another now: those that read
  # one of `changed` (NULL: all)
  adp_untried <- function(changed = NULL) {
    adp_stop()
    d <- .study_rows(rv$p, "datasets")
    for (i in seq_len(nrow(adp$rows))) {
      ds <- adp$rows$dataset[i]
      if (is.null(changed) || any(changed %in% .tflspec_fn(".datasets_read")(d, ds))) adp_say(ds, error = adp$rows$error[i])
    }
  }
  # (before a save or a try pressed straight from the field)
  shiny::observeEvent(input$adp_edit, {
    k <- match(input$adp_edit$dataset, adp$rows$dataset)
    if (is.na(k) || !has_study()) return()
    rows <- adp$rows
    rows$text[k] <- sub("\\s+$", "", gsub("\r\n?", "\n", input$adp_edit$text))
    p2 <- tryCatch(.dataset_then_set(rv$p, rows$dataset[k], rows$text[k], t), error = function(e) {
      had <- rows$dataset[k] %in% .dataset_then(rv$p)$dataset
      rows$error[k] <<- paste(.error_text(e, t), if (had) t("The code before it is used until it is mended.") else t("It is not run until it is mended."))
      NULL
    })
    if (!is.null(p2)) rows$error[k] <- ""
    adp_rows(rows, draw = FALSE)
    if (is.null(p2)) return(adp_say(rows$dataset[k], error = rows$error[k]))
    rv$p <- p2
    adp_untried(rows$dataset[k])
  }, priority = 20)
  shiny::observeEvent(input$adp_then_press, {
    shiny::req(has_study())
    if (any(nzchar(adp$rows$text))) return(adp_ask(adp$rows$dataset[nzchar(adp$rows$text)]))
    adp_ticked(!(adp_ticked() || nrow(adp$rows)))
    adp_rows(adp_none)
  })
  shiny::observeEvent(input$adp_add, {
    if (!input$adp_add %in% setdiff(adp_sets(), adp$rows$dataset)) return()
    adp_ticked(TRUE)
    adp_rows(rbind(adp$rows, data.frame(dataset = input$adp_add, text = "", error = "")))
  })
  # (the code of these datasets goes, when that is the answer)
  adp_ask <- function(datasets) {
    adp$ask <- datasets
    shiny::showModal(shiny::modalDialog(
      title = t("Delete the R code?"), sprintf(t("The R code of %s is deleted."), paste(datasets, collapse = ", ")),
      footer = shiny::tagList(shiny::modalButton(t("Cancel")), .btn("adp_gone", t("Delete"), class = "btn-danger"))))
  }
  shiny::observeEvent(input$adp_gone, {
    shiny::removeModal()
    p2 <- guarded(.dataset_then_set(rv$p, adp$ask, "", t))
    if (is.null(p2)) return()
    rv$p <- p2
    left <- adp$rows[!adp$rows$dataset %in% adp$ask, , drop = FALSE]
    adp_ticked(nrow(left) > 0L)
    adp_rows(left)
  })
  shiny::observeEvent(input$adp_do, {
    ds <- input$adp_do$dataset
    k <- match(ds, adp$rows$dataset)
    if (is.na(k) || !has_study()) return()
    if (identical(input$adp_do$do, "del")) {
      return(if (nzchar(adp$rows$text[k])) adp_ask(ds) else adp_rows(adp$rows[-k, , drop = FALSE]))
    }
    # (what is refused is said already)
    if (nzchar(adp$rows$error[k])) return()
    if (!nzchar(adp$rows$text[k])) return(adp_say(ds, t("There is no code yet.")))
    adp_stop()
    job <- tryCatch(.dataset_then_try(current_study(), ds), error = function(e) {
      adp_say(ds, error = .error_text(e, t))
      NULL
    })
    if (is.null(job)) return()
    adp_job(list(dataset = ds, job = job))
    adp_say(ds, t("Trying \u2026"))
  })
  # the R trying one (not waited for); an edit, or another try, stops it
  adp_job <- shiny::reactiveVal(NULL)
  adp_stop <- function() {
    j <- shiny::isolate(adp_job())
    if (is.null(j)) return()
    adp_job(NULL)
    .report_data_glance_drop(j$job)
    adp_say(j$dataset)
  }
  session$onSessionEnded(function() adp_stop())
  shiny::observe({
    j <- shiny::req(adp_job())
    if (.rscript_going(j$job$w)) return(shiny::invalidateLater(200))
    adp_job(NULL)
    r <- tryCatch(.report_data_glance_end(j$job), error = function(e) list(error = .error_text(e, t)))
    o <- r$objects
    n <- function(x) format(x, big.mark = ",")
    if (is.null(r$error) && !is.null(o$adam)) return(adp_say(j$dataset, sprintf(
      t("%s rows, %s columns \u2192 %s rows, %s columns"), n(o$org$rows), n(o$org$columns), n(o$adam$rows), n(o$adam$columns))))
    # (the run's message names the dataset, which the page shows beside it)
    why <- sub(paste0("^", j$dataset, ": its `then:` in [^:]+: "), "", r$error %||% "")
    adp_say(j$dataset, error = sprintf(t("It stopped: %s"), why))
  })
  .srv_keep(environment())
}

.adp_css <- "
#adp_card .form-group,#adp_card hr+div{margin:0}
#adp_card .form-check-label{font-size:1rem}
#adp_card .adp-err{white-space:pre-wrap}
#adp_card .adp-err:empty{display:none}"

.adp_js <- "
(function() {
  function put(id, x) { Shiny.setInputValue(id, x, { priority: 'event' }); }
  function set(el) { return el.closest('.adp-set').getAttribute('data-adp'); }
  $(document).off('.adp')
    // (a tick is the server's: it draws the step as it is now)
    .on('click.adp', '#adp_levels_on, #adp_then_on', function(e) { e.preventDefault(); put(this.id.replace('_on', '_press'), Math.random()); })
    .on('change.adp', '#adp_card textarea', function() { put('adp_edit', { dataset: set(this), text: this.value }); })
    .on('change.adp', '#adp_add', function() { put('adp_add', this.value); })
    .on('click.adp', '#adp_card [data-do]', function() { put('adp_do', { dataset: set(this), do: this.getAttribute('data-do') }); });
  Shiny.addCustomMessageHandler('adp-said', function(x) {
    $('#adp_card .adp-set').each(function() {
      if (this.getAttribute('data-adp') !== x.dataset) return;
      $('.adp-said', this).text(x.text);
      if (x.error == null) return;
      $('.adp-err', this).text(x.error);
      $('textarea', this).toggleClass('is-invalid', !!x.error);
    });
  });
})();"
