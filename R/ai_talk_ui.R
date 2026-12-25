# ============================================================================
#  The AI tab's "Talk it over with the AI" (spec 6-6-6-8): left what is left,
#  right the talk about the item chosen.  Thin: all it does is
#  tfl_ai_talk_items(), _get(), _adopt(), _leave() and the asking in a
#  process of its own (.ai_api_ask_start())
# ============================================================================
#
#  The list and the talk are drawn again when their files change; the field
#  and its buttons are not: what is typed stays, for each item its own (kept
#  in the page), also while the AI answers and when another item is opened.

.ai_talk_poll_ms <- 2000L

.ai_talk_css <- "
.tk-grid { display: grid; grid-template-columns: minmax(17rem, 24rem) 1fr; gap: 1rem; align-items: start; }
.tk-list, .tk-log { max-height: max(20rem, calc(100vh - 21rem)); overflow-y: auto; }
.tk-item { display: block; width: 100%; text-align: left; background: none; border: 1px solid transparent;
  border-bottom-color: var(--bs-border-color); padding: .45rem .6rem; }
.tk-item:hover { background: var(--bs-tertiary-bg); }
.tk-item.tk-on { border: 1px solid var(--bs-primary); border-radius: .3rem; background: var(--bs-tertiary-bg); }
.tk-item.tk-done { opacity: .65; }
.tk-short { font-size: .82rem; display: -webkit-box; -webkit-line-clamp: 2; -webkit-box-orient: vertical; overflow: hidden; }
.tk-me { margin-left: 18%; background: #e7f1fb; border-radius: .6rem; padding: .5rem .75rem; white-space: pre-wrap; }
.tk-ai { margin-right: 8%; background: var(--bs-tertiary-bg); border-radius: .6rem; padding: .5rem .75rem; white-space: pre-wrap; }
.tk-at { font-size: .74rem; color: var(--bs-secondary-color); }
.tk-diff td, .tk-diff th { font-size: .78rem; overflow-wrap: anywhere; vertical-align: top; }
.tk-diff .tk-now { background: #fdecea; } .tk-diff .tk-new { background: #e8f5e9; }
#tk-none { display: none; }
"

# Enter sends, Shift+Enter is a new line; an Enter that ends the conversion of
# a Japanese (Chinese, Korean) input is neither: `isComposing`, and in
# browsers that end it before the key's event, the key code 229
.ai_talk_key_js <- "
function tfplTalkEnter(e) {
  return e.key === 'Enter' && !e.shiftKey && !e.isComposing && e.keyCode !== 229;
}
"

.ai_talk_js <- "
(function() {
  if (window.tfplTalk) return; window.tfplTalk = true;
  var typed = {}, cur = null;
  function area() { return document.querySelector('.tk-say'); }
  function send(what) {
    var a = area(); if (!a || !cur) return;
    var x = a.value.trim();
    if (what === 'say' && !x) { a.focus(); return; }
    Shiny.setInputValue(a.dataset.ns + 'talk_say', {item: cur, text: what === 'say' ? x : null, n: Date.now()}, {priority: 'event'});
  }
  $(document).on('keydown', '.tk-say', function(j) {
    if (!tfplTalkEnter(j.originalEvent || j)) return;
    j.preventDefault(); send('say');
  });
  $(document).on('click', '.tk-send', function() { send('say'); });
  $(document).on('click', '.tk-explain', function() { send('explain'); });
  $(document).on('input', '.tk-say', function() { if (cur) typed[cur] = this.value; });
  $(document).on('click', '.tk-item', function() {
    Shiny.setInputValue(this.dataset.ns + 'talk_pick', {item: this.dataset.item, n: Date.now()}, {priority: 'event'});
  });
  $(document).on('click', '.tk-go', function(e) {
    e.preventDefault();
    Shiny.setInputValue(this.dataset.ns + 'talk_go', {item: this.dataset.item || null, id: this.dataset.id || null, n: Date.now()}, {priority: 'event'});
  });
  $(document).on('click', '.tk-act', function() {
    var b = this; if (b.dataset.once) { b.disabled = true; }
    Shiny.setInputValue(b.dataset.ns + 'talk_act', {what: b.dataset.what, item: cur, n: Date.now()}, {priority: 'event'});
  });
  Shiny.addCustomMessageHandler('ai-talk', function(m) {
    var a = area(); if (!a) return;
    if (m.item !== undefined && m.item !== cur) { cur = m.item; a.value = typed[cur] || ''; }
    if (m.sent && m.sent in typed) { delete typed[m.sent]; if (m.sent === cur) a.value = ''; }
    // (the words that did not go: in the field again, unless something is there)
    if (m.back && !typed[m.back]) { typed[m.back] = m.text; if (m.back === cur) a.value = m.text; }
    document.querySelectorAll('.tk-send, .tk-explain').forEach(function(b) { b.disabled = !!m.asking || !cur; });
  });
  // (the newest at the bottom: there after a new turn, not when one reads above)
  $(document).on('shiny:value', function(e) {
    if (!/talk_log$/.test(e.name)) return;
    setTimeout(function() { var l = document.querySelector('.tk-log'); if (l) l.scrollTop = l.scrollHeight; }, 60);
  });
})();
"

#' @noRd
ai_talk_panel <- function(ns, t) {
  bslib::nav_panel(
    shiny::span(title = "tfl_ai_talk", t("Talk it over with the AI")), value = "talk",
    shiny::tags$style(shiny::HTML(.ai_talk_css)),
    shiny::tags$script(shiny::HTML(paste0(.ai_talk_key_js, .ai_talk_js))),
    shiny::uiOutput(ns("talk_head")),
    shiny::div(
      class = "tk-grid",
      shiny::div(class = "tk-list border rounded", shiny::uiOutput(ns("talk_list"))),
      shiny::div(
        shiny::div(class = "tk-log border rounded p-3", shiny::uiOutput(ns("talk_log"))),
        shiny::div(
          class = "mt-2",
          shiny::tags$textarea(class = "form-control tk-say", rows = 2, `data-ns` = ns(""),
                               placeholder = t("Write to the AI: Enter sends, Shift + Enter makes a new line")),
          shiny::div(
            class = "d-flex flex-wrap gap-2 align-items-center mt-2",
            shiny::tags$button(type = "button", class = "btn btn-sm btn-primary tk-send", disabled = NA, t("Send")),
            shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-primary tk-explain", disabled = NA,
                               t("Have it explained")),
            shiny::span(class = "me-auto", shiny::uiOutput(ns("talk_est"), inline = TRUE)),
            shiny::uiOutput(ns("talk_close"), inline = TRUE))))))
}

# The link into the talk, at a question's or a report's row
.ai_talk_link <- function(ns, t, item = NULL, id = NULL) {
  shiny::tags$a(href = "#", class = "small tk-go", `data-ns` = ns(""), `data-item` = item, `data-id` = id,
                t("Talk it over with the AI"))
}

.ai_talk_badge <- function(kind, t) {
  cls <- c(needed = "text-bg-danger", error = "text-bg-danger", warning = "text-bg-warning", question = "text-bg-secondary")
  lab <- c(needed = t("An answer is needed"), error = "ERROR", warning = "WARNING", question = t("Question"))
  shiny::span(class = paste("badge me-1", cls[[kind]]), lab[[kind]])
}
.ai_talk_how <- function(x, t) {
  if (!x$done) return(NULL)
  shiny::div(class = "tk-at", "✓ ", switch(
    x$how, answered = t("Answered"), left = t("Left as it is"),
    mended = if (is.na(x$by)) t("Mended") else sprintf(t("Went with the mending of: %s"), substr(x$by, 1L, 80L))))
}

.ai_talk_button <- function(ns, what, label, class, once = TRUE) {
  shiny::tags$button(type = "button", class = paste("btn btn-sm tk-act", class), `data-ns` = ns(""), `data-what` = what,
                     `data-once` = if (once) "1", label)
}

# The proposal under the talk: an answer, or the draft's differences
.ai_talk_offer <- function(p, id, ns, t) {
  if (is.null(p)) return(NULL)
  if (identical(p$kind, "answer")) {
    return(shiny::div(class = "border rounded p-2 mt-2", shiny::strong(t("Suggested answer:")), " ", p$answer,
                      shiny::div(class = "mt-2", .ai_talk_button(ns, "adopt", t("Answer with this"), "btn-primary"))))
  }
  again <- .ai_talk_button(ns, "again", t("Ask again with the present draft"), "btn-outline-primary")
  if (isTRUE(p$old)) {
    return(shiny::div(class = "alert alert-warning py-2 mt-2",
                      sprintf(t("The draft of %s has changed since this proposal was made, so it cannot be taken."), id), " ", again))
  }
  if (is.null(p$diff)) {
    return(shiny::div(class = "alert alert-warning py-2 mt-2", t("The proposal is no draft that can be read."), " ", again))
  }
  d <- p$diff
  ch <- c(added = t("added"), removed = t("removed"), changed = t("changed"))
  cell <- function(x, cls) shiny::tags$td(class = if (!is.na(x)) cls, if (is.na(x)) "" else x)
  shiny::div(
    class = "border rounded p-2 mt-2",
    shiny::strong(sprintf(t("Proposal: %d changes in the draft of %s (nothing is written yet)"), nrow(d), id)),
    shiny::tags$table(
      class = "table table-sm tk-diff mb-2 mt-1",
      shiny::tags$thead(shiny::tags$tr(lapply(c(t("Where"), t("Change"), t("Now"), t("Proposal")), shiny::tags$th))),
      shiny::tags$tbody(lapply(seq_len(nrow(d)), function(i) {
        shiny::tags$tr(shiny::tags$td(d$where[i]), shiny::tags$td(ch[[d$change[i]]]), cell(d$now[i], "tk-now"), cell(d$new[i], "tk-new"))
      }))),
    .ai_talk_button(ns, "adopt", t("Mend it with this proposal and check"), "btn-primary"))
}

# The talk: the app's own words of the item, the turns, what was taken and
# what the check said, the state, the proposal
.ai_talk_log <- function(x, g, conn, ns, t) {
  at <- function(s) if (length(s)) substr(as.character(s), 6L, 16L) else ""
  a <- g$adopted
  taken <- if (!is.null(a)) shiny::div(
    class = paste("alert py-2 mt-2", if (isFALSE(a$gone)) "alert-warning" else "alert-success"),
    if (is.null(a$level)) sprintf(t("The answer was saved (%s)."), at(a$at)) else
      paste0(sprintf(t("The proposal was taken (%s). The check says: %s."), at(a$at), a$level), " ",
             if (isTRUE(a$gone)) t("This finding is gone.") else t("This finding is still there."),
             if (length(a$first)) paste0(" ", a$first)))
  turns <- lapply(seq_along(g$turns), function(i) {
    y <- g$turns[[i]]
    shiny::tagList(
      shiny::div(class = "tk-me mt-2", if (identical(y$text, .ai_api_ask_explain)) t("Have it explained") else y$text),
      shiny::div(class = "tk-ai mt-2", y$reply),
      shiny::div(class = "tk-at", at(y$at), " · ", .ai_ask_cost_words(y, t)),
      if (!is.null(a) && identical(as.integer(a$turn), i)) taken)
  })
  shiny::tagList(
    shiny::div(class = "border-bottom pb-2", .ai_talk_badge(x$kind, t), shiny::strong(x$output_id),
               shiny::div(style = "white-space: pre-wrap;", x$text), .ai_talk_how(x, t)),
    if (!length(g$turns) && is.null(g$asking)) shiny::p(
      class = "text-muted mt-2", t("Nothing was sent yet. Have it explained, or write to the AI below.")),
    turns,
    if (!is.null(g$asking)) shiny::tagList(
      shiny::div(class = "tk-me mt-2", if (identical(g$asking, .ai_api_ask_explain)) t("Have it explained") else g$asking),
      shiny::div(class = "small mt-2", role = "status", shiny::span(class = "spinner-border spinner-border-sm me-1"),
                 t("Asking the AI. You may go to another item or screen: the reply stays here."))),
    if (!is.null(g$error)) shiny::div(
      class = "alert alert-danger py-2 mt-2", .ai_ask_error_words(g$error, conn, t), " ",
      .ai_talk_button(ns, "retry", t("Ask again"), "btn-outline-danger")),
    if (is.null(g$asking)) .ai_talk_offer(g$proposal, x$output_id, ns, t),
    if (!is.null(g$left)) shiny::div(
      class = "alert alert-secondary py-2 mt-2", sprintf(t("Left as it is: %s"), g$left), " ",
      .ai_talk_button(ns, "unleave", t("Back to what is left"), "btn-outline-secondary")))
}

# The line at the field: what a turn sends, and whether most of it is cheap
.ai_talk_est_words <- function(e, warm, t) {
  n <- function(x) format(signif(x, 2), big.mark = ",", scientific = FALSE)
  if (warm) sprintf(t("Sends about %s tokens, most of them (about %s) sent a moment ago and much cheaper now."), n(e$tokens), n(e$shared)) else
    sprintf(t("Sends about %s tokens. The next messages within five minutes are much cheaper."), n(e$tokens))
}

# What the screen looks at: names, times and sizes
.ai_talk_stamp <- function(study_dir) {
  if (is.null(study_dir)) return(NULL)
  ai <- file.path(study_dir, "ai")
  fs <- c(list.files(file.path(ai, "api"), "[.]yml$", full.names = TRUE), file.path(ai, "decisions.md"),
          .ai_check_keep_file(study_dir), list.files(file.path(ai, "spec", "outputs"), full.names = TRUE))
  i <- file.info(fs, extra_cols = FALSE)
  list(study_dir, fs, i$mtime, i$size)
}

# The server part, in the AI module.  `on_check()`: the kept check has
# changed (step 3 reads it again)
#' @noRd
ai_talk_server <- function(input, output, session, path, t, guarded = identity, ver = function() NULL,
                           on_check = function() NULL, check_all = function() NULL) {
  ns <- session$ns
  dir <- NULL
  shiny::observe(dir <<- path())
  look <- function() .ai_talk_stamp(dir)
  stamp <- shiny::reactivePoll(.ai_talk_poll_ms, session, checkFunc = look, valueFunc = look)
  tick <- shiny::reactiveVal(0L)
  bump <- function() tick(shiny::isolate(tick()) + 1L)
  conn <- shiny::reactive({
    ver()
    p <- path()
    if (!is.null(p)) tryCatch(tfl_ai_api_study_connection(p), error = function(e) NULL)
  })
  # (6-6-6-8: not on the agent route)
  shiny::observe(if (is.null(conn())) bslib::nav_hide("step", "talk", session = session) else
    bslib::nav_show("step", "talk", session = session))
  items <- shiny::reactive({
    stamp()
    tick()
    p <- path()
    if (is.null(p) || is.null(conn())) return(NULL)
    tryCatch(tfl_ai_talk_items(p), error = function(e) NULL)
  })
  cur <- shiny::reactiveVal(NULL)
  row <- shiny::reactive({
    d <- items()
    if (is.null(d) || !nrow(d)) return(NULL)
    i <- match(cur() %||% "", d$item)
    if (is.na(i)) i <- c(which(!d$done), 1L)[1L]
    d[i, ]
  })
  talk <- shiny::reactive({
    x <- row()
    if (is.null(x)) return(NULL)
    stamp()
    tick()
    g <- tryCatch(tfl_ai_talk_get(path(), x$item), error = function(e) NULL)
    if (!is.null(g$asking)) shiny::invalidateLater(.ai_ask_poll_ms, session)
    g
  })
  # the field follows the item; its buttons wait while the AI is asked
  shiny::observe(session$sendCustomMessage("ai-talk", list(item = row()$item %||% "", asking = !is.null(talk()$asking))))
  pick <- function(item) cur(item)
  nxt <- function() {
    d <- items()
    at <- match(row()$item, d$item)
    left <- which(!d$done)
    left <- c(left[left > at], left[left < at])
    if (length(left)) pick(d$item[left[1L]])
  }

  output$talk_head <- shiny::renderUI({
    d <- items()
    if (is.null(d)) return(NULL)
    old <- identical(attr(d, "check"), "old")
    shiny::div(
      class = "d-flex flex-wrap gap-3 align-items-center mb-2",
      shiny::h6(class = "mb-0", sprintf(t("%d of %d left"), sum(!d$done), nrow(d))),
      shiny::span(class = "text-muted small", sprintf(t("Cost of all talks: %s"), .ai_cost_text(sum(d$cost_usd)))),
      if (old || identical(attr(d, "check"), "none")) shiny::span(
        class = "small text-warning-emphasis me-1",
        if (old) t("The drafts have changed since this check: check again.") else t("The drafts are not checked yet."), " ",
        .ai_talk_button(ns, "check", t("Check"), "btn-outline-primary")))
  })
  output$talk_list <- shiny::renderUI({
    d <- items()
    if (is.null(d) || !nrow(d)) return(shiny::p(class = "text-muted p-3 mb-0", t("Nothing is left.")))
    on <- row()$item
    lapply(seq_len(nrow(d)), function(i) {
      x <- d[i, ]
      shiny::tags$button(
        type = "button", class = paste("tk-item", if (identical(x$item, on)) "tk-on", if (x$done) "tk-done"),
        `data-ns` = ns(""), `data-item` = x$item,
        .ai_talk_badge(x$kind, t), shiny::strong(x$output_id),
        shiny::div(class = "tk-short", x$short), .ai_talk_how(x, t),
        if (x$cost_usd > 0) shiny::div(class = "tk-at", .ai_cost_text(x$cost_usd)))
    })
  })
  output$talk_log <- shiny::renderUI({
    x <- row()
    g <- talk()
    if (is.null(x) || is.null(g)) return(shiny::p(class = "text-muted mb-0", t("Choose an item on the left.")))
    .ai_talk_log(x, g, conn(), ns, t)
  })
  output$talk_est <- shiny::renderUI({
    x <- row()
    g <- talk()
    if (is.null(x) || !is.null(g$asking)) return(NULL)
    e <- tryCatch(tfl_ai_talk(path(), x$item, dry_run = TRUE), error = function(e) NULL)
    # (warm for five minutes after the last send: looked at again meanwhile)
    warm <- .ai_talk_warm(path())
    if (warm) shiny::invalidateLater(30000, session)
    if (!is.null(e)) shiny::span(class = "small text-muted", .ai_talk_est_words(e, warm, t))
  })
  output$talk_close <- shiny::renderUI({
    x <- row()
    if (is.null(x)) return(NULL)
    shiny::tagList(
      if (!x$done && !identical(x$kind, "error"))
        .ai_talk_button(ns, "leave", t("Leave it as it is (with the reason)"), "btn-outline-secondary", once = FALSE),
      .ai_talk_button(ns, "later", t("Later"), "btn-outline-secondary", once = FALSE))
  })

  shiny::observeEvent(input$talk_pick, pick(input$talk_pick$item))
  # from step 3: that very item (a report's first one that is left)
  shiny::observeEvent(input$talk_go, {
    d <- items()
    it <- input$talk_go$item
    if (is.null(it) && !is.null(input$talk_go$id)) {
      k <- which(d$output_id == input$talk_go$id & startsWith(d$item, "finding:"))
      it <- d$item[k[order(d$done[k])]][1L]
    }
    if (length(it) && !is.na(it)) pick(it)
    bslib::nav_select("step", "talk", session = session)
  })
  ask <- function(item, text) {
    p <- path()
    ok <- tryCatch({
      .ai_api_ask_start(p, item, text)
      TRUE
    }, error = function(e) {
      guarded(stop(e))
      FALSE
    })
    session$sendCustomMessage("ai-talk", if (isTRUE(ok)) list(sent = item, asking = TRUE) else
      list(back = item, text = text %||% "", asking = FALSE))
    bump()
  }
  shiny::observeEvent(input$talk_say, {
    a <- input$talk_say
    shiny::req(path(), a$item)
    ask(a$item, a$text)
  })
  leaving <- NULL
  shiny::observeEvent(input$talk_act, {
    a <- input$talk_act
    p <- path()
    shiny::req(p, a$what)
    x <- row()
    switch(
      a$what,
      later = nxt(),
      check = check_all(),
      retry = ask(x$item, talk()$error$text),
      again = ask(x$item, t("The draft has changed. Please look at it as it is now, and propose the change again.")),
      adopt = {
        r <- shiny::withProgress(message = t("Writing and checking..."), value = 0.4, guarded(suppressMessages(tfl_ai_talk_adopt(p, x$item))))
        if (identical(r$kind, "draft")) on_check()
        pick(x$item)
      },
      unleave = guarded(tfl_ai_talk_leave(p, x$item, NULL)),
      leave = {
        leaving <<- x$item
        shiny::showModal(shiny::modalDialog(
          title = t("Leave it as it is"), x$short,
          shiny::textAreaInput(ns("talk_reason"), t("The reason (kept with the item)"), rows = 3, width = "100%"),
          footer = shiny::tagList(shiny::modalButton(t("Cancel")),
                                  shiny::actionButton(ns("talk_leave_go"), t("Leave it as it is"), class = "btn-primary"))))
      })
    bump()
  })
  shiny::observeEvent(input$talk_leave_go, {
    if (is.null(leaving) || !nzchar(trimws(input$talk_reason %||% ""))) return()
    if (!is.null(guarded(tfl_ai_talk_leave(path(), leaving, input$talk_reason)))) {
      shiny::removeModal()
      leaving <<- NULL
      bump()
      nxt()
    }
  })
  list(items = items, row = row, talk = talk, on = function() !is.null(conn()))
}
