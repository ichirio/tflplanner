# ============================================================================
#  The AI tab's "Talk it over with the AI" (spec 6-6-6-8): on the left what is
#  left, on the right the study's one talk.  Thin: what it does is
#  tfl_ai_talk_items(), _get(), _adopt(), _leave() and the send in a process
#  of its own (.ai_talk_start())
# ============================================================================
#
#  The list and the talk are drawn again when their files change; the field
#  is not, so what is typed stays while the AI answers.  A message is about
#  the items ticked, else the one opened, else all that are left: the field
#  says which.

.ai_talk_poll_ms <- 2000L

.ai_talk_css <- "
.tk-grid { display: grid; grid-template-columns: minmax(17rem, 24rem) 1fr; gap: 1rem; align-items: start; }
.tk-list, .tk-log { overflow-y: auto; }
.tk-list { max-height: max(20rem, calc(100vh - 15rem)); }
.tk-log { height: max(16rem, calc(100vh - 25rem)); }
/* (the line on top takes its height from the talk, so that the field stays in sight) */
.tab-pane:has(.tk-next) .tk-log { height: max(16rem, calc(100vh - 31rem)); }
.tab-pane:has(.tk-next) .tk-list { max-height: max(20rem, calc(100vh - 21rem)); }
.tk-item { display: grid; grid-template-columns: auto 1fr; gap: .5rem; padding: .45rem .6rem; cursor: pointer;
  border: 1px solid transparent; border-bottom-color: var(--bs-border-color); }
.tk-item:hover { background: var(--bs-tertiary-bg); }
.tk-item.tk-on { border-color: var(--bs-primary); border-radius: .3rem; background: var(--bs-tertiary-bg); }
.tk-item.tk-done { opacity: .65; }
.tk-open { background: none; border: 0; padding: 0; text-align: left; width: 100%; }
.tk-short { font-size: .82rem; display: -webkit-box; -webkit-line-clamp: 2; -webkit-box-orient: vertical; overflow: hidden; }
.tk-me { margin-left: 18%; background: #e7f1fb; border-radius: .6rem; padding: .5rem .75rem; }
.tk-ai { margin-right: 6%; background: var(--bs-tertiary-bg); border-radius: .6rem; padding: .5rem .75rem; }
.tk-text { white-space: pre-wrap; }
.tk-part.tk-here { outline: 2px solid var(--bs-primary); }
.tk-at { font-size: .74rem; color: var(--bs-secondary-color); }
.tk-offer { margin-right: 6%; }
.tk-diff { table-layout: fixed; }
.tk-diff td, .tk-diff th { font-size: .78rem; overflow-wrap: anywhere; vertical-align: top; }
.tk-diff .tk-now { background: #fdecea; }
.tk-diff .tk-new { background: #e8f5e9; }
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
  var turns = -1, asking = false, taken = {};
  function area() { return document.querySelector('.tk-say'); }
  function put(ns, name, x) { x.n = Date.now(); Shiny.setInputValue(ns + name, x, {priority: 'event'}); }
  function send() {
    var a = area(); if (!a || asking) return;
    var x = a.value.trim(); if (!x) { a.focus(); return; }
    put(a.dataset.ns, 'talk_say', {text: x});
  }
  $(document).on('keydown', '.tk-say', function(j) {
    if (!tfplTalkEnter(j.originalEvent || j)) return;
    j.preventDefault(); send();
  });
  $(document).on('click', '.tk-send', send);
  $(document).on('click', '.tk-open', function() { put(this.dataset.ns, 'talk_pick', {item: this.dataset.item}); });
  $(document).on('change', '.tk-tick', function() { put(this.dataset.ns, 'talk_tick', {item: this.dataset.item, on: this.checked}); });
  $(document).on('change', '.tk-take', function() {
    taken[this.dataset.what] = this.checked;
    var n = document.querySelectorAll('.tk-take:checked').length, b = document.querySelector('.tk-takeall');
    if (b) { b.style.display = n > 1 ? '' : 'none'; b.innerText = b.dataset.label.replace('%d', n); }
  });
  $(document).on('click', '.tk-takeall', function() {
    var w = $('.tk-take:checked').map(function() { return this.dataset.what; }).get();
    this.disabled = true; put(this.dataset.ns, 'talk_act', {act: 'adopt', what: w});
  });
  $(document).on('click', '.tk-go', function(e) {
    e.preventDefault(); put(this.dataset.ns, 'talk_go', {item: this.dataset.item || null, id: this.dataset.id || null});
  });
  $(document).on('click', '.tk-act', function() {
    if (this.dataset.once) this.disabled = true;
    put(this.dataset.ns, 'talk_act', {act: this.dataset.act, what: this.dataset.what || null});
  });
  function here(item) {
    var p = $('.tk-part').filter(function() { return this.dataset.item === item; }).get();
    document.querySelectorAll('.tk-here').forEach(function(e) { e.classList.remove('tk-here'); });
    if (!p.length) return;
    var e = p[p.length - 1], l = document.querySelector('.tk-log');
    e.classList.add('tk-here');
    l.scrollTop += e.getBoundingClientRect().top - l.getBoundingClientRect().top - 12;
  }
  Shiny.addCustomMessageHandler('ai-talk', function(m) {
    var a = area(); if (!a) return;
    if (m.sent) a.value = '';
    // (words that did not go: in the field again, unless something is there)
    if (m.back && !a.value) a.value = m.back;
    if (m.asking !== undefined) {
      asking = m.asking;
      document.querySelectorAll('.tk-send').forEach(function(b) { b.disabled = asking; });
    }
    if (m.here) setTimeout(function() { here(m.here); }, 80);
  });
  // (a new turn: the newest at the bottom; else one stays where one reads)
  $(document).on('shiny:value', function(e) {
    if (!/talk_log$/.test(e.name)) return;
    var l = document.querySelector('.tk-log'), at = l ? l.scrollTop : 0;
    setTimeout(function() {
      if (!l) return;
      var g = l.querySelector('[data-turns]'), n = g ? +g.dataset.turns : 0;
      l.scrollTop = n !== turns ? l.scrollHeight : at;
      turns = n;
      l.querySelectorAll('.tk-take').forEach(function(c) { if (taken[c.dataset.what]) { c.checked = true; $(c).trigger('change'); } });
    }, 60);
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
        shiny::uiOutput(ns("talk_about")),
        shiny::tags$textarea(class = "form-control tk-say", rows = 2, `data-ns` = ns(""),
                             placeholder = t("Write to the AI: Enter sends, Shift + Enter makes a new line")),
        shiny::div(
          class = "d-flex flex-wrap gap-2 align-items-center mt-2",
          shiny::tags$button(type = "button", class = "btn btn-sm btn-primary tk-send", t("Send")),
          shiny::span(class = "me-auto", shiny::uiOutput(ns("talk_est"), inline = TRUE)),
          shiny::uiOutput(ns("talk_close"), inline = TRUE)))))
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
.ai_talk_at <- function(s) if (length(s) && !is.na(s)) substr(as.character(s), 6L, 16L) else ""

.ai_talk_button <- function(ns, act, label, class, what = NULL, once = TRUE) {
  shiny::tags$button(type = "button", class = paste("btn btn-sm tk-act", class), `data-ns` = ns(""), `data-act` = act,
                     `data-what` = what, `data-once` = if (once) "1", label)
}

# Words as they were written, with their line breaks (the lines the page's
# own source has are none)
.ai_talk_text <- function(x) shiny::span(class = "tk-text", x)

# How an item stands, under its short text
.ai_talk_stands <- function(x, t, send = character()) {
  if (x$done) {
    return(shiny::div(class = "tk-at", "\u2713 ", switch(
      # (6-6-6-8-5: an answer is in the draft only after a new send)
      x$how, answered = if (x$request %in% send) sprintf(t("Answered. To take it into the draft, send request %s again."), x$request) else t("Answered"), left = t("Left as it is"),
      mended = paste(t("Mended"), .ai_talk_at(x$by)))))
  }
  if (x$lost) return(shiny::div(class = "tk-at text-danger", t("The mend is not in the draft written anew")))
  shiny::div(class = "tk-at", if (!is.na(x$proposal)) t("There is a proposal") else
    if (x$explained) t("Explained") else t("Not explained yet"))
}

# The proposals of a turn that can still be taken
.ai_talk_offer_draft <- function(id, p, t, ns) {
  again <- .ai_talk_button(ns, "again", t("Ask for a new one"), "btn-outline-primary", what = id)
  if (isTRUE(p$old)) {
    return(shiny::div(class = "tk-offer alert alert-warning py-2 mt-2", sprintf(
      t("The draft of %s has changed since this proposal was made, so it cannot be taken."), id), " ", again))
  }
  if (is.null(p$diff)) {
    return(shiny::div(class = "tk-offer alert alert-warning py-2 mt-2", sprintf(
      t("The proposal for %s is no draft that can be read."), id), " ", again))
  }
  d <- p$diff
  if (!nrow(d)) return(shiny::div(class = "tk-at mt-2", sprintf(t("The proposal for %s changes nothing in the draft."), id)))
  ch <- c(added = t("added"), removed = t("removed"), changed = t("changed"))
  cell <- function(x, cls) shiny::tags$td(class = if (!is.na(x)) cls, if (is.na(x)) "" else x)
  shiny::div(
    class = "tk-offer border rounded p-2 mt-2",
    shiny::tags$label(
      shiny::tags$input(type = "checkbox", disabled = NA, class = "form-check-input tk-take me-1", `data-what` = id),
      shiny::strong(sprintf(t("Proposal for %s: %d changes in the draft, for %d findings (nothing is written yet)"),
                            id, nrow(d), length(p$mends)))),
    shiny::tags$table(
      class = "table table-sm tk-diff mb-2 mt-1",
      shiny::tags$thead(shiny::tags$tr(
        shiny::tags$th(style = "width: 26%;", t("Where")), shiny::tags$th(style = "width: 5rem;", t("Change")),
        shiny::tags$th(t("Now")), shiny::tags$th(t("Proposal")))),
      shiny::tags$tbody(lapply(seq_len(nrow(d)), function(i) {
        shiny::tags$tr(shiny::tags$td(d$where[i]), shiny::tags$td(ch[[d$change[i]]]), cell(d$now[i], "tk-now"), cell(d$new[i], "tk-new"))
      }))),
    shiny::tagAppendAttributes(
      .ai_talk_button(ns, "adopt", t("Mend it with this proposal and check"), "btn-primary", what = id), disabled = NA),
    shiny::span(class = "small text-muted ms-2", t(.ai_step3_later)))
}

# One turn: the person's words, a part an item, the proposals, the cost
.ai_talk_turn <- function(i, x, items, g, t, ns) {
  of <- function(k) {
    r <- items[match(k, items$item), ]
    if (.ai_talk_is_before(k)) shiny::tagList(
      shiny::span(class = "badge text-bg-light border me-1", t("Earlier question")), shiny::strong(sub(":.*$", "", k)), " ",
      shiny::span(class = "tk-at", x$parts[[k]]$q)) else
    if (is.na(r$item)) shiny::tagList(shiny::strong(.ai_talk_report(k)), " ", shiny::span(class = "tk-at", x$parts[[k]]$q)) else
      shiny::tagList(.ai_talk_badge(r$kind, t), shiny::strong(r$output_id), " ",
                     shiny::span(class = "tk-at", substr(r$short, 1L, 90L)))
  }
  parts <- lapply(names(x$parts), function(k) {
    y <- x$parts[[k]]
    a <- g$answers[[k]]
    done <- isTRUE(items$done[match(k, items$item)])
    shiny::div(
      class = "tk-ai tk-part mt-2", `data-item` = k, shiny::div(class = "mb-1", of(k)), .ai_talk_text(y$text),
      if (!is.null(y$answer)) shiny::div(
        class = "mt-2", shiny::strong(t("Suggested answer:")), " ", .ai_talk_text(y$answer), " ",
        if (identical(a$turn, i) && !done) .ai_talk_button(ns, "adopt", t("Answer with this"), "btn-primary", what = k)))
  })
  drafts <- lapply(names(x$drafts), function(id) {
    p <- g$drafts[[id]]
    if (identical(p$turn, i)) return(.ai_talk_offer_draft(id, p, t, ns))
    k <- g$taken[[id]]
    if (!identical(as.integer(k$turn), i)) return(shiny::div(class = "tk-at mt-2", sprintf(t("A proposal for %s: there is a newer one."), id)))
    left <- sum(items$output_id == id & !items$done & .ai_talk_is_finding(items$item))
    shiny::div(
      class = paste("tk-offer alert py-2 mt-2", if (left) "alert-warning" else "alert-success"),
      sprintf(t("The proposal for %s was taken (%s). The check says: %s."), id, .ai_talk_at(k$at), k$level), " ",
      if (left) paste(sprintf(t("Findings still there: %d."), left), k$first %||% ""))
  })
  ex <- isTRUE(x$example)
  shiny::tagList(
    if (ex) shiny::div(class = "alert alert-secondary py-2 mt-3 mb-0", shiny::span(class = "badge text-bg-dark me-1", t("Example")),
                       t("This part of the talk was made up to show the screen. It is no reply of an AI, and cost nothing.")),
    shiny::div(class = "tk-me mt-3", if (isTRUE(x$explain)) sprintf(t("Explain what is left (%d items)"), length(x$items)) else .ai_talk_text(x$text)),
    if (nzchar(x$reply %||% "")) shiny::div(class = "tk-ai mt-2", .ai_talk_text(x$reply)),
    parts, drafts,
    lapply(setdiff(unlist(x$broken), names(g$drafts)), function(id) shiny::div(
      class = "tk-offer alert alert-warning py-2 mt-2", sprintf(t("The changed draft of %s did not come whole."), id), " ",
      .ai_talk_button(ns, "again", t("Ask for a new one"), "btn-outline-primary", what = id))),
    if (!is.null(x$cut)) shiny::div(
      class = "tk-at text-warning-emphasis mt-1",
      if (identical(x$cut, "refusal")) t("The AI refused to reply.") else t("The reply reached its length limit: what was whole stands here.")),
    if (!ex) shiny::div(class = "tk-at mt-1", .ai_talk_at(x$at), " \u00b7 ", .ai_ask_cost_words(x, t)))
}

.ai_talk_log <- function(items, g, conn, t, ns) {
  shiny::div(
    `data-turns` = length(g$turns) + !is.null(g$asking),
    if (!length(g$turns) && is.null(g$asking) && is.null(g$error) && !NROW(g$rewritten)) shiny::p(
      class = "text-muted mb-0", t("Nothing was sent yet. Have everything that is left explained at once, or write below.")),
    lapply(seq_along(g$turns), function(i) .ai_talk_turn(i, g$turns[[i]], items, g, t, ns)),
    # (6-6-1-2-7: with step 3's buttons)
    lapply(unique(g$rewritten$output_id), function(id) {
      k <- items$item[items$output_id == id & items$lost]
      shiny::div(class = "tk-part mt-3", `data-item` = if (length(k)) k[1L] else "",
                 .ai_rewritten_note(g$rewritten[g$rewritten$output_id == id, , drop = FALSE], ns, t))
    }),
    if (!is.null(g$asking)) shiny::tagList(
      shiny::div(class = "tk-me mt-3", .ai_talk_text(g$asking$text %||% sprintf(t("Explain what is left (%d items)"), length(g$asking$items)))),
      shiny::div(class = "small mt-2", role = "status", shiny::span(class = "spinner-border spinner-border-sm me-1"),
                 t("Asking the AI. You may go to another screen or close the app: the reply stays here."))),
    if (!is.null(g$error)) shiny::div(
      class = "alert alert-danger py-2 mt-2", if (length(g$error$text)) shiny::div(class = "fst-italic", .ai_talk_text(g$error$text)),
      .ai_ask_error_words(g$error, conn, t), " ", .ai_talk_button(ns, "retry", t("Ask again"), "btn-outline-danger")))
}

# What comes next, on top: the requests an answer changes, with step 3's send
# of them; the way to step 4 when nothing is left
.ai_talk_next <- function(d, send, why, t, ns) {
  if (length(send)) {
    n <- sum(!d$done & d$request %in% send & d$kind %in% c("needed", "question"))
    return(shiny::div(
      class = "tk-next alert alert-info py-2 mb-2 d-flex flex-wrap gap-2 align-items-center",
      shiny::span(class = "me-auto", shiny::strong(sprintf(t("Requests an answer changes: %d (%s)."), length(send), paste(send, collapse = ", "))), " ",
                  if (nzchar(why)) why else if (n) sprintf(t("They have %d questions without an answer: answered first, one send is enough."), n) else
                    t("Send them again, and the AI writes these drafts anew with the answers.")),
      shiny::tagAppendAttributes(
        .ai_talk_button(ns, "send", t("Send them again..."), if (n) "btn-outline-primary" else "btn-primary", once = FALSE),
        disabled = if (nzchar(why)) NA)))
  }
  if (any(!d$done) || !identical(attr(d, "check"), "now")) return(NULL)
  shiny::div(class = "tk-next alert alert-success py-2 mb-2 d-flex flex-wrap gap-2 align-items-center",
             shiny::span(class = "me-auto", t("Nothing is left. Next: copy the reports into the study in step 4.")),
             .ai_talk_button(ns, "list", t("To step 4"), "btn-primary", once = FALSE))
}

# The line at the field: what the message sends, what it may cost
.ai_talk_est_words <- function(e, t) {
  n <- function(x) format(signif(x, 2), big.mark = ",", scientific = FALSE)
  paste0(
    if (e$warm) sprintf(t("Sends about %s tokens; about %s of them were sent a moment ago and are much cheaper now."), n(e$tokens), n(e$shared)) else
      sprintf(t("Sends about %s tokens. The next message within five minutes is much cheaper."), n(e$tokens)),
    if (!is.na(e$cost_usd)) paste0(" ", sprintf(t("To expect: about %s."), .ai_cost_text(e$cost_usd))))
}

# What the screen looks at: names, times and sizes
.ai_talk_stamp <- function(study_dir) {
  if (is.null(study_dir)) return(NULL)
  ai <- file.path(study_dir, "ai")
  fs <- c(list.files(file.path(ai, "api"), "[.]yml$", full.names = TRUE), file.path(ai, "decisions.md"),
          .ai_check_keep_file(study_dir), list.files(file.path(ai, "api", "rewritten"), full.names = TRUE), list.files(file.path(ai, "spec", "outputs"), full.names = TRUE))
  i <- file.info(fs, extra_cols = FALSE)
  list(study_dir, fs, i$mtime, i$size)
}

# The server part, in the AI module.  `on_check()`: the kept check has
# changed (step 3 reads it again); `check_all()`: a new check of everything;
# `again`: step 3's send of the requests an answer changes (which, why not
# now, its dialog)
#' @noRd
ai_talk_server <- function(input, output, session, path, t, guarded = identity, ver = function() NULL,
                           on_check = function() NULL, check_all = function() NULL, notify = function(...) NULL,
                           again = list(send = function() character(), why = function() "", open = function() NULL)) {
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
  # (6-6-6-8: not on the agent route; a talk that is there can be read)
  on <- shiny::reactive({
    stamp()
    !is.null(conn()) || (!is.null(path()) && length(.ai_talk_read(path())$turns) > 0L)
  })
  shiny::observe(if (!on()) bslib::nav_hide("step", "talk", session = session) else
    bslib::nav_show("step", "talk", session = session))
  items <- shiny::reactive({
    stamp()
    tick()
    p <- path()
    if (is.null(p) || !on()) return(NULL)
    tryCatch(tfl_ai_talk_items(p), error = function(e) NULL)
  })
  talk <- shiny::reactive({
    stamp()
    tick()
    p <- path()
    if (is.null(p)) return(NULL)
    g <- tryCatch(tfl_ai_talk_get(p), error = function(e) NULL)
    if (!is.null(g$asking)) shiny::invalidateLater(.ai_ask_poll_ms, session)
    g
  })
  open <- shiny::reactiveVal(NULL)
  ticks <- shiny::reactiveVal(character())
  # the items the next message is about; NULL: all that are left
  about <- shiny::reactive({
    d <- items()
    k <- intersect(ticks(), d$item)
    if (length(k)) k else intersect(open(), d$item)
  })
  shiny::observe(session$sendCustomMessage("ai-talk", list(asking = !is.null(talk()$asking))))

  output$talk_head <- shiny::renderUI({
    d <- items()
    if (is.null(d)) return(NULL)
    g <- talk()
    wait <- !is.null(g$asking)
    new <- sum(!d$done & !d$explained)
    some <- any(d$explained)
    st <- attr(d, "check")
    shiny::tagList(.ai_talk_next(
      d, again$send(),
      # (a study made to show the screen has no send before, to send again)
      if (any(vapply(g$turns, function(x) isTRUE(x$example), NA))) t("This is an example study: nothing is sent again from it.") else again$why(), t, ns), shiny::div(
      class = "d-flex flex-wrap gap-3 align-items-center mb-2",
      shiny::h6(class = "mb-0", sprintf(t("%d of %d left"), sum(!d$done), nrow(d))),
      if (new) shiny::tagAppendAttributes(
        .ai_talk_button(ns, "explain", if (some) sprintf(t("Explain the remaining %d"), new) else t("Explain everything that is left"),
                        "btn-primary"), disabled = if (wait) NA),
      shiny::span(class = "text-muted small me-auto", sprintf(t("Cost of the talk so far: %s"), .ai_cost_text(g$cost_usd %||% 0))),
      if (!identical(st, "now")) shiny::span(
        class = "small text-warning-emphasis",
        if (identical(st, "old")) t("The drafts have changed since this check: check again.") else t("The drafts are not checked yet."), " ",
        shiny::tagAppendAttributes(.ai_talk_button(ns, "check", t("Check"), "btn-outline-primary"), disabled = NA), " ",
        t(.ai_step3_later))))
  })
  output$talk_list <- shiny::renderUI({
    d <- items()
    if (is.null(d) || !nrow(d)) return(shiny::p(class = "text-muted p-3 mb-0", t("Nothing is left.")))
    on <- open()
    tk <- ticks()
    send <- again$send()
    lapply(seq_len(nrow(d)), function(i) {
      x <- d[i, ]
      shiny::div(
        class = paste("tk-item", if (identical(x$item, on)) "tk-on", if (x$done) "tk-done"),
        shiny::tags$input(type = "checkbox", class = "form-check-input tk-tick", `data-ns` = ns(""), `data-item` = x$item,
                          checked = if (x$item %in% tk) NA, `aria-label` = t("Write about this item")),
        shiny::tags$button(type = "button", class = "tk-open", `data-ns` = ns(""), `data-item` = x$item,
                           .ai_talk_badge(x$kind, t), shiny::strong(x$output_id),
                           shiny::div(class = "tk-short", x$short), .ai_talk_stands(x, t, send)))
    })
  })
  output$talk_log <- shiny::renderUI({
    d <- items()
    g <- talk()
    if (is.null(d) || is.null(g)) return(NULL)
    .ai_talk_log(d, g, conn(), t, ns)
  })
  output$talk_about <- shiny::renderUI({
    d <- items()
    if (is.null(d)) return(NULL)
    k <- d[match(about(), d$item), , drop = FALSE]
    lab <- c(needed = t("Question"), error = "ERROR", warning = "WARNING", question = t("Question"))
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-center small mt-2 mb-1",
      shiny::span(class = "me-auto", t("Your message is about:"), " ", shiny::strong(
        if (nrow(k)) paste(sprintf("%s %s", k$output_id, lab[k$kind]), collapse = ", ") else
          sprintf(t("everything that is left (%d items)"), sum(!d$done)))),
      shiny::tags$button(type = "button", disabled = NA, class = "btn btn-sm btn-primary tk-takeall", style = "display: none;", `data-ns` = ns(""),
                         `data-label` = t("Take the %d proposals ticked, and check")))
  })
  output$talk_est <- shiny::renderUI({
    d <- items()
    if (is.null(d) || !is.null(talk()$asking)) return(NULL)
    k <- about()
    # (before the first message: what "explain everything" takes)
    first <- !length(talk()$turns)
    e <- tryCatch(tfl_ai_talk(path(), if (length(k)) k, text = if (!first) "?", dry_run = TRUE), error = function(e) NULL)
    if (isTRUE(e$warm)) shiny::invalidateLater(30000, session)
    if (!is.null(e)) shiny::span(class = "small text-muted", .ai_talk_est_words(e, t))
  })
  output$talk_close <- shiny::renderUI({
    d <- items()
    x <- d[match(open() %||% "", d$item), , drop = FALSE]
    if (is.null(d) || is.na(x$item)) return(NULL)
    shiny::tagList(
      if (identical(x$how, "left")) .ai_talk_button(ns, "unleave", t("Back to what is left"), "btn-outline-secondary", what = x$item) else
        if (!x$done && !x$kind %in% c("error", "needed"))
          .ai_talk_button(ns, "leave", t("Leave it as it is (with the reason)"), "btn-outline-secondary", what = x$item, once = FALSE),
      .ai_talk_button(ns, "later", t("Later"), "btn-outline-secondary", once = FALSE))
  })

  go <- function(item) {
    open(item)
    session$sendCustomMessage("ai-talk", list(here = item))
  }
  nxt <- function() {
    d <- items()
    left <- which(!d$done)
    at <- match(open() %||% "", d$item, nomatch = 0L)
    left <- c(left[left > at], left[left < at])
    if (length(left)) go(d$item[left[1L]])
  }
  shiny::observeEvent(input$talk_pick, {
    it <- input$talk_pick$item
    if (identical(it, open())) open(NULL) else go(it)
  })
  shiny::observeEvent(input$talk_tick, {
    a <- input$talk_tick
    ticks(if (isTRUE(a$on)) union(ticks(), a$item) else setdiff(ticks(), a$item))
  })
  # from step 3: that very item (a report's first one that is left)
  shiny::observeEvent(input$talk_go, {
    d <- items()
    it <- input$talk_go$item
    if (is.null(it) && !is.null(input$talk_go$id)) {
      k <- which(d$output_id == input$talk_go$id & .ai_talk_is_finding(d$item))
      it <- d$item[k[order(d$done[k])]][1L]
    }
    bslib::nav_select("step", "talk", session = session)
    if (length(it) && !is.na(it)) go(it)
  })
  ask <- function(items, text) {
    ok <- !is.null(guarded(.ai_talk_start(path(), items, text)))
    session$sendCustomMessage("ai-talk", if (ok) list(sent = !is.null(text), asking = TRUE) else list(back = text, asking = FALSE))
    if (ok) ticks(character())
    bump()
  }
  shiny::observeEvent(input$talk_say, {
    k <- about()
    ask(if (length(k)) k, input$talk_say$text)
  })
  said <- function(r) {
    bad <- r[!r$ok, , drop = FALSE]
    if (nrow(bad)) notify(paste(sprintf("%s: %s", bad$what, bad$message), collapse = "\n"), "error")
  }
  leaving <- NULL
  shiny::observeEvent(input$talk_act, {
    a <- input$talk_act
    p <- path()
    shiny::req(p, a$act)
    d <- items()
    w <- unlist(a$what)
    switch(
      a$act,
      later = nxt(),
      send = again$open(),
      list = bslib::nav_select("step", "list", session = session),
      check = check_all(),
      explain = ask(d$item[!d$done & !d$explained], NULL),
      retry = {
        e <- talk()$error
        ask(intersect(unlist(e$items), d$item), e$text)
      },
      again = ask(d$item[d$output_id == w & .ai_talk_is_finding(d$item) & !d$done],
                  t("Please look at the draft as it is now, and propose the change again.")),
      adopt = {
        # (a proposal for a draft: under construction; an answer, "request:Q1", is taken)
        w <- w[grepl(":", w, fixed = TRUE)]
        if (!length(w)) return()
        r <- shiny::withProgress(message = t("Writing and checking..."), value = 0.4, guarded(suppressMessages(tfl_ai_talk_adopt(p, w))))
        if (!is.null(r)) said(r)
        if (any(r$kind == "draft")) on_check()
      },
      unleave = guarded(tfl_ai_talk_leave(p, w, NULL)),
      leave = {
        leaving <<- w
        shiny::showModal(shiny::modalDialog(
          title = t("Leave it as it is"), d$short[match(w, d$item)],
          shiny::textAreaInput(ns("talk_reason"), t("The reason (kept with the item, and told to the AI)"), rows = 3, width = "100%"),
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
  list(items = items, talk = talk, about = about, on = function() on())
}
