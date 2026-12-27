# ============================================================================
#  The AI tab's questions (spec 6-1-5-1; 6-6-6-2, 6-6-6-3, 6-6-6-6): in step
#  3, the questions of the study's API requests as tfl_ai_api_questions()
#  gives them -- a row a question: its request, its number, the question,
#  the default the AI took, the answer.  "Save the answers" writes every
#  changed row with one call of tfl_ai_api_answer() and sends nothing; "Send
#  again" sends, after a dialog, the requests an answer changes
#  (tfl_ai_api_start(answered = TRUE)).  The card only calls these
#  functions: what is answered, and what is sent again, is theirs to say.
#
#  A row is made once and never drawn again: its field keeps what is typed
#  in it, and the cursor, while questions arrive (a job writes them as it
#  goes).  What changes in a row afterwards -- its note, its marks -- is
#  sent to the page as a message.  A row whose question went away while its
#  field holds text that is not saved stays, marked, until that text is
#  thrown away.
#
#  The questions are read again only when their files changed: a poll every
#  3 s looks at the times of ai/api/questions-*.yml, ai/api/answers.yml and
#  ai/decisions.md.  The poll is the page's background work and never veils
#  the page.
# ============================================================================

.ai_questions_poll_ms <- 3000L
.ai_questions_job_ms <- 5000L

.ai_questions_css <- "
.aq-head, .aq-row { display: grid; grid-template-columns: 7.5rem 3rem minmax(0, 1fr) 13rem 18rem;
  column-gap: .75rem; align-items: start; }
.aq-head { font-size: .78rem; font-weight: 600; color: #6c757d; border-bottom: 1px solid #dee2e6;
  padding-bottom: .25rem; }
.aq-row { font-size: .84rem; padding: .4rem 0; border-bottom: 1px solid #eef0f2; }
.aq-row > div { overflow-wrap: anywhere; }
.aq-row .form-group { margin-bottom: 0; width: 100%; }
.aq-row .aq-ans textarea { font-size: .84rem; line-height: 1.4; padding: .2rem .45rem; min-height: 1.9rem; width: 100%;
  resize: none; overflow-y: hidden; }
.aq-row .aq-same { font-size: .78rem; display: block; margin-top: .15rem; }
.aq-row .aq-note { font-size: .78rem; color: #0d6efd; }
.aq-row.aq-dirty .aq-note { color: #b45309; }
.aq-row.aq-dirty .aq-ans textarea { border-color: #b45309; }
.aq-row .aq-why { font-size: .78rem; color: #6c757d; white-space: pre-line; }
.aq-row .aq-choices { margin-bottom: .25rem; display: flex; flex-wrap: wrap; gap: .25rem; }
.aq-row .aq-choice { font-size: .76rem; padding: .05rem .4rem; text-align: left; }
.aq-row .aq-choice.aq-chosen { background: #0d6efd; border-color: #0d6efd; color: #fff; }
.aq-row .aq-drop { display: none; font-size: .76rem; padding: .05rem .4rem; margin-top: .2rem; }
.aq-row.aq-gone { background: #fff8e6; }
.aq-row.aq-gone .aq-note { color: #b45309; }
.aq-row.aq-gone .aq-drop { display: inline-block; }
.aq-row.aq-gone .aq-same, .aq-row.aq-late .aq-same, .aq-row.aq-gone .aq-choices { display: none; }
.aq-row > .aq-ask { grid-column: 3 / -1; }
.aq-row.aq-gone .aq-ask { display: none; }
.aq-card.aq-empty .aq-head, .aq-card.aq-empty .aq-filter { display: none; }
.aq-card.aq-only-open .aq-row.aq-hide { display: none; }
.aq-rows { max-height: max(18rem, calc(100vh - 17rem)); overflow-y: auto; scrollbar-gutter: stable; }
.aq-head { overflow: hidden; scrollbar-gutter: stable; }
.aq-job.recalculating { opacity: 1; }
.aq-why-off { font-size: .78rem; color: #6c757d; text-align: right; margin-bottom: .25rem; }
.aq-before { font-size: .8rem; margin-top: .5rem; }
.aq-before table { font-size: .8rem; }
"

# The page's part: "the default as it is" and a choice's button fill the
# row's field (the field is the one thing the server reads); the filter
# hides the answered rows; a message from the server sets each row's note
# and marks
.ai_questions_js <- "
(function() {
  function fire(el) { el.dispatchEvent(new Event('input', { bubbles: true })); }
  // a row brought to what its field holds: the field as high as its text
  // (one line to eight, then it scrolls), the tick of 'the default as it
  // is', the choice that is the field's text
  function mark(row) {
    var f = row.querySelector('.aq-ans textarea');
    if (!f) return;
    var v = f.value.trim(), c = row.querySelector('.aq-same input');
    if (c) c.checked = v !== '' && v === (row.dataset.def || '').trim();
    row.querySelectorAll('.aq-choice').forEach(function(b) {
      b.classList.toggle('aq-chosen', v !== '' && v === (b.dataset.text || '').trim());
    });
    if (!f.offsetParent) return;
    var cs = getComputedStyle(f), line = parseFloat(cs.lineHeight) || 19;
    var extra = parseFloat(cs.paddingTop) + parseFloat(cs.paddingBottom) + parseFloat(cs.borderTopWidth) + parseFloat(cs.borderBottomWidth);
    f.style.height = 'auto';
    var want = f.scrollHeight + parseFloat(cs.borderTopWidth) + parseFloat(cs.borderBottomWidth), max = 8 * line + extra;
    f.style.height = Math.min(want, max) + 'px';
    f.style.overflowY = want > max ? 'auto' : 'hidden';
  }
  function all() { document.querySelectorAll('.aq-row').forEach(mark); }
  document.addEventListener('change', function(e) {
    var c = e.target;
    if (!c.matches) return;
    if (c.matches('.aq-filter input')) {
      // (the rows answered now are hidden; a row answered later stays
      // where it is until the filter is set again)
      var card = c.closest('.aq-card');
      if (!card) return;
      card.querySelectorAll('.aq-row').forEach(function(r) {
        r.classList.toggle('aq-hide', c.checked && r.classList.contains('aq-answered') &&
          !r.classList.contains('aq-dirty') && !r.classList.contains('aq-gone') && !r.contains(document.activeElement));
      });
      card.classList.toggle('aq-only-open', c.checked);
      return;
    }
    if (!c.matches('.aq-same input')) return;
    var row = c.closest('.aq-row'), f = row.querySelector('.aq-ans textarea');
    f.value = c.checked ? (row.dataset.def || '') : '';
    fire(f);
  });
  document.addEventListener('click', function(e) {
    var b = e.target.closest ? e.target.closest('.aq-choice, .aq-drop') : null;
    if (!b) return;
    var row = b.closest('.aq-row');
    if (b.classList.contains('aq-drop')) {
      Shiny.setInputValue(b.dataset.input, row.dataset.n, { priority: 'event' });
      return;
    }
    var f = row.querySelector('.aq-ans textarea');
    f.value = b.dataset.text || '';
    fire(f);
  });
  document.addEventListener('input', function(e) {
    var row = e.target.closest ? e.target.closest('.aq-row') : null;
    if (row && e.target.matches('.aq-ans textarea')) mark(row);
  });
  $(function() {
    // (the server set a field; step 3 came into view; the window's width changed)
    $(document).on('shiny:updateinput', function(e) {
      var row = e.target.closest ? e.target.closest('.aq-row') : null;
      if (row) setTimeout(function() { mark(row); }, 0);
    });
    $(document).on('shown.bs.tab', function() { setTimeout(all, 0); });
    window.addEventListener('resize', all);
    Shiny.addCustomMessageHandler('ai-questions', function(x) {
      var card = document.getElementById(x.card);
      if (card) card.classList.toggle('aq-empty', !!x.empty);
      (x.rows || []).forEach(function(r) {
        var row = document.getElementById(r.row);
        if (!row) return;
        ['aq-answered', 'aq-dirty', 'aq-gone', 'aq-late'].forEach(function(k) { row.classList.toggle(k, (r.cls || []).indexOf(k) >= 0); });
        var n = row.querySelector('.aq-note');
        if (n) n.textContent = r.note || '';
        mark(row);
      });
    });
  });
})();
"

# The card's place in step 3
#' @noRd
ai_questions_panel <- function(ns, t) {
  bslib::card(
    id = ns("q_card"), class = "mb-3 aq-card aq-empty",
    shiny::tags$style(shiny::HTML(.ai_questions_css)),
    shiny::tags$script(shiny::HTML(.ai_questions_js)),
    bslib::card_header(
      class = "d-flex flex-wrap gap-2 align-items-center",
      shiny::span(class = "me-auto", with_tip(
        paste0(t("The AI's questions"), " (tfl_ai_api_questions)"),
        c(t("Where the AI did not know, it took a default, wrote on and asks. An answer is saved in ai/decisions.md and nothing is sent."),
          t("A request is sent again only when you press the button, and only a request an answer changes."))),
        " ", shiny::uiOutput(ns("q_count"), inline = TRUE)),
      shiny::tags$label(class = "small aq-filter mb-0",
                        shiny::tags$input(type = "checkbox", class = "form-check-input"), " ",
                        t("Not answered only")),
      # (8-7-7: until the count and the buttons are there, a turning mark in
      # their place)
      shiny::span(id = ns("q_buttons"), class = "shiny-html-output",
                      shiny::span(class = "spinner-border spinner-border-sm text-secondary", role = "status"),
                      shiny::span(class = "small text-muted ms-1", t("Reading the questions")))),
    bslib::card_body(
      class = "py-2",
      shiny::div(
      shiny::uiOutput(ns("q_job"), class = "aq-job"),
      shiny::uiOutput(ns("q_why")),
      shiny::uiOutput(ns("q_note")),
      shiny::div(class = "aq-head",
                 shiny::div(t("Request")), shiny::div(t("No.")), shiny::div(t("Question")),
                 shiny::div(t("The default the AI took")), shiny::div(paste0(t("Answer"), " (answer)"))),
      # (many questions: the rows scroll in their own place, so that the
      # two buttons stay in view)
      shiny::div(id = ns("q_rows"), class = "aq-rows"),
      shiny::uiOutput(ns("q_before")))))
}

# A question's text for the row: its number, its request and the default it
# took are in their own columns
.ai_questions_label <- function(text, request = NULL) {
  p <- .ai_api_question_parts(as.character(text)[1L], ids = character(), request = request)$question
  if (!is.na(p)) return(p)
  x <- sub("\\s*--\\s*default taken:.*$", "", as.character(text), ignore.case = TRUE)
  x <- sub("^\\s*(-\\s*)?Q[0-9]+\\s+(BLOCKER\\s+)?(\\[[^]]*\\]\\s*)?", "", x)
  trimws(x)
}

# A row's key: its request, its number and its whole text -- a request sent
# again writes its questions anew, and the same number may then ask another
# thing, or the same with other choices: the row is then made anew
.ai_questions_key <- function(q) paste(q$request, q$id, gsub("\\s+", " ", trimws(q$text)), sep = "\r")

# An answer as it will be kept (tfl_ai_api_answer(): one line)
.ai_questions_fold <- function(x) {
  if (is.null(x) || !length(x) || is.na(x)) return("")
  gsub("\\s*[\r\n]+\\s*", " / ", trimws(as.character(x)))
}

# "Ask the AI" in a row (6-6-6-5; R/ai_ask_ui.R): below the row's cells, over
# their width, and after the answer's field -- the page's script takes a
# row's first textarea for the answer
.ai_questions_ask_id <- function(n) paste0("q_ask_", n)
.ai_questions_ask <- function(ns, n, t) {
  shiny::div(class = "aq-ask", ai_ask_ui(ns(.ai_questions_ask_id(n)), t))
}

# One row.  `n` the row's number on the page (never used again), `q` a row
# of tfl_ai_api_questions()
.ai_questions_row <- function(ns, n, q, t) {
  def <- if (is.na(q$default_taken)) "" else q$default_taken
  text <- if (!is.null(q$question) && !is.na(q$question) && nzchar(q$question)) q$question else .ai_questions_label(q$text)
  ch <- if (is.null(q$choices)) NULL else q$choices[[1L]]
  field <- shiny::textAreaInput(ns(paste0("q_a_", n)), NULL, value = if (isTRUE(q$answered)) q$answer else "",
                                rows = 1, width = "100%", placeholder = t("Type the answer"))
  shiny::div(
    id = ns(paste0("q_row_", n)), class = "aq-row", `data-n` = n, `data-def` = def,
    shiny::div(q$request),
    shiny::div(q$id),
    shiny::div(
      if (isTRUE(q$blocker)) shiny::span(class = "badge text-bg-danger me-1", t("An answer is needed")),
      text,
      if (isTRUE(q$blocker)) {
        shiny::div(class = "aq-why",
                   if (!is.null(q$no_default) && !is.na(q$no_default) && nzchar(q$no_default)) q$no_default else
                     t("No default: the AI could not go on without an answer, so this request's draft is not written yet."))
      },
      if (!is.null(q$where) && !is.na(q$where) && nzchar(q$where)) shiny::div(class = "aq-why", q$where)),
    shiny::div(if (nzchar(def)) def else "\u2014"),
    shiny::div(
      class = "aq-ans",
      # (the choices the AI gave, the default first: a press fills the field)
      if (is.data.frame(ch) && nrow(ch)) {
        shiny::div(class = "aq-choices", lapply(seq_len(nrow(ch)), function(i) {
          shiny::tags$button(type = "button", class = "btn btn-outline-secondary aq-choice",
                             `data-text` = ch$text[i], title = ch$effect[i], ch$text[i])
        }))
      },
      field,
      if (nzchar(def)) {
        shiny::tags$label(class = "aq-same",
                          shiny::tags$input(type = "checkbox", class = "form-check-input"), " ",
                          t("The default as it is (not sent again)"))
      },
      shiny::div(class = "aq-note"),
      shiny::tags$button(type = "button", class = "btn btn-outline-secondary aq-drop",
                         `data-input` = ns("q_drop"), t("Throw this text away"))),
    .ai_questions_ask(ns, n, t))
}

# What the poll looks at: the questions' files, what each answer answered
# and decisions.md -- names, times and sizes, no file read
.ai_questions_stamp <- function(study_dir) {
  if (is.null(study_dir)) return(NULL)
  d <- file.path(study_dir, "ai", "api")
  f <- c(list.files(d, "^questions-.*[.]yml$", full.names = TRUE), file.path(d, "answers.yml"),
         file.path(study_dir, "ai", "decisions.md"))
  fi <- file.info(f, extra_cols = FALSE)
  list(study_dir, f, fi$mtime, fi$size)
}

# A row's note and marks.  `r` the row as the server keeps it, `dirty`
# whether what its field holds is not saved, `send` the requests an answer
# changes, `emptied` whether a saved answer was taken out of the field
.ai_questions_state <- function(r, dirty, send, t, emptied = FALSE) {
  if (isTRUE(r$gone)) {
    return(list(cls = list("aq-gone"),
                note = t("This question is no longer asked (its request was sent again). The text here is not saved: copy what you need, then throw it away.")))
  }
  # (late: every answer of the row is sent, the default too)
  late <- if (isTRUE(r$late)) list("aq-late")
  if (dirty) {
    return(list(cls = c(list("aq-dirty"), late),
                note = if (emptied) t("Not saved yet: saving takes the answer back, and the default holds again.") else t("Not saved yet")))
  }
  if (!isTRUE(r$answered)) return(list(cls = list(), note = ""))
  # (whether a request goes again is said at its rows with another answer,
  # and beside the button: a row saved with its default says only that)
  none <- isTRUE(r$blocker) || is.null(r$def) || is.na(r$def) || !nzchar(r$def)
  differs <- isTRUE(r$late) || none || !isTRUE(.ai_api_same(r$saved, r$def))
  list(cls = c(list("aq-answered"), late),
       note = if (differs && r$request %in% send) {
         sprintf(if (isTRUE(r$late)) t("Saved. The draft was written before this answer: %s can be sent again.") else
           if (none) t("Saved. %s can be sent again.") else t("Saved. It differs from the default: %s can be sent again."), r$request)
       } else if (differs) t("Saved.") else t("Saved. The default as it is."))
}

# When an answer was given, to the minute; "" where it is not known
.ai_questions_when <- function(x) ifelse(is.na(x), "", substr(x, 1L, 16L))

# The list "answered before" (6-6-6-4-2): the answers whose question is no
# longer asked, each with what it answered
.ai_questions_before <- function(b, t, input = "") {
  if (is.null(b) || !nrow(b)) return(NULL)
  shiny::tags$details(
    class = "aq-before",
    shiny::tags$summary(sprintf(t("Answered before: %d (kept in ai/decisions.md; the AI goes by them)"), nrow(b))),
    shiny::div(class = "small text-muted", t("The drafts were made with these answers. After taking one back, send its request again in step 2 to have them follow.")),
    shiny::tags$table(
      class = "table table-sm mb-0",
      shiny::tags$thead(shiny::tags$tr(lapply(c(t("Request"), t("No."), t("Question then"), t("Answer"), t("Answered on"), ""), shiny::tags$th))),
      shiny::tags$tbody(lapply(seq_len(nrow(b)), function(i) {
        shiny::tags$tr(shiny::tags$td(b$request[i]), shiny::tags$td(b$id[i]),
                       shiny::tags$td(.ai_questions_label(b$question[i], b$request[i])), shiny::tags$td(b$answer[i]),
                       shiny::tags$td(class = "text-nowrap", .ai_questions_when(b$when[i])),
                       shiny::tags$td(shiny::tags$button(
                         type = "button", class = "btn btn-outline-secondary btn-sm py-0 aq-back",
                         onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", input, b$decision[i]), t("Take back"))))
      }))))
}

# Answers an earlier version wrote at another request's report
# (.ai_api_answers_misplaced()): what to put right in ai/decisions.md.  Nothing
# is changed by itself
.ai_questions_wrong <- function(w, t) {
  if (is.null(w) || !nrow(w)) return(NULL)
  shiny::div(class = "alert alert-warning py-2 small mb-2 aq-wrong", role = "alert", lapply(seq_len(nrow(w)), function(i) {
    shiny::div(
      sprintf(t("The answer to %s of %s stands at %s, a report of another request: an earlier version wrote it there. In ai/decisions.md, line %s, put %s into the square brackets."),
              w$id[i], w$request[i], w$at[i], w$decision[i], w$own[i]),
      if (!is.na(w$other[i])) paste0(" ", sprintf(t("Then answer %s of %s again, also when its default is right: its line was written over."),
                                                  w$id[i], w$other[i])))
  }))
}

# The dialog before the requests are sent again
.ai_questions_modal <- function(send, conn, ns, t, study_dir, unread = character(), summary = NULL) {
  goes <- is.null(summary$error)
  shiny::modalDialog(
    title = t("Send again the requests an answer changes"),
    shiny::tags$ul(
      shiny::tags$li(sprintf(t("Requests: %d (%s)"), length(send), paste(send, collapse = ", "))),
      shiny::tags$li(sprintf(t("Connection: %s (model %s)"), conn$name, conn$model %||% "-")),
      .ai_again_said(study_dir, send, t)),
    # (nothing can be sent: why, and no word on a send)
    if (goes) shiny::p(.ai_api_sends_said(t)),
    .ai_summary_said(summary, t),
    if (goes) .ai_unread_said(unread, t),
    if (goes) shiny::div(class = "alert alert-warning py-2 mb-0", t("These requests are sent once more. It costs once more.")),
    footer = .ai_send_footer(ns("q_send_go"), t, summary))
}

# The server part, in the AI module: `path()` the study's folder, `jobs()`
# the jobs card's list (a send going on turns only "send again" off).
# Gives list(counts(): n, open; need(): the open ones a draft waits for; unsaved(): the rows whose field holds text
# that is not saved; reads()).
#' @noRd
ai_questions_server <- function(input, output, session, path, t, guarded = identity, jobs = function() NULL) {
  ns <- session$ns
  study_dir <- NULL
  stamp_now <- function() .ai_questions_stamp(study_dir)
  stamp <- shiny::reactivePoll(.ai_questions_poll_ms, session, checkFunc = stamp_now, valueFunc = stamp_now)
  kick <- shiny::reactiveVal(0L)
  again <- function() kick(shiny::isolate(kick()) + 1L)
  reads <- 0L
  last <- list()
  # what was read: list(q, send, before), set only when it was read again
  read <- shiny::reactiveVal(NULL)
  # the rows on the page, by key: n, request, id, answered, saved (the
  # answer in decisions.md), sent (the text the last save wrote), gone
  rows <- list()
  # each row's "Ask the AI", by the row's number: list(stop())
  asks <- list()
  ask_on <- function(n, p, request, id) {
    asks[[as.character(n)]] <<- ai_ask_server(
      .ai_questions_ask_id(n), p, request, id, t = t, session = session, on_change = again,
      # (only the field: the person still saves)
      on_answer = function(text) shiny::updateTextAreaInput(session, paste0("q_a_", n), value = text))
  }
  count <- 0L
  rows_p <- NULL
  rows_ver <- shiny::reactiveVal(0L)
  told <- list()
  told_empty <- NULL
  # the rows whose field holds text that is not saved; of them, the rows
  # of a question gone
  n_dirty <- shiny::reactiveVal(0L)
  n_gone <- shiny::reactiveVal(0L)

  shiny::observe({
    p <- path()
    study_dir <<- p
    stamp()
    kick()
    now <- stamp_now()
    # (a save, a send: read again whatever the files' times say)
    if (identical(p, last$p) && identical(now, last$stamp) && identical(kick(), last$kick)) return()
    last <<- list(p = p, stamp = now, kick = kick())
    if (is.null(p)) return(read(NULL))
    reads <<- reads + 1L
    read(tryCatch(list(p = p, q = tfl_ai_api_questions(p), send = .ai_api_answered(p)$send,
                       before = .ai_api_answers_before(p), newer = .ai_api_answers_newer(p), wrong = .ai_api_answers_misplaced(p)),
                  error = function(e) list(p = p, q = NULL, send = character(), before = NULL)))
  })

  field <- function(n) .ai_questions_fold(input[[paste0("q_a_", n)]])
  # (an emptied field too: its answer is taken back.  One the page has not
  # sent yet is not empty)
  is_dirty <- function(r) {
    if (is.null(input[[paste0("q_a_", r$n)]])) return(FALSE)
    v <- field(r$n)
    # (typed in and the same again: the person says it anew)
    if (isTRUE(r$touched) && isTRUE(r$answered) && nzchar(v)) return(TRUE)
    !identical(v, r$saved %||% "") && !identical(v, r$sent)
  }
  drop_row <- function(k) {
    shiny::removeUI(paste0("#", ns(paste0("q_row_", rows[[k]]$n))), immediate = TRUE)
    asks[[as.character(rows[[k]]$n)]]$stop()
    asks[[as.character(rows[[k]]$n)]] <<- NULL
    rows[[k]] <<- NULL
  }
  # the rows' notes and marks, told to the page when they changed
  tell <- function() {
    x <- shiny::isolate(read())
    st <- lapply(rows, function(r) {
      y <- .ai_questions_state(r, is_dirty(r), x$send %||% character(), t, !nzchar(field(r$n)))
      # (an answer's date beside what is said of it)
      if ("aq-answered" %in% y$cls && !is.na(r$when)) y$note <- paste0(y$note, " (", .ai_questions_when(r$when), ")")
      # (its question came back: a newer answer may be on the same matter, or not)
      w <- x$newer$when[x$newer$request %in% r$request & x$newer$id %in% r$id]
      if ("aq-answered" %in% y$cls && length(w)) {
        y$note <- paste(y$note, sprintf(t("A newer answer of this request is under \"Answered before\" (%s): if it is on the same matter, the AI goes by it."), .ai_questions_when(w[1L])))
      }
      y
    })
    n_dirty(sum(vapply(st, function(s) "aq-dirty" %in% s$cls, NA)))
    n_gone(sum(vapply(st, function(s) "aq-gone" %in% s$cls, NA)))
    new <- !vapply(names(st), function(k) identical(st[[k]], told[[k]]), NA)
    empty <- !length(rows)
    if (!any(new) && identical(empty, told_empty)) return()
    told <<- st
    told_empty <<- empty
    session$sendCustomMessage("ai-questions", list(
      card = ns("q_card"), empty = empty,
      rows = unname(lapply(names(st)[new], function(k) {
        c(list(row = ns(paste0("q_row_", rows[[k]]$n))), st[[k]])
      }))))
  }

  # the page's rows brought to what was read: new questions get a row, a
  # question gone loses its row -- unless its field holds unsaved text
  shiny::observe({
    x <- read()
    shiny::isolate({
      if (is.null(x) || !identical(x$p, rows_p)) {
        for (k in names(rows)) drop_row(k)
        told <<- list()
        rows_p <<- x$p
      }
      q <- x$q
      q <- if (is.null(q)) NULL else q[!is.na(q$id), , drop = FALSE]
      # (those that need an answer first, then by request; a row there
      # stays where it is)
      if (!is.null(q)) q <- q[order(!(q$blocker & !q$answered), method = "radix"), , drop = FALSE]
      keys <- if (is.null(q)) character() else .ai_questions_key(q)
      for (k in setdiff(names(rows), keys)) {
        if (is_dirty(rows[[k]]) && nzchar(field(rows[[k]]$n))) rows[[k]]$gone <<- TRUE else drop_row(k)
      }
      prev <- NULL
      fresh <- list()
      flush <- function() {
        if (!length(fresh)) return()
        shiny::insertUI(if (is.null(prev)) paste0("#", ns("q_rows")) else paste0("#", ns(paste0("q_row_", prev))),
                        where = if (is.null(prev)) "afterBegin" else "afterEnd", ui = shiny::tagList(fresh),
                        immediate = TRUE)
        fresh <<- list()
      }
      for (i in seq_along(keys)) {
        k <- keys[i]
        saved <- if (isTRUE(q$answered[i])) .ai_questions_fold(q$answer[i]) else ""
        if (is.null(rows[[k]])) {
          count <<- count + 1L
          rows[[k]] <<- list(n = count, request = q$request[i], id = q$id[i], answered = q$answered[i],
                             text = q$text[i], saved = saved, gone = FALSE, blocker = q$blocker[i], def = q$default_taken[i],
                             when = q$answered_at[i],
                             late = q$late[i])
          fresh[[length(fresh) + 1L]] <- .ai_questions_row(ns, count, q[i, , drop = FALSE], t)
          ask_on(count, x$p, q$request[i], q$id[i])
        } else {
          flush()
          r <- rows[[k]]
          # (an answer written elsewhere, or the save just made kept in
          # other words: the field shows what the file holds -- unless it
          # holds something typed since)
          v <- field(r$n)
          if (!identical(v, saved) && (identical(v, r$saved) || identical(v, r$sent))) {
            .text_unless_typed(session, paste0("q_a_", r$n), saved)
            r$sent <- saved
          }
          if (!identical(r$when, q$answered_at[i]) || !identical(r$saved, saved)) r$touched <- NULL
          r$saved <- saved
          r$answered <- q$answered[i]
          r$when <- q$answered_at[i]
          r$late <- q$late[i]
          r$gone <- FALSE
          rows[[k]] <<- r
          prev <- r$n
          next
        }
        # (a run of new rows goes in with one message, after the row before)
        if (i == length(keys) || !is.null(rows[[keys[i + 1L]]])) {
          flush()
          prev <- rows[[k]]$n
        }
      }
      tell()
      rows_ver(rows_ver() + 1L)
    })
  })
  # a field typed in: the row's mark
  shiny::observe({
    rows_ver()
    for (r in rows) input[[paste0("q_a_", r$n)]]
    shiny::isolate({
      for (k in names(rows)) if (!isTRUE(rows[[k]]$touched) && is_dirty(rows[[k]])) rows[[k]]$touched <<- TRUE
      tell()
    })
  })

  output$q_count <- shiny::renderUI({
    x <- read()
    q <- x$q
    if (is.null(q) || !nrow(q)) {
      return(shiny::span(class = "small text-muted",
                         if (NROW(x$before)) t("No question without an answer.") else t("No question from the AI yet.")))
    }
    shiny::span(class = "small text-muted",
                sprintf(t("%d questions, %d not answered"), nrow(q), sum(!q$answered)))
  })
  output$q_note <- shiny::renderUI({
    q <- read()$q
    n <- if (is.null(q)) 0L else sum(q$blocker & !q$answered)
    if (!n && !NROW(read()$wrong)) return(NULL)
    shiny::tagList(
      .ai_questions_wrong(read()$wrong, t),
      if (n) {
        shiny::div(class = "small text-danger mb-2",
                   sprintf(t("%d questions need an answer: without it their requests' drafts are not written."), n))
      })
  })
  output$q_before <- shiny::renderUI(.ai_questions_before(read()$before, t, ns("q_back")))
  # (one of them taken back)
  shiny::observeEvent(input$q_back, {
    p <- path()
    shiny::req(p)
    guarded(suppressMessages(tfl_ai_api_answer_withdraw(p, input$q_back)))
    again()
  })

  # what "send again" needs: the count, the connection, and why it is off
  can <- function() {
    x <- read()
    p <- x$p
    c(.ai_jobs_can(p, jobs(), t, step2 = FALSE), list(send = x$send %||% character()))
  }
  # (why "send again" is off; when it is on, what goes: the requests by
  # name up to three, their number beyond)
  why_off <- function(c0, nd) if (!length(c0$send)) "" else if (nd) t("Save the answers first.") else c0$why
  output$q_buttons <- shiny::renderUI({
    x <- read()
    if (is.null(x) || is.null(x$q) || !nrow(x$q)) return(NULL)
    c0 <- can()
    nd <- n_dirty()
    why <- why_off(c0, nd)
    off <- function(b, on) if (on) shiny::tagAppendAttributes(b, disabled = NA) else b
    shiny::tagList(
      off(shiny::actionButton(ns("q_save"), paste0(t("Save the answers"), " (tfl_ai_api_answer)"),
                              class = paste("btn-sm", if (nd) "btn-primary" else "btn-outline-secondary")), !nd),
      off(shiny::actionButton(ns("q_send"),
                              paste0(sprintf(t("Send again the %d requests an answer changes"), length(c0$send)),
                                     " (answered = TRUE)"),
                              class = paste("btn-sm", if (length(c0$send) && !nzchar(why)) "btn-primary" else "btn-outline-primary")),
          !length(c0$send) || nzchar(why)))
  })
  # (6-6-6-6-1: how far the send is, from the jobs card's list and in its
  # words; drawn again for the time alone while it runs, the rows are not)
  output$q_job <- shiny::renderUI({
    d <- jobs()
    if (!is.null(d) && nrow(d) && identical(d$state[1L], "running")) shiny::invalidateLater(.ai_questions_job_ms, session)
    .ai_jobs_line(d, t)
  })
  output$q_why <- shiny::renderUI({
    x <- read()
    if (is.null(x) || is.null(x$q) || !nrow(x$q)) return(NULL)
    c0 <- can()
    why <- why_off(c0, n_dirty())
    if (!nzchar(why) && length(c0$send)) {
      why <- if (length(c0$send) <= 3L) sprintf(t("Sent again: %s"), paste(c0$send, collapse = ", ")) else
        sprintf(t("Sent again: %d requests"), length(c0$send))
    }
    if (nzchar(why)) shiny::div(class = "aq-why-off", why)
  })

  # Save: every changed row with one call; nothing is sent
  shiny::observeEvent(input$q_save, {
    p <- path()
    shiny::req(p)
    ch <- Filter(function(r) !isTRUE(r$gone) && is_dirty(r), rows)
    if (!length(ch)) return()
    a <- data.frame(request = vapply(ch, function(r) r$request, ""), id = vapply(ch, function(r) r$id, ""),
                    answer = vapply(ch, function(r) field(r$n), ""),
                    # (its words: a reply may have numbered the questions anew just now)
                    question = vapply(ch, function(r) r$text, ""), stringsAsFactors = FALSE)
    # (an emptied answer is taken back)
    full <- nzchar(a$answer)
    for (part in Filter(any, list(full, !full))) {
      done <- guarded(suppressMessages(
        if (all(full[part])) tfl_ai_api_answer(p, a[part, , drop = FALSE]) else tfl_ai_api_answer_withdraw(p, a[part, , drop = FALSE])))
      if (is.null(done)) return(again())
      for (i in which(part)) {
        rows[[names(ch)[i]]]$sent <<- a$answer[i]
        rows[[names(ch)[i]]]$touched <<- NULL
      }
    }
    # (what is read again may be the same as before: the marks then change here alone)
    tell()
    again()
  })
  # a row of a question gone, its text thrown away
  shiny::observeEvent(input$q_drop, {
    k <- names(rows)[vapply(rows, function(r) identical(as.character(r$n), as.character(input$q_drop)), NA)]
    if (!length(k) || !isTRUE(rows[[k]]$gone)) return()
    drop_row(k)
    told[[k]] <<- NULL
    tell()
  })

  # Send again: the dialog first; its button works once
  armed <- NULL
  shiny::observeEvent(input$q_send, {
    c0 <- can()
    if (!length(c0$send) || nzchar(c0$why) || n_dirty() || is.null(c0$conn)) return()
    armed <<- list(p = path(), unread = .ai_subject_ids(path())$unread)
    shiny::showModal(.ai_questions_modal(c0$send, c0$conn, ns, t, path(), armed$unread, .ai_summary_ready(path())))
  })
  shiny::observeEvent(input$q_send_go, {
    a <- armed
    armed <<- NULL
    shiny::removeModal()
    if (is.null(a) || !identical(a$p, path())) return()
    guarded(tfl_ai_api_start(a$p, answered = TRUE, unread_ok = a$unread))
    again()
  })

  list(counts = shiny::reactive({
         q <- read()$q
         if (is.null(q)) list(n = 0L, open = 0L) else list(n = nrow(q), open = sum(!q$answered))
       }),
       # (those without an answer whose drafts wait for it)
       need = shiny::reactive({
         q <- read()$q
         if (is.null(q)) 0L else sum(q$blocker & !q$answered)
       }),
       unsaved = shiny::reactive(n_dirty() + n_gone()),
       rows = function() rows, reads = function() reads)
}
