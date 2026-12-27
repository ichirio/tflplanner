# ============================================================================
#  Step 3: "Mend it through the AI" beside an ERROR or WARNING's fix text
#  (spec 6-6-1-2-2, 6-6-1-2-3)
# ============================================================================
#
#  The button opens a dialog with what tfl_ai_api_start(fix = , dry_run =
#  TRUE) gives; its "Send" calls the same function.  Nothing is sent before.

# Why the button is off ("" when it is on): `d` the jobs card's list
.ai_fix_why <- function(study_dir, d, t) {
  if (is.null(study_dir)) return("")
  why <- .ai_jobs_can(study_dir, d, t, step2 = FALSE)$why
  if (nzchar(why)) sprintf(t("\"Mend it through the AI\" cannot be pressed: %s"), why) else ""
}

# The button (its press: input$act with the kind "mend", as its neighbours')
.ai_fix_button <- function(ns, id, off, t) {
  b <- shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-primary py-0 ai-act",
                          `data-ns` = ns(""), `data-kind` = "mend", `data-what` = "fix", `data-id` = id,
                          t("Mend it through the AI..."))
  if (off) shiny::tagAppendAttributes(b, disabled = NA) else b
}

# 6-6-1-2-6: what a send writes anew, for its dialog
.ai_again_said <- function(study_dir, requests, t) {
  d <- tryCatch(.ai_api_again_list(study_dir, requests), error = function(e) NULL)
  if (is.null(d) || !nrow(d)) return(NULL)
  one <- ifelse(d$changes > 0L, sprintf(t("%s (%d places changed since the AI wrote it)"), d$output_id, d$changes), d$output_id)
  shiny::tagList(
    shiny::tags$li(sprintf(t("Drafts written anew: %s."), paste(one, collapse = ", ")), " ",
                   t("The ones before are kept in ai/.backup/.")),
    if (any(d$changes > 0L)) shiny::tags$li(
      t("The AI is asked to keep what was changed. After the send this is checked, and step 3 says what is not there any more.")))
}

# 6-6-1-2-7: the changes of a report `d` (rows of tfl_ai_api_rewritten()) the
# send did not keep, with the way back
.ai_rewritten_note <- function(d, ns, t) {
  id <- d$output_id[1L]
  ch <- c(added = t("added"), removed = t("removed"), changed = t("changed"))
  btn <- function(kind, label, cls) {
    shiny::tags$button(type = "button", class = paste("btn btn-sm ai-act", cls), `data-ns` = ns(""), `data-kind` = kind,
                       `data-what` = "rewritten", `data-id` = id, label)
  }
  shiny::div(
    class = "alert alert-warning py-2 my-1 ai-rewritten",
    shiny::strong(sprintf(t("%s was written anew: %d of the places changed before the send are not in the new draft."), id, nrow(d))),
    shiny::tags$table(
      class = "table table-sm small my-2", style = "table-layout: fixed;",
      shiny::tags$thead(shiny::tags$tr(lapply(c(t("Where"), t("Change"), t("Before the send"), t("Now")), shiny::tags$th))),
      shiny::tags$tbody(lapply(seq_len(nrow(d)), function(i) shiny::tags$tr(lapply(
        list(d$where[i], ch[[d$change[i]]], if (is.na(d$mine[i])) "" else d$mine[i], if (is.na(d$now[i])) "" else d$now[i]),
        shiny::tags$td, style = "overflow-wrap: anywhere;"))))),
    btn("back", t("Put the draft before back"), "btn-primary"), " ",
    btn("keepnew", t("The new draft is right as it is"), "btn-outline-secondary"),
    shiny::span(class = "small text-muted ms-2", t("The draft before does not have the new answers.")))
}

# What step 3 leaves open, in one sentence ("" when nothing): `need` the
# questions a draft waits for, `status` the last check's counts by status
# (.ai_counts()), `old` whether a draft has changed since -- then the check
# counts no more, and a new one is what is left
.ai_left_words <- function(need, status, old, t, sep = ", ") {
  n <- if (old) c(0L, 0L) else unname(status[c("error", "warning")])
  k <- c(if (need) sprintf(t("questions that need an answer: %d"), need),
         if (n[1L]) sprintf(t("reports at ERROR: %d"), n[1L]), if (n[2L]) sprintf(t("reports at WARNING: %d"), n[2L]))
  paste(c(if (length(k)) sprintf(t("Left to do first: %s."), paste(k, collapse = sep)),
          if (old) t("The drafts have changed since this check: check again.")), collapse = " ")
}

# `x` the dry run's list, `adopted` whether the report is in the study
.ai_fix_modal <- function(id, x, conn, adopted, ns, t, unread = character(), summary = NULL) {
  shiny::modalDialog(
    title = sprintf(t("Mend %s through the AI"), id), size = "l",
    shiny::tags$label(class = "form-label", `for` = ns("mend_text"), t("What the check found (sent as it stands)")),
    shiny::tags$pre(id = ns("mend_text"), class = "border rounded p-2 small",
                    style = "max-height: max(14rem, 42vh); overflow-y: auto; white-space: pre-wrap;", x$text),
    shiny::textAreaInput(ns("mend_say"), t("Your instruction to the AI (may stay empty)"), value = x$instruction %||% "", rows = 3, width = "100%"),
    shiny::p(class = "small text-muted",
             t("The instruction is also written into ai/decisions.md: every later send of this report goes by it.")),
    shiny::tags$ul(
      class = "mb-2",
      shiny::tags$li(sprintf(t("Sent: the request %s with the present draft of %s. The request's other drafts do not change."),
                             x$request, id)),
      shiny::tags$li(sprintf(t("The draft of %s is replaced; the one before is kept in ai/.backup/."), id)),
      if (adopted) shiny::tags$li(t("This report is already copied into the study: copy it again in step 4 afterwards.")),
      shiny::tags$li(sprintf(t("Connection: %s (model %s)"), conn$name, conn$model %||% "-")),
      shiny::tags$li(sprintf(t("Sends about %s tokens. It costs once more. The AI may need more rounds until the check passes."),
                             format(signif(x$tokens, 2), big.mark = ",", scientific = FALSE)))),
    .ai_summary_said(summary, t),
    if (is.null(summary$error)) .ai_unread_said(unread, t),
    footer = shiny::tagList(
      shiny::modalButton(t("Cancel")),
      shiny::actionButton(ns("mend_go"), t("Send"), class = "btn-primary",
                          onclick = "var b = this; setTimeout(function() { b.disabled = true; }, 0);",
                          disabled = if (!is.null(summary$error)) NA)))
}

# The server part, in the AI module.  Gives list(why(): why the buttons are
# off; open(id): the dialog of a report; rewritten(): what the last sends did
# not keep; back(id, back): the draft before put back, or the new one taken)
#' @noRd
ai_fix_server <- function(input, output, session, path, t, guarded = identity, jobs = function() NULL,
                          on_send = function() NULL, on_check = function() NULL) {
  dir <- NULL
  shiny::observe(dir <<- path())
  look <- function() {
    if (is.null(dir)) return(NULL)
    fs <- list.files(file.path(dir, "ai", "api", "rewritten"), full.names = TRUE)
    if (length(fs)) fs <- c(fs, .ai_api_fix_draft(dir, sub("[.]yml$", "", basename(fs))))
    list(dir, fs, file.info(fs, extra_cols = FALSE)$mtime)
  }
  seen <- shiny::reactivePoll(2000L, session, checkFunc = look, valueFunc = look)
  tick <- shiny::reactiveVal(0L)
  rewritten <- shiny::reactive({
    seen()
    tick()
    if (is.null(path())) NULL else tryCatch(tfl_ai_api_rewritten(path()), error = function(e) NULL)
  })
  back <- function(id, back) {
    r <- shiny::withProgress(message = t("Checking..."), value = 0.4,
                             guarded(suppressMessages(tfl_ai_api_draft_back(path(), id, back = back))))
    tick(shiny::isolate(tick()) + 1L)
    if (back && !is.null(r)) on_check()
  }
  # (set only when it changed: the check's table is drawn again only then)
  why <- shiny::reactiveVal("")
  shiny::observe(why(.ai_fix_why(path(), jobs(), t)))
  armed <- NULL
  open <- function(id) {
    p <- path()
    if (is.null(p) || nzchar(.ai_fix_why(p, shiny::isolate(jobs()), t))) return(invisible())
    summary <- .ai_summary_ready(p)
    x <- guarded(suppressMessages(tfl_ai_api_start(p, fix = id, dry_run = TRUE)))
    if (is.null(x)) return(invisible())
    armed <<- list(p = p, id = id, unread = .ai_subject_ids(p)$unread)
    adopted <- file.exists(file.path(tflspec::.study_path("outputs", p), paste0(id, ".yml")))
    # (long findings: the body scrolls, the buttons stay in sight)
    m <- .ai_fix_modal(id, x, tfl_ai_api_study_connection(p), adopted, session$ns, t, armed$unread, summary)
    shiny::showModal(htmltools::tagQuery(m)$find(".modal-dialog")$addClass("modal-dialog-scrollable")$allTags())
  }
  shiny::observeEvent(input$mend_go, {
    a <- armed
    armed <<- NULL
    shiny::removeModal()
    if (is.null(a) || !identical(a$p, path())) return()
    say <- trimws(input$mend_say %||% "")
    guarded(suppressMessages(tfl_ai_api_start(a$p, fix = a$id, instruction = if (nzchar(say)) say,
                                              unread_ok = a$unread)))
    on_send()
  })
  list(why = why, open = open, rewritten = rewritten, back = back)
}
