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
.ai_fix_modal <- function(id, x, conn, adopted, ns, t) {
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
    footer = shiny::tagList(
      shiny::modalButton(t("Cancel")),
      shiny::actionButton(ns("mend_go"), t("Send"), class = "btn-primary",
                          onclick = "var b = this; setTimeout(function() { b.disabled = true; }, 0);")))
}

# The server part, in the AI module.  Gives list(why(): why the buttons are
# off; open(id): the dialog of a report)
#' @noRd
ai_fix_server <- function(input, output, session, path, t, guarded = identity, jobs = function() NULL,
                          on_send = function() NULL) {
  # (set only when it changed: the check's table is drawn again only then)
  why <- shiny::reactiveVal("")
  shiny::observe(why(.ai_fix_why(path(), jobs(), t)))
  armed <- NULL
  open <- function(id) {
    p <- path()
    if (is.null(p) || nzchar(.ai_fix_why(p, shiny::isolate(jobs()), t))) return(invisible())
    x <- guarded(suppressMessages(tfl_ai_api_start(p, fix = id, dry_run = TRUE)))
    if (is.null(x)) return(invisible())
    armed <<- list(p = p, id = id)
    adopted <- file.exists(file.path(tflspec::.study_path("outputs", p), paste0(id, ".yml")))
    # (long findings: the body scrolls, the buttons stay in sight)
    m <- .ai_fix_modal(id, x, tfl_ai_api_study_connection(p), adopted, session$ns, t)
    shiny::showModal(htmltools::tagQuery(m)$find(".modal-dialog")$addClass("modal-dialog-scrollable")$allTags())
  }
  shiny::observeEvent(input$mend_go, {
    a <- armed
    armed <<- NULL
    shiny::removeModal()
    if (is.null(a) || !identical(a$p, path())) return()
    say <- trimws(input$mend_say %||% "")
    guarded(suppressMessages(tfl_ai_api_start(a$p, fix = a$id, instruction = if (nzchar(say)) say)))
    on_send()
  })
  list(why = why, open = open)
}
