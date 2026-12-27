# ============================================================================
#  "Ask the AI" under a question of the AI (spec 6-6-6-5, 6-6-1-18-6): a
#  link, and below it the talk about that one question
# ============================================================================
#
#  One module a question's row; the row's card calls it (`on_answer` puts the
#  suggested answer into the card's field, nothing is saved here).  Nothing
#  is sent without a press.  The AI is asked in a process of its own
#  (.ai_api_ask_start()): the app goes on, and the talk's file holds the
#  reply when the person comes back.

.ai_ask_poll_ms <- 1000L

ai_ask_ui <- function(id, t = identity) {
  ns <- shiny::NS(id)
  shiny::div(
    class = "ai-ask",
    shiny::actionLink(ns("open"), t("Ask the AI"), class = "small",
                      # (opened in the last row seen, the box would be out of sight)
                      onclick = paste0("var b = $(this).next('.ai-ask-box').toggle()[0]; ",
                                       "setTimeout(function() { if (b.offsetParent) b.scrollIntoView({block: 'nearest'}); }, 600);")),
    shiny::div(
      class = "ai-ask-box border rounded p-2 mt-1", style = "display: none;",
      shiny::uiOutput(ns("talk")),
      shiny::uiOutput(ns("state")),
      shiny::uiOutput(ns("go")),
      shiny::div(class = "mt-2 mb-1",
                 shiny::textAreaInput(ns("text"), t("Your own question to the AI"), value = "", rows = 2, width = "100%")),
      shiny::uiOutput(ns("own"))))
}

# The words for a try that failed: as those of a connection's test
.ai_ask_error_words <- function(e, conn, t) {
  if (identical(e$stage, "gone")) return(t("The AI was being asked when the process ended: no reply was kept. It may have been billed. Ask again."))
  if (identical(e$stage, "other")) return(paste(t("The question could not be sent:"), .error_view(e$message, t)))
  if (identical(e$stage, "subject")) return(.error_view(e$message, t))
  # (the study's connection gone since: where it stopped, and no more)
  if (is.null(conn)) {
    st <- if (!is.null(e$status)) paste0(" (HTTP ", e$status, ")") else ""
    return(sprintf(t("Stopped at: %s%s."), .ai_settings_stage(e$stage %||% "http", t), st))
  }
  where <- tryCatch(tfl_ai_api_key_where(conn$name), error = function(e) "none")
  .ai_settings_test_words(list(ok = FALSE, stage = e$stage, status = e$status, at = e$at), conn, where, t, msg = e$message)
}

# A reply on the screen: the app's own words in it, where the AI gave none or
# was cut, in the app's language (the talk's file keeps the English)
.ai_ask_reply_words <- function(reply, t) {
  cut <- "(The reply reached the length limit and is cut.)"
  if (endsWith(reply, cut)) return(paste0(substr(reply, 1L, nchar(reply) - nchar(cut)), t(cut)))
  if (reply %in% c("(The AI refused to reply.)", "(The AI gave no text.)")) t(reply) else reply
}

# What a press sends, estimated: tokens only (6-6-5-1: no cost before a send)
.ai_ask_estimate_words <- function(tokens, t) {
  sprintf(t("Sends about %s tokens. Asked again within a few minutes it is cheaper."),
          format(signif(tokens, 2), big.mark = ",", scientific = FALSE))
}

# What a turn took, under its reply
.ai_ask_cost_words <- function(x, t) {
  if (is.null(x$cost_usd)) return(t("Cost: unknown (no price for the model)"))
  sprintf(t("Cost: %s"), .ai_cost_text(x$cost_usd))
}

ai_ask_server <- function(id, path, request, question, on_answer, on_change = function() NULL, t = identity,
                          session = shiny::getDefaultReactiveDomain()) {
  key <- paste0(request, ":", question)
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    st <- shiny::reactiveVal(NULL)
    est <- shiny::reactiveVal(NULL)
    unread <- shiny::reactiveVal(character())
    summary <- shiny::reactiveVal(NULL)
    on <- shiny::reactiveVal(FALSE)
    obs <- list()
    dir <- function() shiny::isolate(if (is.function(path)) path() else path)
    # (a question that is gone: as if nobody had asked)
    look <- function() {
      tryCatch(.ai_api_ask_state(dir(), .ai_api_ask_question(dir(), key)), error = function(e) {
        list(turns = list(), asking = NULL, error = list(stage = "other", message = conditionMessage(e)))
      })
    }
    fresh <- function() {
      summary(.ai_summary_ready(dir()))
      unread(tryCatch(.ai_subject_ids(dir())$unread, error = function(e) character()))
      est(tryCatch(tfl_ai_api_ask(dir(), key, dry_run = TRUE)$tokens, error = function(e) conditionMessage(e)))
    }
    obs$open <- shiny::observeEvent(input$open, {
      st(look())
      # (a question of one's own that was not answered: in the field again)
      e <- st()$error
      if (length(e$text) && !identical(e$text, .ai_api_ask_explain) && !nzchar(trimws(input$text %||% ""))) {
        shiny::updateTextAreaInput(session, "text", value = e$text)
      }
      if (is.null(est())) fresh()
      on(TRUE)
    })
    # while the AI is asked: looked at each second
    obs$wait <- shiny::observe({
      if (!on() || is.null(st()$asking)) return()
      shiny::invalidateLater(.ai_ask_poll_ms, session)
      new <- look()
      if (!is.null(new$asking)) return()
      shiny::isolate({
        n <- length(new$turns)
        if (is.null(new$error) && n && identical(new$turns[[n]]$text, .ai_ask_typed())) {
          shiny::updateTextAreaInput(session, "text", value = "")
        }
        st(new)
        fresh()
        on_change()
      })
    })
    .ai_ask_typed <- function() trimws(input$text %||% "")
    ask <- function(text) {
      tryCatch({
        .ai_api_ask_start(dir(), key, text, unread_ok = unread())
        st(look())
      }, error = function(e) {
        x <- st() %||% look()
        x$error <- list(at = format(Sys.time(), "%Y-%m-%d %H:%M"), stage = e$stage %||% "other",
                        message = conditionMessage(e))
        st(x)
      })
    }
    # (ignoreInit: a row made again under the same id has the old presses;
    # they send nothing)
    obs$explain <- shiny::observeEvent(input$explain, ask(NULL), ignoreInit = TRUE)
    obs$send <- shiny::observeEvent(input$send, {
      if (nzchar(trimws(input$text %||% ""))) ask(input$text)
    }, ignoreInit = TRUE)
    obs$use <- shiny::observeEvent(input$use, {
      a <- st()$turns[[as.integer(input$use)]]$answer
      if (length(a)) on_answer(as.character(a))
    }, ignoreInit = TRUE)

    output$talk <- shiny::renderUI({
      turns <- st()$turns
      lapply(seq_along(turns), function(i) {
        x <- turns[[i]]
        shiny::div(
          class = "mb-2",
          shiny::div(class = "small text-muted", if (identical(x$text, .ai_api_ask_explain)) t("Explain in more detail") else x$text),
          shiny::div(class = "ai-ask-reply", style = "white-space: pre-wrap;", .ai_ask_reply_words(x$reply, t)),
          if (length(x$answer)) shiny::div(
            class = "mt-1", shiny::tags$b(t("Suggested answer:")), " ", x$answer, " ",
            shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-primary",
                               onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})", ns("use"), i),
                               t("Put this answer into the answer field"))),
          shiny::div(class = "small text-muted", .ai_ask_cost_words(x, t)))
      })
    })
    output$state <- shiny::renderUI({
      x <- st()
      if (!is.null(x$asking)) {
        return(shiny::div(class = "small mb-2", role = "status",
                          shiny::span(class = "spinner-border spinner-border-sm me-1"),
                          t("Asking the AI... You can go on elsewhere; the reply stays here.")))
      }
      if (is.null(x$error)) return(NULL)
      conn <- tryCatch(tfl_ai_api_study_connection(dir()), error = function(e) NULL)
      shiny::div(class = "small text-danger mb-2", role = "alert", .ai_ask_error_words(x$error, conn, t))
    })
    output$go <- shiny::renderUI({
      # (nothing can be sent: why, and nothing to press)
      if (!is.null(summary()$error)) return(.ai_summary_said(summary(), t))
      shiny::tagList(.ai_summary_said(summary(), t), .ai_unread_said(unread(), t), shiny::div(
        class = "d-flex flex-wrap gap-2 align-items-center",
        .btn(ns("explain"), t("Explain in more detail"), class = "btn-sm btn-outline-primary",
             disabled = !is.null(st()$asking)),
        shiny::span(class = "small text-muted",
                    if (is.numeric(est())) .ai_ask_estimate_words(est(), t) else if (!is.null(est())) .error_view(est(), t))))
    })
    output$own <- shiny::renderUI({
      if (!is.null(summary()$error)) return(NULL)
      .btn(ns("send"), t("Ask your own question"), class = "btn-sm btn-outline-primary", disabled = !is.null(st()$asking))
    })
    list(stop = function() {
      for (o in obs) o$destroy()
      invisible()
    })
  }, session = session)
}
