# ============================================================================
#  The AI tab's new screens (prototype, AI screens draft 2026-12-01):
#  0 AI settings, 2 Ask the AI (the API's and the agent's in one panel),
#  3's lower tabs (fix texts, assumptions, questions with a chat), 4's
#  preview.  A part that does not apply to the connection's kind is hidden
#  (`ai-only-api` / `ai-only-agent`); options(tflplanner.ai_proto_grey =
#  TRUE) greys it instead, to compare the two.  Grey-out otherwise only for
#  a button that waits on a condition.  The API's sending: R/ai_http.R and
#  R/ai_api_run.R (Anthropic API, Amazon Bedrock); in mock mode
#  (.ai_mock_on()) the mock's (R/ai_connect.R), and nothing is sent.
# ============================================================================

.ai_proto_grey <- function() isTRUE(getOption("tflplanner.ai_proto_grey", FALSE))

# A part shown only for one group (static): hidden or greyed by the page
.ai_only <- function(group, ...) shiny::div(class = paste0("ai-only-", group), ...)

# A part rendered by the server: NULL when it does not apply (hidden), or
# greyed in the grey variant
.ai_part <- function(applies, tag) {
  if (isTRUE(applies)) return(tag)
  if (.ai_proto_grey()) shiny::div(class = "ai-grey", tag) else NULL
}

.ai_connect_css <- "
.ai-grey { opacity: .4; pointer-events: none; filter: grayscale(1); }
.ai-conn-list td, .ai-conn-list th { padding: .2rem .5rem; }
.ai-conn-row { cursor: pointer; }
.ai-conn-row.table-active td { font-weight: 600; }
.ai-conn-group td { color: var(--bs-secondary-color); font-size: .8rem; padding-top: .5rem !important; }
.ai-send-table td, .ai-send-table th { padding: .2rem .5rem; white-space: nowrap; }
.ai-log { font-family: var(--bs-font-monospace); font-size: .75rem; white-space: pre; max-height: 12rem;
  overflow: auto; background: var(--bs-tertiary-bg); padding: .4rem .6rem; }
.ai-chat { border: 1px solid var(--bs-border-color); border-radius: .4rem; padding: .5rem; max-width: 46rem; }
.ai-chat .ai-msg-user { background: var(--bs-primary-bg-subtle); padding: .3rem .5rem; border-radius: .3rem; margin: .25rem 0 .25rem 4rem; }
.ai-chat .ai-msg-ai { background: var(--bs-tertiary-bg); padding: .3rem .5rem; border-radius: .3rem; margin: .25rem 4rem .25rem 0; }
.ai-preview { font-family: var(--bs-font-monospace); font-size: .68rem; white-space: pre; overflow: auto;
  border: 1px solid var(--bs-border-color); padding: .5rem; min-height: 14rem; }
.ai-mock-badge { font-size: .7rem; }
.ai-run-progress { height: .5rem; }
.ai-q-answer input[type=text] { width: 6rem !important; }
.ai-list-compact table.dataTable { font-size: .8rem; }
.ai-list-compact table.dataTable td { white-space: nowrap; padding: .2rem .4rem !important; }
.ai-list-compact table.dataTable th { white-space: normal; vertical-align: bottom; padding: .2rem .4rem !important; }
.ai-list-compact .ai-cut { display: inline-block; max-width: 10rem; overflow: hidden; text-overflow: ellipsis; vertical-align: bottom; }
.ai-dec-table td { padding: .15rem .5rem; }
.ai-q-answer .form-group, .ai-q-answer .checkbox { margin-bottom: 0; white-space: nowrap; width: auto !important; }
"

.ai_connect_js <- "
(function() {
  var last = null;
  function apply() {
    if (!last) return;
    document.querySelectorAll('.ai-only-api, .ai-only-agent').forEach(function(el) {
      var off = !el.classList.contains('ai-only-' + last.group);
      el.classList.toggle('d-none', off && !last.grey);
      el.classList.toggle('ai-grey', off && !!last.grey);
    });
  }
  $(document).on('shiny:connected', function() {
    Shiny.addCustomMessageHandler('ai-group', function(x) { last = x; apply(); });
  });
  $(document).on('shiny:value', function() { setTimeout(apply, 0); });
  $(document).on('click', '.ai-conn-row', function() {
    Shiny.setInputValue(this.dataset.ns + 'conn_pick', this.dataset.name, {priority: 'event'});
  });
  $(document).on('change', '.ai-send-ck', function() {
    Shiny.setInputValue(this.dataset.ns + 'send_ck', {id: this.dataset.id, on: this.checked, n: Date.now()},
                        {priority: 'event'});
  });
  $(document).on('click', '.ai-ask', function() {
    Shiny.setInputValue(this.dataset.ns + 'ask_q', {q: +this.dataset.q, n: Date.now()}, {priority: 'event'});
  });
})();
"

# -- the panels ------------------------------------------------------------

# 0 AI settings: the study's choice (ai: connection) over the person's connections
ai_setup_panel <- function(ns, t, run_block, review_block) {
  bslib::nav_panel(
    paste0("0 ", t("AI settings")), value = "setup",
    bslib::card(
      class = "mb-3",
      bslib::card_header(with_tip(t("The AI this study uses"),
                                  t("Kept with the study: the connection's name only (prototype: in ai/connection.yml; study.yml's ai: connection once tflspec takes the key). Its settings are the person's (below); a study handed on is given a connection of the same name, or one is chosen again here."))),
      shiny::div(
        class = "d-flex flex-wrap gap-3 align-items-end",
        shiny::selectInput(ns("conn_study"), paste0(t("Connection"), " (ai: connection)"),
                           choices = character(), width = "18rem", selectize = FALSE),
        shiny::uiOutput(ns("conn_study_kind"), class = "mb-3")),
      # (the study's, for both kinds: the review depth and the times sent again)
      shiny::div(
        class = "d-flex flex-wrap gap-4 align-items-start",
        review_block,
        shiny::div(
          shiny::numericInput(ns("study_max_rounds"),
                              with_tip(paste0(t("Times sent again, at most"), " (max_rounds)"),
                                       t("How many times a request whose check does not pass is sent again with its fix text (an agent: is asked again). Kept with the study.")),
                              2L, min = 0L, max = 5L, width = "12rem")),
        .ai_only("agent", run_block)),
      .ai_only("api", shiny::div(
        class = "small text-muted",
        t("With an API, tflplanner itself runs the review before sending again: 1 runs the report's program, 2 checks the facts, 3 builds the output and sends its problems back. A deeper review takes more tokens.")))),
    bslib::card(
      bslib::card_header(with_tip(t("Connections (per person; no key or token is written)"),
                                  t("Kept in R's user settings folder (tflplanner/ai-connections.yml). A key or token is kept in the computer's key store, or read from an environment variable: never in a file or on the screen."))),
      bslib::layout_columns(
        col_widths = bslib::breakpoints(sm = 12, lg = c(5, 7)),
        shiny::div(
          shiny::div(class = "d-flex gap-2 mb-2",
                     .btn(ns("conn_new"), t("New")), .btn(ns("conn_dup"), t("Duplicate")),
                     .btn(ns("conn_del"), t("Delete"))),
          shiny::uiOutput(ns("conn_list"))),
        shiny::div(
          shiny::uiOutput(ns("conn_form")),
          shiny::uiOutput(ns("conn_result"))))))
}

# 2 Ask the AI: one panel, its parts by the connection's kind
ai_send_panel <- function(ns, t) {
  bslib::nav_panel(
    paste0("2 ", t("Ask the AI")), value = "requests",
    shiny::uiOutput(ns("send_conn")),
    .ai_only("agent", shiny::uiOutput(ns("agent_card"))),
    .ai_only("api", shiny::uiOutput(ns("run_head"))),
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-center mb-2",
      shiny::h6(class = "mb-0 me-auto", with_tip(
        paste0(t("Requests"), " (ai/requests)"),
        t("The requests step 1 wrote. An agent reads them itself, in their order; with an API, the ones ticked are sent, checked, and sent again with the check's fix text (at most max_rounds times)."))),
      shiny::uiOutput(ns("send_pick"), inline = TRUE),
      .btn(ns("open_requests"), t("Open the folder")),
      .btn(ns("reread"), t("Read again"))),
    shiny::uiOutput(ns("req_table")),
    .ai_only("api", shiny::uiOutput(ns("send_bar"))),
    .ai_only("api", shiny::uiOutput(ns("run_log"))),
    .ai_only("api", shiny::uiOutput(ns("run_done"))),
    shiny::div(class = "d-flex justify-content-end mt-2",
               .btn(ns("to_check"), paste0(t("Next"), ": 3 ", t("Check and questions")),
                    class = "btn-sm btn-outline-primary")))
}

# 3's lower tabs: the fix texts, the assumptions, the questions
ai_check_lower <- function(ns, t) {
  bslib::navset_underline(
    id = ns("check_tab"), selected = "fix",
    bslib::nav_panel(paste0(t("Fix texts"), " (tfl_check_fix_text)"), value = "fix",
                     shiny::uiOutput(ns("fix_tab"))),
    bslib::nav_panel(paste0(t("Assumptions and to confirm"), " (tfl_ai_assumptions, tfl_ai_confirm)"),
                     value = "notes", shiny::uiOutput(ns("notes_tab"))),
    bslib::nav_panel(shiny::uiOutput(ns("q_tab_title"), inline = TRUE), value = "questions",
                     shiny::uiOutput(ns("q_tab")),
                     shiny::uiOutput(ns("chat_box"))))
}

# 4's right side: the report chosen, seen
ai_preview_card <- function(ns, t) {
  bslib::card(
    bslib::card_header(class = "d-flex flex-wrap gap-2 align-items-center",
                       shiny::span(class = "me-auto", t("The report chosen")),
                       shiny::selectInput(ns("pv_id"), NULL, choices = character(), width = "12rem",
                                          selectize = FALSE)),
    bslib::navset_underline(
      id = ns("pv_tab"),
      bslib::nav_panel(t("Preview"), value = "preview", shiny::uiOutput(ns("pv_preview"))),
      bslib::nav_panel("SPEC (YAML)", value = "spec", shiny::uiOutput(ns("pv_spec"))),
      bslib::nav_panel(paste0(t("Differences from the study"), " (tfl_ai_adopted_diff)"), value = "diff",
                       shiny::uiOutput(ns("pv_diff")))),
    shiny::div(class = "d-flex gap-2 align-items-center mt-2",
               .btn(ns("pv_make"), paste0(t("Make the preview"), " (tfl_ai_run)")),
               shiny::span(class = "small text-muted", t("Only the reports with no RTF yet."))))
}

# -- the server --------------------------------------------------------------
# Called inside ai_server(): `path()` the study's folder, `requests()` its
# requests, `collected` the check's result (set from the API's run),
# `act(what, id, labels)` the Copy / View buttons, `ver` the requests' version.
# Gives list(group, conn, line).
ai_connect_server <- function(input, output, session, path, requests, collected, act, notify, t, lang,
                              drafts_mem = NULL) {
  ns <- session$ns
  stores <- .ai_stores()
  conns_ver <- shiny::reactiveVal(0L)
  conns <- shiny::reactive({
    conns_ver()
    .ai_conns(stores)
  })
  study_ver <- shiny::reactiveVal(0L)
  chosen <- shiny::reactive({
    study_ver()
    .ai_study_conn(path(), stores)
  })
  conn <- shiny::reactive(.ai_conn_get(chosen(), conns()))
  group <- shiny::reactive(if (is.null(conn())) "agent" else .ai_kind_group(conn()$kind))
  kind_label <- function(kind) {
    k <- .ai_conn_kinds()
    t(k$label[match(kind, k$id)])
  }
  group_label <- function(g) if (identical(g, "api")) "API" else t("agent")

  shiny::observe({
    session$sendCustomMessage("ai-group", list(group = group(), grey = .ai_proto_grey()))
  })
  # -- 0: the study's choice ------------------------------------------------
  conn_choices <- function(cs) {
    nm <- vapply(cs, function(c) c$name, "")
    g <- vapply(cs, function(c) .ai_kind_group(c$kind), "")
    out <- list()
    out[[t("(none)")]] <- ""
    if (any(g == "api")) out[["API"]] <- stats::setNames(nm[g == "api"], nm[g == "api"])
    if (any(g == "agent")) out[[t("Agents")]] <- stats::setNames(nm[g == "agent"], nm[g == "agent"])
    out
  }
  shiny::observe({
    shiny::updateSelectInput(session, "conn_study", choices = conn_choices(conns()), selected = chosen())
  })
  shiny::observeEvent(input$conn_study, ignoreInit = TRUE, {
    p <- path()
    v <- input$conn_study %||% ""
    if (is.null(p) || identical(v, chosen())) return()
    tryCatch({
      stores$study$set(p, "connection", if (nzchar(v)) v else NULL)
      notify(t("The AI this study uses saved (ai: connection)."))
    }, error = function(e) notify(conditionMessage(e), "error"))
    study_ver(study_ver() + 1L)
  })
  output$conn_study_kind <- shiny::renderUI({
    c <- conn()
    if (is.null(path())) return(shiny::span(class = "small text-danger", t("Open a study.")))
    if (is.null(c)) return(shiny::span(class = "small text-muted", t("No AI chosen: choose a connection, or make one below.")))
    shiny::span(class = "small", sprintf("%s: %s (%s)", t("Kind"), kind_label(c$kind), group_label(group())))
  })

  # -- 0: the person's connections -----------------------------------------
  picked <- shiny::reactiveVal(NULL)
  form_ver <- shiny::reactiveVal(0L)
  draft <- shiny::reactiveVal(NULL)
  result <- shiny::reactiveVal(NULL)
  shiny::observe({
    cs <- conns()
    p <- shiny::isolate(picked())
    if (is.null(p) || is.null(.ai_conn_get(p, cs))) {
      first <- if (nzchar(shiny::isolate(chosen()))) shiny::isolate(chosen()) else if (length(cs)) cs[[1L]]$name
      picked(first)
    }
  })
  shiny::observeEvent(picked(), {
    draft(.ai_conn_get(picked(), conns()))
    result(NULL)
    form_ver(form_ver() + 1L)
  }, ignoreNULL = FALSE)
  shiny::observeEvent(input$conn_pick, picked(input$conn_pick))
  output$conn_list <- shiny::renderUI({
    cs <- conns()
    p <- picked()
    if (!length(cs)) return(shiny::p(class = "small text-muted", t("No connection yet: New.")))
    row <- function(c) {
      lt <- c$last_test
      res <- if (is.list(lt) && isTRUE(lt$ok)) paste("\u2713", substr(lt$when %||% "", 1L, 5L)) else
        if (is.list(lt)) "\u00d7" else if (.ai_kind_group(c$kind) == "api") t("not tried") else "-"
      shiny::tags$tr(class = paste("ai-conn-row", if (identical(c$name, p)) "table-active"),
                     `data-ns` = ns(""), `data-name` = c$name,
                     shiny::tags$td(c$name), shiny::tags$td(kind_label(c$kind)),
                     shiny::tags$td(class = "text-muted", c$model %||% ""),
                     shiny::tags$td(res))
    }
    g <- vapply(cs, function(c) .ai_kind_group(c$kind), "")
    grp <- function(label, which) if (any(which)) shiny::tagList(
      shiny::tags$tr(class = "ai-conn-group", shiny::tags$td(colspan = 4, label)), lapply(cs[which], row))
    shiny::tags$table(
      class = "table table-sm table-hover small ai-conn-list",
      shiny::tags$thead(shiny::tags$tr(lapply(c(paste0(t("Name"), " (name)"), paste0(t("Kind"), " (kind)"),
                                                paste0(t("Model"), " (model)"), t("Last try")), shiny::tags$th))),
      shiny::tags$tbody(grp("API", g == "api"), grp(t("Agents"), g == "agent")))
  })
  new_name <- function(base) {
    nm <- vapply(conns(), function(c) c$name, "")
    if (!base %in% nm) return(base)
    k <- 2L
    while (paste(base, k) %in% nm) k <- k + 1L
    paste(base, k)
  }
  put <- function(cs) {
    tryCatch({
      .ai_conns_write(cs, stores)
      conns_ver(conns_ver() + 1L)
      TRUE
    }, error = function(e) {
      notify(conditionMessage(e), "error")
      FALSE
    })
  }
  shiny::observeEvent(input$conn_new, {
    c <- .ai_conn_new(new_name(t("New connection")), "anthropic")
    if (put(c(conns(), list(c)))) picked(c$name)
  })
  shiny::observeEvent(input$conn_dup, {
    c <- .ai_conn_get(picked(), conns())
    if (is.null(c)) return()
    c$name <- new_name(c$name)
    c$last_test <- NULL
    if (put(c(conns(), list(c)))) picked(c$name)
  })
  shiny::observeEvent(input$conn_del, {
    p <- picked()
    if (is.null(p)) return()
    if (put(Filter(function(c) !identical(c$name, p), conns()))) {
      picked(NULL)
      notify(sprintf(t("Connection removed: %s"), p))
    }
  })
  # the form's values into the draft (kept when the kind changes)
  from_form <- function() {
    d <- draft() %||% list()
    v <- function(id) input[[id]]
    d$name <- trimws(v("c_name") %||% d$name %||% "")
    # (only the fields the kind shows: an input of an earlier form stays in `input`)
    if (!identical(.ai_kind_group(d$kind), "api")) {
      x <- v("c_instructions")
      if (!is.null(x)) d$instructions <- trimws(x)
      return(d)
    }
    auth <- v("c_auth") %||% d$auth
    used <- c(.ai_kind_fields(d$kind), "auth", "model", "effort", "cache_ttl",
              if (identical(auth, "api_key")) "key_env", if (identical(auth, "aws")) "aws_profile")
    for (k in used) {
      x <- v(paste0("c_", k))
      if (!is.null(x)) d[[k]] <- trimws(x)
    }
    if (identical(d$kind, "anthropic")) {
      d$prices <- list()
      v <- function(id) if (id %in% c("c_price_in", "c_price_out", "c_price_cr")) NULL else input[[id]]
    }
    for (k in c("max_tokens")) {
      x <- v(paste0("c_", k))
      if (!is.null(x) && !is.na(x)) d[[k]] <- as.integer(x)
    }
    pr <- lapply(c(input = "c_price_in", output = "c_price_out", cache_read = "c_price_cr"), v)
    if (!all(vapply(pr, is.null, TRUE))) {
      pr <- lapply(pr, function(x) if (is.null(x) || is.na(x)) NULL else as.numeric(x))
      d$prices <- Filter(Negate(is.null), pr)
    }
    d
  }
  shiny::observeEvent(input$c_kind, ignoreInit = TRUE, {
    d <- draft()
    if (is.null(d) || identical(input$c_kind, d$kind)) return()
    keep <- from_form()
    n <- .ai_conn_new(keep$name, input$c_kind)
    if (identical(.ai_kind_group(input$c_kind), .ai_kind_group(d$kind))) {
      for (k in c("effort", "cache_ttl", "max_tokens")) if (!is.null(keep[[k]])) n[[k]] <- keep[[k]]
    }
    draft(n)
    result(NULL)
    form_ver(form_ver() + 1L)
  })
  kind_choices <- function() {
    k <- .ai_conn_kinds()
    lab <- function(i) paste0(t(k$label[i]), if (k$tested[i]) paste0("  \u2014 ", t("supported")) else
      paste0("  \u2014 ", t("not tested")))
    api <- which(k$group == "api")
    ag <- which(k$group == "agent")
    out <- list()
    out[["API"]] <- stats::setNames(k$id[api], vapply(api, lab, ""))
    out[[t("Agents")]] <- stats::setNames(k$id[ag], vapply(ag, lab, ""))
    out
  }
  auth_label <- c(api_key = "API key (read from an environment variable or the key store)",
                  bedrock_key = "Bedrock API key (Bearer; an environment variable or the key store)",
                  aws = "AWS credentials (profile, SSO, IAM role)", gcp_adc = "Google ADC (application default credentials)",
                  entra = "Microsoft Entra ID", none = "None")
  output$conn_form <- shiny::renderUI({
    form_ver()
    d <- shiny::isolate(draft())
    if (is.null(d)) return(shiny::p(class = "small text-muted", t("Choose a connection on the left, or make one: New.")))
    kind <- d$kind
    api <- identical(.ai_kind_group(kind), "api")
    grey <- .ai_proto_grey()
    fl <- .ai_kind_fields(kind)
    fld <- function(on, tag) .ai_part(on, tag)
    inline <- function(...) shiny::div(class = "d-flex flex-wrap gap-2 align-items-end", ...)
    tested <- .ai_conn_kinds()$tested[match(kind, .ai_conn_kinds()$id)]
    auths <- .ai_kind_auths(kind)
    if (grey && !api) auths <- "api_key"
    shiny::div(
      class = "ai-form",
      inline(shiny::textInput(ns("c_name"), paste0(t("Name"), " (name)"), d$name, width = "16rem"),
             shiny::selectInput(ns("c_kind"), paste0(t("Kind"), " (kind)"), kind_choices(), kind,
                                width = "22rem", selectize = FALSE),
             shiny::span(class = paste("badge mb-3", if (isTRUE(tested)) "text-bg-success" else "text-bg-secondary"),
                         if (isTRUE(tested)) t("supported") else t("not tested"))),
      # the API's fields
      fld(api, shiny::tagList(
        inline(
          fld("region" %in% fl, shiny::textInput(ns("c_region"), paste0(t("Region"), " (region)"),
                                                 d$region %||% "", width = "12rem",
                                                 placeholder = if (identical(kind, "vertex")) "global" else "ap-northeast-1")),
          fld("project" %in% fl, shiny::textInput(ns("c_project"), paste0(t("Project"), " (project)"),
                                                  d$project %||% "", width = "12rem")),
          fld("endpoint" %in% fl, shiny::textInput(
            ns("c_endpoint"), paste0(t("Base URL"), " (endpoint)"), d$endpoint %||% "", width = "20rem",
            placeholder = if (kind %in% c("other_api", "foundry")) t("required") else t("blank = the default")))),
        inline(
          shiny::selectInput(ns("c_auth"), paste0(t("Authentication"), " (auth)"),
                             stats::setNames(auths, vapply(auths, function(a) {
                               t(auth_label[[if (identical(kind, "bedrock") && a == "api_key") "bedrock_key" else a]])
                             }, "")),
                             d$auth %||% auths[1L], width = "22rem", selectize = FALSE),
          fld(identical(d$auth, "api_key") || grey, shiny::div(
            shiny::textInput(ns("c_key_env"), paste0(t("Environment variable's name"), " (key_env)"),
                             d$key_env %||% "", width = "16rem"))),
          fld(identical(d$auth, "aws") || grey, shiny::textInput(
            ns("c_aws_profile"), paste0(t("AWS profile"), " (aws_profile)"), d$aws_profile %||% "",
            width = "12rem", placeholder = t("blank = AWS's order")))),
        # the key: typed here into the OS key store (keyring), never into a
        # file or onto the screen; the status line says only where it is
        fld(identical(d$auth, "api_key"), shiny::div(
          class = "ai-key mb-2",
          if (isTRUE(stores$secret$can_set)) inline(
            shiny::passwordInput(ns("c_key"), t("API key (keyring)"), "", width = "22rem"),
            shiny::div(class = "d-flex gap-2 mb-3",
                       .btn(ns("key_save"), t("Save"), class = "btn-sm btn-outline-primary"),
                       .btn(ns("key_delete"), t("Delete"), class = "btn-sm btn-outline-secondary")))
          else shiny::div(class = "small text-muted mb-1",
                          t("The keyring package is not installed: the key must be in the environment variable (key_env), set outside the app.")),
          shiny::uiOutput(ns("key_status")))),
        if (identical(d$auth, "aws")) shiny::div(class = "small text-muted mb-2",
                                                 t("AWS's order: environment variables, the profile (keys or credential_process), the container's or the instance's role. For SSO, give the profile a credential_process (see the handover note).")),
        inline(
          shiny::selectizeInput(ns("c_model"), paste0(t("Model"), " (model)"),
                                choices = unique(c(d$model %||% "", .ai_kind_models(kind))),
                                selected = d$model %||% "", width = "20rem",
                                options = list(create = TRUE)),
          shiny::selectInput(ns("c_effort"), paste0(t("Effort"), " (effort)"),
                             c("low", "medium", "high", "xhigh", "max"), d$effort %||% "medium",
                             width = "8rem", selectize = FALSE),
          shiny::radioButtons(ns("c_cache_ttl"), paste0(t("Cache time"), " (cache_ttl)"), inline = TRUE,
                              choiceNames = list(t("5 minutes"), t("1 hour")), choiceValues = c("5m", "1h"),
                              selected = d$cache_ttl %||% "5m")),
        inline(
          shiny::numericInput(ns("c_max_tokens"), paste0(t("Output, at most"), " (max_tokens)"),
                              d$max_tokens %||% 32000L, min = 1000L, step = 1000L, width = "10rem")),
        if (identical(kind, "anthropic")) {
          pr <- .ai_prices_of(d)
          shiny::div(class = "small text-muted mb-2", sprintf(
            "%s (prices): %s $%s / %s $%s / %s $%s %s", t("Prices"), t("input"), pr[["input"]], t("output"),
            pr[["output"]], t("cache read"), pr[["cache_read"]], t("a million tokens (built in)")))
        } else inline(
          shiny::numericInput(ns("c_price_in"), paste0(t("Price: input"), " (prices)"), d$prices$input %||% NA, width = "9rem"),
          shiny::numericInput(ns("c_price_out"), t("output"), d$prices$output %||% NA, width = "7rem"),
          shiny::numericInput(ns("c_price_cr"), t("cache read"), d$prices$cache_read %||% NA, width = "7rem"),
          shiny::span(class = "small text-muted mb-3", t("USD a million tokens"))),
        shiny::div(class = "small text-muted mb-2",
                   t("How it sends: the files' contents in the request's text (no Files API, no batches).")))),
      # the agent's
      fld(!api, shiny::tagList(
        shiny::textInput(ns("c_instructions"), paste0(t("Instructions file"), " (instructions)"),
                         d$instructions %||% .ai_kind_instructions(kind), width = "24rem"),
        shiny::div(class = "small text-muted mb-2",
                   t("It says only \"read ai/AGENTS.md\": the kit itself is ai/AGENTS.md.")),
        shiny::div(class = "small mb-2", shiny::tags$b(t("How to open it")), ": ",
                   switch(kind,
                          vscode_copilot = t("Open the study's folder in VS Code, and switch Copilot's chat to agent mode."),
                          copilot_app = t("Open the study's folder in the GitHub Copilot app."),
                          claude_app = t("Open the study's folder in the Claude app (Claude Code)."),
                          codex = t("Open the study's folder in Codex."),
                          t("Open the study's folder in the agent."))))),
      shiny::div(class = "d-flex flex-wrap gap-2 mt-2",
                 fld(api, .btn(ns("conn_test"), t("Try the connection"), class = "btn-sm btn-outline-primary")),
                 fld(!api, .btn(ns("conn_check"), t("Check the instructions file"), class = "btn-sm btn-outline-primary")),
                 .btn(ns("conn_save"), t("Save"), class = "btn-sm btn-primary"),
                 .btn(ns("conn_cancel"), t("Cancel"))))
  })
  shiny::observeEvent(input$c_auth, ignoreInit = TRUE, {
    d <- draft()
    if (is.null(d) || identical(input$c_auth, d$auth)) return()
    d <- from_form()
    if (identical(d$auth, "api_key") && !nzchar(d$key_env %||% "")) d$key_env <- .ai_key_ref(d)
    draft(d)
    form_ver(form_ver() + 1L)
  })
  # -- the key (screen 0): kept by the secret store alone ---------------
  key_ver <- shiny::reactiveVal(0L)
  key_ref <- function() {
    d <- draft() %||% list()
    .ai_key_ref(list(kind = d$kind, key_env = input$c_key_env %||% d$key_env))
  }
  output$key_status <- shiny::renderUI({
    key_ver()
    form_ver()
    input$c_key_env
    w <- tryCatch(stores$secret$where(shiny::isolate(key_ref())), error = function(e) "none")
    txt <- switch(w, keyring = t("Key: in the OS key store"), env = t("Key: in the environment variable"),
                  t("Key: none"))
    shiny::div(class = paste("small", if (identical(w, "none")) "text-danger" else "text-success"),
               paste(if (identical(w, "none")) "\u00d7" else "\u2713", txt))
  })
  shiny::observeEvent(input$key_save, {
    v <- trimws(input$c_key %||% "")
    shiny::updateTextInput(session, "c_key", value = "")
    if (!nzchar(v)) {
      notify(t("Type the key first."), "warning")
      return()
    }
    ref <- key_ref()
    ok <- tryCatch({
      stores$secret$set(ref, v)
      TRUE
    }, error = function(e) {
      notify(gsub(v, "***", conditionMessage(e), fixed = TRUE), "error")
      FALSE
    })
    rm(v)
    if (ok) notify(sprintf(t("Key saved in the OS key store: %s"), ref))
    key_ver(key_ver() + 1L)
  })
  shiny::observeEvent(input$key_delete, {
    ref <- key_ref()
    ok <- tryCatch({
      stores$secret$delete(ref)
      TRUE
    }, error = function(e) {
      notify(conditionMessage(e), "error")
      FALSE
    })
    if (ok) notify(sprintf(t("Key removed from the OS key store: %s"), ref))
    key_ver(key_ver() + 1L)
  })
  shiny::observeEvent(input$conn_cancel, {
    draft(.ai_conn_get(picked(), conns()))
    result(NULL)
    form_ver(form_ver() + 1L)
  })
  save_draft <- function(d) {
    old <- picked()
    if (!nzchar(d$name %||% "")) {
      notify(t("A connection needs a name."), "warning")
      return(FALSE)
    }
    cs <- conns()
    nm <- vapply(cs, function(c) c$name, "")
    if (d$name != old && d$name %in% nm) {
      notify(t("A connection of that name is already there."), "warning")
      return(FALSE)
    }
    i <- match(old, nm)
    if (is.na(i)) cs <- c(cs, list(d)) else cs[[i]] <- d
    if (!put(cs)) return(FALSE)
    if (!identical(d$name, old) && identical(chosen(), old) && !is.null(path())) {
      stores$study$set(path(), "connection", d$name)
      study_ver(study_ver() + 1L)
    }
    picked(d$name)
    draft(d)
    TRUE
  }
  shiny::observeEvent(input$conn_save, {
    if (save_draft(from_form())) notify(sprintf(t("Connection saved: %s"), input$c_name))
  })
  # Try the connection: one short message, what it took (mock mode: the mock's)
  shiny::observeEvent(input$conn_test, {
    d <- from_form()
    if (!.ai_mock_on()) {
      r <- if (d$kind %in% c("anthropic", "bedrock")) .ai_conn_try(d, secret = stores$secret, t = t) else
        list(ok = FALSE, text = t("Sending is built for Anthropic API and Amazon Bedrock only."))
      d$last_test <- list(ok = isTRUE(r$ok), when = format(Sys.time(), "%m-%d %H:%M"))
      save_draft(d)
      result(list(ok = isTRUE(r$ok), text = r$text))
      return()
    }
    if (identical(d$auth, "api_key") && !isTRUE(stores$secret$has(.ai_key_ref(d)))) {
      result(list(ok = FALSE, text = t("Stopped: no key (none in the OS key store or the environment variable).")))
      return()
    }
    if (identical(d$kind, "other_api") && !nzchar(d$endpoint %||% "")) {
      result(list(ok = FALSE, text = t("Stopped: an endpoint is needed.")))
      return()
    }
    r <- .ai_mock_messages(list(request = "ping", outputs = character(), round = 2L, chars = 300,
                                first = TRUE, system_tokens = 0L))
    d$last_test <- list(ok = TRUE, when = format(Sys.time(), "%m-%d %H:%M"))
    save_draft(d)
    result(list(ok = TRUE, text = sprintf(t("Connected (mock): reply in %.1f s, input %d, output %d, model %s"),
                                          2.1, 120L, 8L, d$model %||% "")))
  })
  shiny::observeEvent(input$conn_check, {
    d <- from_form()
    p <- path()
    if (is.null(p)) {
      result(list(ok = FALSE, text = t("Open a study: the files are looked for in its folder.")))
      return()
    }
    f <- .ai_conn_agent_files(p, d)
    ok <- f$kit && f$pointer
    d$last_test <- list(ok = ok, when = format(Sys.time(), "%m-%d %H:%M"))
    save_draft(d)
    result(list(ok = ok, pointer = !f$pointer && f$kit, text = if (ok) {
      sprintf(t("The AI kit (ai/AGENTS.md) and %s are in the study."), f$file)
    } else if (!f$kit) t("No AI kit (ai/AGENTS.md) in the study: step 1 writes it.") else
      sprintf(t("No %s in the study."), f$file)))
  })
  shiny::observeEvent(input$conn_pointer, {
    d <- from_form()
    .ai_pointer_write(path(), d)
    result(list(ok = TRUE, text = sprintf(t("%s written: it says to read ai/AGENTS.md."), d$instructions)))
  })
  output$conn_result <- shiny::renderUI({
    r <- result()
    if (is.null(r)) return(NULL)
    shiny::div(class = paste("small mt-2", if (r$ok) "text-success" else "text-danger"),
               paste(if (r$ok) "\u2713" else "\u00d7", r$text),
               if (isTRUE(r$pointer)) .btn(ns("conn_pointer"), t("Put the short instructions file"),
                                           class = "btn-sm btn-outline-secondary ms-2"))
  })

  # -- the status line's AI ---------------------------------------------
  line <- function() {
    c <- conn()
    if (is.null(c)) return(shiny::span(class = "text-muted me-3", paste("AI:", t("not chosen"))))
    lt <- c$last_test
    shiny::span(class = "me-3", shiny::tags$b(paste0("AI: ", c$name)), sprintf("(%s)", group_label(group())),
                if (is.list(lt) && isTRUE(lt$ok)) paste("\u2713", lt$when))
  }

  # -- 0: the study's settings for both kinds ------------------------------
  # (max_rounds: kept where the study's choice is, ai/connection.yml; the
  # review depth: study.yml's ai: review, written by step 0's existing part)
  rounds_ver <- shiny::reactiveVal(0L)
  study_rounds <- shiny::reactive({
    rounds_ver()
    v <- tryCatch(stores$study$get(path(), "max_rounds"), error = function(e) NULL)
    v <- suppressWarnings(as.integer(v))
    if (length(v) == 1L && !is.na(v)) v else 2L
  })
  shiny::observe(shiny::updateNumericInput(session, "study_max_rounds", value = study_rounds()))
  shiny::observeEvent(input$study_max_rounds, ignoreInit = TRUE, {
    v <- suppressWarnings(as.integer(input$study_max_rounds))
    p <- path()
    if (is.null(p) || length(v) != 1L || is.na(v) || identical(v, shiny::isolate(study_rounds()))) return()
    stores$study$set(p, "max_rounds", max(0L, min(5L, v)))
    rounds_ver(rounds_ver() + 1L)
  })
  depth <- shiny::reactive({
    input$review_figure
    input$review_table
    input$review_listing
    if (is.null(path())) return(.ai_review_default)
    lv <- tryCatch(.ai_review_read(path()), error = function(e) NULL)
    if (is.null(lv)) .ai_review_default else ifelse(is.na(lv), .ai_review_default[names(lv)], lv)
  })
  depth_text <- function() {
    d <- depth()
    lab <- c(figure = .ai_review_label("Figures", t), table = .ai_review_label("Tables", t),
             listing = .ai_review_label("Listings", t))
    paste(paste(lab[names(d)], d), collapse = " \u00b7 ")
  }
  with_study <- function(c) {
    if (is.null(c)) return(c)
    c$max_rounds <- study_rounds()
    c
  }

  # -- 2: ask the AI -------------------------------------------------------
  output$send_conn <- shiny::renderUI({
    c <- conn()
    shiny::div(
      class = "d-flex flex-wrap gap-3 align-items-center mb-2 small",
      if (is.null(c)) shiny::span(class = "text-danger", t("No AI chosen for the study.")) else shiny::tagList(
        shiny::span(shiny::tags$b(t("Connection")), ": ", c$name, sprintf(" (%s)", kind_label(c$kind))),
        .ai_part(identical(group(), "api"), shiny::span(
          shiny::tags$b(t("Model")), ": ", c$model %||% "", "  ",
          shiny::tags$b(t("Effort")), ": ", c$effort %||% "")),
        shiny::span(shiny::tags$b(t("Review depth")), ": ", depth_text()),
        shiny::span(shiny::tags$b(t("Times sent again, at most")), ": ", study_rounds()),
        .ai_part(identical(group(), "agent"), shiny::span(
          shiny::tags$b(t("Instructions file")), ": ", c$instructions %||% ""))),
      .btn(ns("to_setup"), paste0(t("To"), " 0 ", t("AI settings")), class = "btn-sm btn-outline-secondary ms-auto"),
      .ai_part(identical(group(), "api") && .ai_mock_on(), shiny::span(
        class = "badge text-bg-warning ai-mock-badge", t("Mock mode: nothing is sent"))))
  })
  shiny::observeEvent(input$to_setup, bslib::nav_select("step", "setup", session = session))
  shiny::observeEvent(input$to_check, bslib::nav_select("step", "answers", session = session))

  run <- shiny::reactiveVal(NULL)
  ticked <- shiny::reactiveVal(NULL)
  # at first: the requests not sent yet
  shiny::observeEvent(requests(), {
    r <- requests()
    if (is.null(r)) return(ticked(NULL))
    if (is.null(ticked())) ticked(r$request)
  }, ignoreNULL = FALSE)
  shiny::observeEvent(input$send_ck, {
    x <- input$send_ck
    ticked(if (isTRUE(x$on)) union(ticked(), x$id) else setdiff(ticked(), x$id))
  })
  prev_of <- function(q) {
    st <- run()
    if (is.null(st)) return(NA_character_)
    s <- st$reqs$status[match(q, st$reqs$request)]
    if (is.na(s) || s == "queued") NA_character_ else s
  }
  failed <- function() {
    if (!identical(group(), "api")) {
      # (an agent: the requests a report of which the check did not pass)
      co <- collected()
      if (is.null(co)) return(character())
      bad <- co$reports$output_id[co$reports$status %in% c("warning", "error")]
      r <- requests()
      hit <- vapply(strsplit(r$outputs, ",", fixed = TRUE), function(x) any(trimws(x) %in% bad), TRUE)
      return(r$request[hit])
    }
    st <- run()
    if (is.null(st)) character() else st$reqs$request[st$reqs$status %in% c("warning", "error", "stopped")]
  }
  not_sent <- function() {
    r <- requests()
    if (!identical(group(), "api")) return(r$request[r$drafts == 0L])
    r$request[is.na(vapply(r$request, prev_of, ""))]
  }
  output$send_pick <- shiny::renderUI({
    if (identical(group(), "api") && isTRUE(run()$running)) return(NULL)
    shiny::span(class = "d-inline-flex gap-1 align-items-center me-2 small",
                shiny::span(class = "text-muted", t("Choose")),
                .btn(ns("pick_all"), t("All"), class = "btn-sm btn-outline-secondary py-0"),
                .btn(ns("pick_new"), t("Not sent yet"), class = "btn-sm btn-outline-secondary py-0"),
                .btn(ns("pick_answers"), t("Changed by answers"), class = "btn-sm btn-outline-secondary py-0"),
                .btn(ns("pick_failed"), t("Not passing the check"), class = "btn-sm btn-outline-secondary py-0"))
  })
  shiny::observeEvent(input$pick_all, ticked(requests()$request))
  shiny::observeEvent(input$pick_new, ticked(not_sent()))
  shiny::observeEvent(input$pick_failed, ticked(failed()))
  shiny::observeEvent(input$pick_answers, ticked(.ai_changed_requests(qs())))

  # the shared table: a row a request.  Both kinds: the box, request, reports,
  # characters, drafts, status; the API adds the run's columns, an agent the
  # Copy / View buttons
  output$req_table <- shiny::renderUI({
    r <- requests()
    if (is.null(r) || !nrow(r)) {
      return(shiny::p(class = "small text-muted", if (is.null(path())) t("Open a study.") else t("No requests yet: step 1.")))
    }
    api <- identical(group(), "api")
    grey <- .ai_proto_grey()
    st <- run()
    tk <- ticked() %||% character()
    st_lab <- .ai_status_label(r$request, shiny::isolate(collected())$reports, t)
    running <- api && isTRUE(st$running)
    progress <- api && !is.null(st)
    status_word <- c(queued = "waiting", sending = "sending", checking = "checking", resend = "sending again", retry = "busy: trying again",
                     ok = "OK", warning = "WARNING", error = "ERROR", stopped = "stopped")
    cls <- c(ok = "text-success", warning = "text-warning", error = "text-danger", stopped = "text-muted")
    num <- function(x) format(x, big.mark = ",")
    api_head <- c(t("round"), t("questions"), t("input"), t("cache read"), t("output"), t("cost"), t("time"))
    head <- c("", t("request"), t("reports"), t("characters"), t("drafts"), t("status"),
              if (api || grey) api_head, if (!api || grey) "")
    th <- lapply(seq_along(head), function(k) {
      off <- grey && ((!api && head[k] %in% api_head) || (api && k == length(head)))
      shiny::tags$th(class = if (off) "ai-grey", head[k])
    })
    shiny::tags$table(
      class = "table table-sm small ai-send-table",
      shiny::tags$thead(shiny::tags$tr(th)),
      shiny::tags$tbody(lapply(seq_len(nrow(r)), function(i) {
        q <- r$request[i]
        k <- if (progress) match(q, st$reqs$request) else NA
        s <- if (!is.na(k)) st$reqs$status[k] else NA
        drafts <- if (r$drafts[i] > 0L) sprintf("%d / %d", r$drafts[i], r$n[i]) else "\u2014"
        if (api && !is.na(k) && s %in% c("ok", "warning")) drafts <- sprintf("%d / %d", r$n[i], r$n[i])
        status_td <- if (api) {
          shiny::tags$td(class = if (!is.na(s)) unname(cls[s]) %|NA|% "",
                         if (is.na(s)) "-" else if (s == "resend") sprintf("%s %d", t("sending again"), st$reqs$round[k])
                         else t(status_word[[s]]))
        } else shiny::tags$td(if (is.na(st_lab[i])) "" else st_lab[i])
        api_cells <- if (api) shiny::tagList(
          shiny::tags$td(if (is.na(k) || st$reqs$round[k] == 0L) "-" else st$reqs$round[k]),
          shiny::tags$td(if (is.na(k) || is.na(st$reqs$questions[k])) "-" else st$reqs$questions[k]),
          shiny::tags$td(if (is.na(k) || !st$reqs$input[k]) "" else num(st$reqs$input[k])),
          shiny::tags$td(if (is.na(k) || !st$reqs$cache[k]) "" else num(st$reqs$cache[k])),
          shiny::tags$td(if (is.na(k) || !st$reqs$output[k]) "" else num(st$reqs$output[k])),
          shiny::tags$td(if (is.na(k) || !st$reqs$cost[k]) "" else sprintf("$%.2f", st$reqs$cost[k])),
          shiny::tags$td(if (is.na(k) || !st$reqs$secs[k]) "" else sprintf("%d:%02d", st$reqs$secs[k] %/% 60, round(st$reqs$secs[k] %% 60))))
        else if (grey) lapply(1:7, function(j) shiny::tags$td(class = "ai-grey", "-"))
        agent_cell <- if (!api) shiny::tags$td(shiny::HTML(act("request", q)))
          else if (grey) shiny::tags$td(class = "ai-grey", shiny::HTML(act("request", q)))
        shiny::tags$tr(
          shiny::tags$td(shiny::tags$input(
            type = "checkbox", class = "ai-send-ck", `data-ns` = ns(""), `data-id` = q,
            checked = if (q %in% tk) NA, disabled = if (running) NA)),
          shiny::tags$td(q), shiny::tags$td(r$outputs[i]), shiny::tags$td(num(r$chars[i])),
          shiny::tags$td(drafts), status_td, api_cells, agent_cell)
      })))
  })
  # the estimate and the button (waits until a request is ticked)
  output$send_bar <- shiny::renderUI({
    st <- run()
    if (isTRUE(st$running)) return(NULL)
    r <- requests()
    c <- conn()
    if (is.null(r) || !nrow(r) || is.null(c)) return(NULL)
    tk <- intersect(ticked() %||% character(), r$request)
    e <- .ai_estimate(r$chars[r$request %in% tk], with_study(c), depth = depth())
    shiny::div(
      class = "d-flex flex-wrap gap-3 align-items-center mt-1",
      shiny::span(class = "small", sprintf(t("%d requests chosen, about %s tokens (estimate x 1.5)"),
                                           e$n, format(round(e$tokens, -3), big.mark = ","))),
      shiny::tags$button(id = ns("send"), type = "button", class = "btn btn-sm btn-primary action-button ms-auto",
                         disabled = if (!length(tk)) NA,
                         sprintf("%s (%d)", t("Ask the AI"), length(tk))))
  })
  start_run <- function(reqs, again = character()) {
    c <- conn()
    if (is.null(c)) return()
    if (!.ai_mock_on() && !c$kind %in% c("anthropic", "bedrock")) {
      notify(t("Sending is built for Anthropic API and Amazon Bedrock only."), "warning")
      return()
    }
    r <- requests()
    sel <- r[r$request %in% reqs, , drop = FALSE]
    if (!nrow(sel)) return()
    st <- .ai_run_new(sel, with_study(c), path())
    st$reqs$again <- sel$request %in% again
    st$log <- character()
    st <- .ai_run_log(st, sprintf("start: %d requests, %s, %s; review depth %s, sent again at most %d",
                                  nrow(sel), c$model %||% "", c$effort %||% "",
                                  paste(names(depth()), depth(), sep = " ", collapse = " / "), study_rounds()))
    old <- run()
    st$prev <- old
    run(st)
    bslib::nav_select("step", "requests", session = session)
  }
  shiny::observeEvent(input$send, start_run(intersect(ticked(), requests()$request)))
  shiny::observeEvent(input$run_stop, {
    st <- run()
    if (is.null(st)) return()
    st$stop_asked <- TRUE
    run(.ai_run_log(st, "stop asked: after this request's reply"))
  })
  tick <- getOption("tflplanner.ai_mock_tick", 700)
  send_fn <- function(body) {
    st <- shiny::isolate(run())
    k <- match(body$request, st$reqs$request)
    if (isTRUE(st$reqs$again[k])) body$round <- body$round + 10L
    res <- .ai_mock_messages(body)
    if (isTRUE(st$reqs$again[k])) res$questions <- NULL
    res
  }
  # one step a tick (run() isolated: a step's own change must not fire the next)
  shiny::observe({
    shiny::invalidateLater(tick)
    st <- shiny::isolate(run())
    if (is.null(st) || !isTRUE(st$running)) return()
    shiny::isolate({
      nxt <- .ai_run_step(st, send_fn)
      if (!isTRUE(nxt$running)) nxt <- merge_prev(nxt)
      run(nxt)
    })
  })
  # a run of a few requests ended: the earlier run's other rows kept
  merge_prev <- function(st) {
    p <- st$prev
    st$prev <- NULL
    if (is.null(p)) return(st)
    keep <- p$reqs[!p$reqs$request %in% st$reqs$request, , drop = FALSE]
    if (!"again" %in% names(keep)) keep$again <- FALSE
    st$reqs <- rbind(keep, st$reqs)
    st$reqs <- st$reqs[order(match(st$reqs$request, requests()$request)), , drop = FALSE]
    st$questions <- rbind(p$questions, st$questions)
    for (k in names(p$fixes)) if (is.null(st$fixes[[k]])) st$fixes[[k]] <- p$fixes[[k]]
    for (k in names(p$drafts)) if (is.null(st$drafts[[k]])) st$drafts[[k]] <- p$drafts[[k]]
    st$clock <- st$clock
    st$total_before <- sum(p$reqs$cost[p$reqs$request %in% st$reqs$request])
    st
  }
  # the run's result read by step 3 as a check's
  shiny::observe({
    st <- run()
    if (is.null(st) || isTRUE(st$running) || !identical(group(), "api")) return()
    shiny::isolate(collected(if (isTRUE(st$live)) {
      tryCatch(.ai_collect(path()), error = function(e) .ai_run_collected(st))
    } else .ai_run_collected(st)))
  })
  fmt_secs <- function(s) sprintf("%02d:%02d", as.integer(s %/% 60), as.integer(round(s %% 60)))
  output$run_head <- shiny::renderUI({
    st <- run()
    if (is.null(st) || !isTRUE(st$running)) return(NULL)
    s <- .ai_run_sum(st)
    q <- qs()
    n_q <- if (is.null(q)) 0L else nrow(q)
    open <- if (is.null(q)) 0L else sum(q$state == "open")
    pct <- if (s$n) round(100 * s$done / s$n) else 0
    shiny::div(
      class = "alert alert-info py-2",
      shiny::div(
        class = "d-flex flex-wrap gap-4 align-items-center",
        shiny::span(shiny::tags$b(sprintf(t("%d / %d done"), s$done, s$n))),
        shiny::span(shiny::tags$b(t("Elapsed")), " ", fmt_secs(s$secs)),
        shiny::span(shiny::tags$b(t("Cost so far")), sprintf(" $%.2f", s$cost)),
        shiny::span(shiny::tags$b(sprintf(t("Questions %d (%d unanswered)"), n_q, open))),
        .btn(ns("run_questions"), paste0("3 ", t("Answer the questions")), class = "btn-sm btn-outline-primary"),
        shiny::tags$button(id = ns("run_stop"), type = "button", class = "btn btn-sm btn-outline-danger action-button ms-auto",
                           disabled = if (isTRUE(st$stop_asked)) NA,
                           if (isTRUE(st$stop_asked)) t("Stopping after this reply...") else t("Stop"))),
      shiny::div(class = "progress ai-run-progress mt-2",
                 shiny::div(class = "progress-bar", role = "progressbar", style = sprintf("width: %d%%", pct))),
      shiny::div(class = "small text-muted mt-1", t("The rest of the app can be used meanwhile.")))
  })
  output$run_log <- shiny::renderUI({
    st <- run()
    if (is.null(st)) return(NULL)
    shiny::div(
      class = "mt-2",
      shiny::div(class = "small text-muted mb-1",
                 sprintf(t("Log (the last 20 lines; all of it in ai/api/logs/%s/)"), st$stamp)),
      shiny::div(class = "ai-log", paste(utils::tail(st$log, 20L), collapse = "\n")))
  })
  output$run_done <- shiny::renderUI({
    st <- run()
    if (is.null(st) || isTRUE(st$running)) return(NULL)
    s <- .ai_run_sum(st)
    open <- if (is.null(qs())) s$questions else sum(qs()$state == "open")
    shiny::div(
      class = "alert alert-success py-2 mt-2 d-flex flex-wrap gap-3 align-items-center",
      shiny::span(sprintf(t("Done: OK %d, not fixed %d, questions %d (%d unanswered). Total $%.2f, %s."),
                          s$ok, s$failed, s$questions, open, s$cost, fmt_secs(s$secs))),
      .btn(ns("done_questions"), paste0("3 ", t("Answer the questions")), class = "btn-sm btn-primary ms-auto"),
      .btn(ns("done_preview"), paste0("4 ", t("Preview and adopt")), class = "btn-sm btn-outline-primary"))
  })
  shiny::observeEvent(input$run_questions, {
    bslib::nav_select("step", "answers", session = session)
    bslib::nav_select("check_tab", "questions", session = session)
  })
  shiny::observeEvent(input$done_questions, {
    bslib::nav_select("step", "answers", session = session)
    bslib::nav_select("check_tab", "questions", session = session)
  })
  shiny::observeEvent(input$done_preview, bslib::nav_select("step", "list", session = session))

  # -- 3: the lower tabs ---------------------------------------------------
  qs <- shiny::reactiveVal(NULL)
  q_ver <- shiny::reactiveVal(0L)
  shiny::observe({
    st <- run()
    q <- st$questions
    if (is.null(q) || !nrow(q)) return()
    old <- shiny::isolate(q_from_form())
    q$keep <- FALSE
    q$answer <- ""
    q$state <- "open"
    if (!is.null(old)) {
      k <- match(paste(q$request, q$question), paste(old$request, old$question))
      q$keep[!is.na(k)] <- old$keep[k[!is.na(k)]]
      q$answer[!is.na(k)] <- old$answer[k[!is.na(k)]]
      q$state[!is.na(k)] <- old$state[k[!is.na(k)]]
    }
    shiny::isolate({
      grew <- is.null(old) || nrow(q) != nrow(old)
      qs(q)
      if (grew) q_ver(q_ver() + 1L)
    })
  })
  # the lower tab opened first: the API's questions while some are open
  shiny::observeEvent(list(group(), is.null(qs())), {
    open <- !is.null(qs()) && any(qs()$state == "open")
    bslib::nav_select("check_tab", if (identical(group(), "api") && open) "questions" else "fix", session = session)
  })
  output$q_tab_title <- shiny::renderUI({
    if (!identical(group(), "api")) return(paste0(t("Decisions"), " (decisions.md)"))
    q <- qs()
    paste0(t("Answer the questions"), " (decisions.md)", if (!is.null(q)) sprintf(" (%d)", sum(q$state == "open")))
  })
  q_from_form <- function() {
    q <- qs()
    if (is.null(q)) return(NULL)
    for (i in seq_len(nrow(q))) {
      k <- input[[paste0("qkeep_", i)]]
      a <- input[[paste0("qans_", i)]]
      if (!is.null(k)) q$keep[i] <- isTRUE(k)
      if (!is.null(a)) q$answer[i] <- a
      q$state[i] <- if (q$keep[i]) "default" else if (nzchar(trimws(q$answer[i]))) "answered" else "open"
    }
    q
  }
  output$q_tab <- shiny::renderUI({
    q_ver()
    q <- shiny::isolate(qs())
    api <- identical(group(), "api")
    if (!api) return(decisions_ui())
    if (is.null(q) || !nrow(q)) {
      return(shiny::p(class = "small text-muted mt-2", t("No questions yet: the AI's questions come in as each request ends.")))
    }
    state_word <- c(open = "unanswered", default = "the default kept", answered = "answered")
    ch <- .ai_changed_requests(q)
    e <- .ai_estimate(requests()$chars[requests()$request %in% ch], with_study(conn() %||% list()),
                      depth = depth())
    busy <- isTRUE(shiny::isolate(run())$running)
    .ai_part(api, shiny::tagList(
      shiny::tags$table(
        class = "table table-sm small mt-2 align-middle",
        shiny::tags$thead(shiny::tags$tr(lapply(c(t("No."), t("request"), t("report"), t("question"),
                                                  t("The default the AI used"), t("Answer"), t("state"), ""),
                                                shiny::tags$th))),
        shiny::tags$tbody(lapply(seq_len(nrow(q)), function(i) shiny::tags$tr(
          shiny::tags$td(paste0("Q", i)), shiny::tags$td(q$request[i]), shiny::tags$td(q$output_id[i]),
          shiny::tags$td(style = "min-width: 10rem;", t(q$question[i])),
          shiny::tags$td(style = "min-width: 8rem;", t(q$default[i])),
          shiny::tags$td(style = "width: 1%;", shiny::div(
            class = "d-flex gap-2 align-items-center ai-q-answer",
            shiny::checkboxInput(ns(paste0("qkeep_", i)), t("Keep the default"), q$keep[i]),
            shiny::textInput(ns(paste0("qans_", i)), NULL, q$answer[i], width = "8rem"))),
          shiny::tags$td(class = paste("text-nowrap", if (q$state[i] == "open") "text-warning" else "text-success"),
                         t(state_word[[q$state[i]]])),
          shiny::tags$td(if (.ai_mock_on()) shiny::tags$button(
            type = "button", class = "btn btn-sm btn-outline-secondary py-0 text-nowrap ai-ask",
            `data-ns` = ns(""), `data-q` = i, t("Ask the AI about this question"))))))),
      shiny::div(class = "d-flex flex-wrap gap-2",
                 .btn(ns("q_save"), paste0(t("Save the answers"), " (tfl_ai_decisions_write)"), class = "btn-sm btn-primary"),
                 shiny::tags$button(id = ns("q_resend"), type = "button",
                                    class = "btn btn-sm btn-outline-primary action-button",
                                    disabled = if (!length(ch) || busy) NA,
                                    sprintf(t("Send again the requests the answers change (%d, about %s tokens)"),
                                            length(ch), format(round(e$tokens, -3), big.mark = ","))),
                 if (busy) shiny::span(class = "small text-muted align-self-center",
                                       t("Answers can be saved while the others run; sending again waits for the run's end.")))))
  })
  # an agent's: the decisions it wrote (read only), its questions in its chat
  dec_ver <- shiny::reactiveVal(0L)
  shiny::observeEvent(input$dec_reread, dec_ver(dec_ver() + 1L))
  decisions_ui <- function() {
    dec_ver()
    d <- .ai_decisions_read(path())
    shiny::tagList(
      shiny::div(class = "d-flex flex-wrap gap-2 align-items-center mt-2",
                 shiny::span(class = "small me-auto",
                             t("The agent's questions are answered in the agent's chat (the answers are written in decisions.md).")),
                 .btn(ns("dec_reread"), t("Read again"))),
      if (is.null(d)) shiny::p(class = "small text-muted mt-2", t("No decision yet.")) else
        shiny::tags$table(
          class = "table table-sm small mt-2 ai-dec-table",
          shiny::tags$thead(shiny::tags$tr(lapply(c(t("No."), t("Scope"), t("Decision")), shiny::tags$th))),
          shiny::tags$tbody(lapply(seq_len(nrow(d)), function(i) shiny::tags$tr(
            shiny::tags$td(d$id[i]), shiny::tags$td(d$scope[i]), shiny::tags$td(d$text[i]))))))
  }
  shiny::observeEvent(input$q_save, {
    q <- q_from_form()
    qs(q)
    if (!is.null(path())) .ai_decisions_write(path(), q)
    q_ver(q_ver() + 1L)
    notify(t("Answers saved: ai/decisions.md."))
  })
  shiny::observeEvent(input$q_resend, {
    q <- q_from_form()
    qs(q)
    if (!is.null(path())) .ai_decisions_write(path(), q)
    ch <- .ai_changed_requests(q)
    if (length(ch)) start_run(ch, again = ch)
  })
  # the chat about one question
  chat_q <- shiny::reactiveVal(NULL)
  chats <- shiny::reactiveVal(list())
  shiny::observeEvent(input$ask_q, {
    qs(q_from_form())
    chat_q(input$ask_q$q)
  })
  shiny::observeEvent(input$chat_close, chat_q(NULL))
  shiny::observeEvent(input$chat_send, {
    k <- chat_q()
    txt <- trimws(input$chat_in %||% "")
    if (is.null(k) || !nzchar(txt)) return()
    q <- qs()
    r <- .ai_mock_chat(q$question[k], txt)
    cost <- .ai_cost(r$usage, .ai_prices_of(conn() %||% list()), conn()$cache_ttl %||% "5m")
    h <- chats()
    h[[as.character(k)]] <- c(h[[as.character(k)]], list(list(who = "user", text = txt),
                                                         list(who = "ai", text = t(r$text), cost = cost)))
    chats(h)
    shiny::updateTextAreaInput(session, "chat_in", value = "")
  })
  shiny::observeEvent(input$chat_use, {
    k <- chat_q()
    a <- trimws(input$chat_answer %||% "")
    if (is.null(k) || !nzchar(a)) return()
    q <- q_from_form()
    q$answer[k] <- a
    q$keep[k] <- FALSE
    q$state[k] <- "answered"
    qs(q)
    q_ver(q_ver() + 1L)
  })
  output$chat_box <- shiny::renderUI({
    k <- chat_q()
    q <- shiny::isolate(qs())
    if (is.null(k) || is.null(q) || !identical(group(), "api")) return(NULL)
    h <- chats()[[as.character(k)]]
    shiny::div(
      class = "ai-chat mt-2",
      shiny::div(class = "d-flex align-items-center mb-1",
                 shiny::tags$b(class = "me-auto", sprintf(t("Q%d: ask the AI about this question"), k)),
                 .btn(ns("chat_close"), "\u00d7", class = "btn-sm btn-link py-0")),
      shiny::div(class = "small text-muted", t(q$question[k]), " \u2014 ", t("The default the AI used"), ": ",
                 t(q$default[k])),
      lapply(h, function(m) shiny::div(class = if (m$who == "user") "ai-msg-user small" else "ai-msg-ai small",
                                       m$text, if (!is.null(m$cost)) shiny::span(class = "text-muted",
                                                                               sprintf("  ($%.3f)", m$cost)))),
      shiny::div(class = "d-flex gap-2 align-items-end mt-1",
                 shiny::textAreaInput(ns("chat_in"), NULL, rows = 2, width = "100%",
                                      placeholder = t("What does this question mean? ...")),
                 .btn(ns("chat_send"), t("Send"), class = "btn-sm btn-primary mb-3")),
      shiny::div(class = "d-flex gap-2 align-items-end",
                 shiny::textInput(ns("chat_answer"), t("The answer decided in the chat"), width = "18rem"),
                 .btn(ns("chat_use"), t("Put it in the table's answer"), class = "btn-sm btn-outline-primary mb-3")),
      shiny::div(class = "small text-muted",
                 t("The request is still in the cache, so a question costs little. Nothing is sent again until you choose to.")))
  })
  # the fix texts
  output$fix_tab <- shiny::renderUI({
    api <- identical(group(), "api")
    st <- run()
    agent_part <- .ai_part(!api, shiny::p(class = "small text-muted mt-2",
                                          t("An ERROR or WARNING row above has its fix text: Copy the fix text, and paste it into the agent's chat.")))
    if (!api) return(shiny::tagList(agent_part, .ai_part(FALSE, shiny::p("API"))))
    fx <- st$fixes
    if (!length(fx)) {
      return(shiny::tagList(shiny::p(class = "small text-muted mt-2", t("No fix text was sent.")), agent_part))
    }
    ids <- names(fx)
    # (first: a request the fix texts did not fix)
    first <- ids[st$reqs$status[match(ids, st$reqs$request)] %in% c("warning", "error")][1L]
    if (is.na(first)) first <- ids[1L]
    sel <- input$fix_pick %||% first
    if (!sel %in% ids) sel <- first
    k <- match(sel, st$reqs$request)
    s <- st$reqs$status[k]
    shiny::tagList(
      shiny::div(class = "d-flex flex-wrap gap-2 align-items-end mt-2",
                 shiny::selectInput(ns("fix_pick"), t("request"), ids, sel, width = "12rem", selectize = FALSE),
                 shiny::span(class = "small mb-3", sprintf(t("sent %d times; now %s"), length(fx[[sel]]), toupper(s))),
                 if (s %in% c("warning", "error")) .btn(ns("resend_one"), t("Send this request again"),
                                                        class = "btn-sm btn-outline-primary mb-3")),
      lapply(seq_along(fx[[sel]]), function(i) shiny::tags$details(
        open = if (i == length(fx[[sel]])) NA,
        shiny::tags$summary(class = "small", sprintf(t("The text sent in round %d"), i)),
        shiny::tags$pre(class = "small ai-prompt", fx[[sel]][i]))),
      agent_part)
  })
  shiny::observeEvent(input$resend_one, start_run(input$fix_pick))
  output$notes_tab <- shiny::renderUI({
    api <- identical(group(), "api")
    if (!api || is.null(run())) {
      return(shiny::p(class = "small text-muted mt-2", t("Open a row of the table above: what the AI assumed, and what it left to confirm.")))
    }
    st <- run()
    ids <- names(st$drafts)
    if (!length(ids)) return(NULL)
    if (isTRUE(st$live)) {
      return(shiny::tags$ul(class = "small mt-2", lapply(ids, function(id) {
        y <- tryCatch(yaml::yaml.load(st$drafts[[id]]), error = function(e) NULL)
        a <- y$ai$assumptions
        txt <- if (length(a)) vapply(a, function(x) paste(unlist(x[intersect(c("item", "assumption", "value"), names(x))]),
                                                          collapse = ": "), "") else t("none written")
        shiny::tags$li(shiny::tags$b(id), ": ", paste(txt, collapse = " / "))
      })))
    }
    shiny::tags$ul(class = "small mt-2", lapply(utils::head(ids, 6L), function(id) shiny::tags$li(
      shiny::tags$b(id), ": ", t("(mock) the analysis set taken from the shell's footnote; Total shown as a column."))))
  })

  # -- 4: the preview -------------------------------------------------------
  if (!is.null(drafts_mem)) shiny::observe({
    st <- run()
    if (is.null(st) || !length(st$drafts)) return()
    shiny::isolate(drafts_mem(.ai_drafts_meta(st$drafts)))
  })
  shiny::observe({
    l <- .ai_list(path())
    st <- run()
    ids <- unique(c(if (!is.null(l)) l$output_id, names(st$drafts)))
    shiny::updateSelectInput(session, "pv_id", choices = ids, selected = shiny::isolate(input$pv_id) %||% ids[1L])
  })
  pv_spec_text <- shiny::reactive({
    id <- input$pv_id %||% ""
    if (!nzchar(id) || is.null(path())) return(NULL)
    f <- file.path(path(), .ai_drafts_dir, paste0(id, ".yml"))
    if (file.exists(f)) return(paste(readLines(f, warn = FALSE), collapse = "\n"))
    run()$drafts[[id]]
  })
  output$pv_preview <- shiny::renderUI({
    id <- input$pv_id %||% ""
    if (!nzchar(id)) return(shiny::p(class = "small text-muted", t("Choose a report.")))
    if (is.null(pv_spec_text())) return(shiny::p(class = "small text-muted", t("No draft yet.")))
    m <- .ai_drafts_meta(stats::setNames(list(pv_spec_text()), id))
    l <- .ai_list(path())
    title <- m$title[1L]
    if (is.na(title) || !nzchar(title)) title <- if (!is.null(l)) l$title[match(id, l$output_id)] else NA
    if (is.na(title) || !nzchar(title)) title <- .ai_mock_title(id)
    pop <- c(SAF = "Safety Analysis Set", FAS = "Full Analysis Set", ITT = "Intent-to-Treat Set",
             ENRL = "Enrolled Set", EFF = "Efficacy Analysis Set")[m$population[1L]]
    txt <- .ai_mock_picture(id, title, if (is.na(pop)) "" else unname(pop), m$type[1L])
    shiny::tagList(shiny::div(class = "ai-preview", txt),
                   shiny::div(class = "small text-muted", t("Prototype: a picture of the RTF, not the RTF itself.")))
  })
  output$pv_spec <- shiny::renderUI({
    s <- pv_spec_text()
    if (is.null(s)) return(shiny::p(class = "small text-muted", t("No draft yet.")))
    shiny::div(class = "ai-preview", s)
  })
  output$pv_diff <- shiny::renderUI({
    id <- input$pv_id %||% ""
    if (!nzchar(id) || is.null(path())) return(NULL)
    if (!file.exists(file.path(path(), "spec", "outputs", paste0(id, ".yml")))) {
      return(shiny::p(class = "small text-muted", t("Not in the study yet: adopting adds it.")))
    }
    d <- .ai_adopt_diff(path(), id)
    if (is.null(d)) return(shiny::p(class = "small text-muted", t("No difference.")))
    shiny::tags$pre(class = "small", paste(utils::capture.output(print(d)), collapse = "\n"))
  })
  shiny::observeEvent(input$pv_make, notify(t("Prototype: the preview is made with tfl_ai_run() later.")))

  list(group = group, conn = conn, line = line, run = run, ticked = ticked)
}

`%|NA|%` <- function(a, b) if (length(a) != 1L || is.na(a)) b else a

# The drafts' title, analysis set and kind, read from their SPEC text
.ai_drafts_meta <- function(drafts) {
  rows <- lapply(names(drafts), function(id) {
    y <- tryCatch(yaml::yaml.load(drafts[[id]] %||% ""), error = function(e) NULL)
    data.frame(output_id = id, title = as.character(y$title %||% NA_character_),
               population = as.character(y$population %||% NA_character_),
               type = as.character(y$type %||% "table"), stringsAsFactors = FALSE)
  })
  if (!length(rows)) return(NULL)
  do.call(rbind, rows)
}

# The mock's picture of a report: its body by what the title names
.ai_mock_picture <- function(id, title, pop, type) {
  kind <- if (identical(type, "figure")) "Figure" else if (identical(type, "listing")) "Listing" else "Table"
  head <- c(sprintf("%s %s  %s", kind, id, title), pop, "")
  cols <- c("                         Drug X      Placebo     Total",
            "                         (N=xx)      (N=xx)      (N=xx)",
            "  -------------------------------------------------------")
  body <- if (identical(type, "figure")) {
    c("  1.0 |*****", "      |     *****__", "  0.5 |            ****____", "      |                    ****",
      "  0.0 +------------------------------", "      0     3     6     9     12  Months")
  } else if (identical(type, "listing")) {
    c("  Subject  Arm      Preferred term        Onset   Outcome", "  -------------------------------------------------------",
      "  xxx-xxx  Drug X   xxxxxxxxxxxxxxxx      xx      xxxxxxxx", "  xxx-xxx  Placebo  xxxxxxxxxxxxxxxx      xx      xxxxxxxx")
  } else if (grepl("Adverse", title, ignore.case = TRUE)) {
    c(cols, "  Any TEAE               xx (xx.x)   xx (xx.x)   xx (xx.x)", "  System organ class",
      "    Preferred term       xx (xx.x)   xx (xx.x)   xx (xx.x)")
  } else if (grepl("Laboratory", title, ignore.case = TRUE)) {
    c(cols, "  Parameter (unit)", "    Visit", "      n                  xx          xx          xx",
      "      Mean (SD)          xx.x (x.xx) xx.x (x.xx) xx.x (x.xx)",
      "      Change, Mean (SD)  xx.x (x.xx) xx.x (x.xx) xx.x (x.xx)")
  } else {
    c(cols, "  Age (years)", "    n                    xx          xx          xx",
      "    Mean (SD)            xx.x (x.xx) xx.x (x.xx) xx.x (x.xx)", "  Sex, n (%)",
      "    Female               xx (xx.x)   xx (xx.x)   xx (xx.x)", "    Male                 xx (xx.x)   xx (xx.x)   xx (xx.x)")
  }
  paste(c(head, body), collapse = "\n")
}
