# ============================================================================
#  The AI drafts tab's step "0 AI settings" (spec 6-1-2, 6-6-2, 6-6-3): the
#  study's connection (study.yml's ai: connection), the person's connections
#  (R/ai_api_connect.R: tfl_ai_api_connections(), _save(), _delete()), where
#  each key is, putting a key into the OS keyring, and trying a connection.
# ----------------------------------------------------------------------------
#  A key's value is never shown, kept or logged (6-6-3-3, 6-6-3-4): the
#  screen shows only where it is (tfl_ai_api_key_where()).  The keyring
#  dialog's field goes straight to .ai_api_key_store(), then is emptied; it
#  is kept out of bookmarks.
# ============================================================================

# A kind's name on the screen: the service's own name and the kind's value
.ai_settings_kind_label <- function(kind, t) {
  own <- c(anthropic = "Anthropic API", bedrock = "Amazon Bedrock, bedrock-mantle",
           bedrock_runtime = "Amazon Bedrock, bedrock-runtime",
           vertex = "Google Cloud Vertex AI", foundry = "Microsoft Foundry",
           claude_platform_aws = "Claude Platform on AWS", other = t("Other kind"))
  paste0(unname(own[kind]), " (", kind, ")")
}

.ai_settings_kind_choices <- function(t) {
  k <- names(.ai_api_kinds)
  stats::setNames(k, .ai_settings_kind_label(k, t))
}

# The greyed default address: the region filled in once typed, the model
# typed in place of {model} (URL-encoded, as it is sent), else <model>
.ai_settings_endpoint_hint <- function(ep, region, model) {
  if (is.na(ep)) return(ep)
  if (nzchar(region %||% "")) ep <- gsub("{region}", region, ep, fixed = TRUE)
  model <- trimws(model %||% "")
  gsub("{model}", if (nzchar(model)) utils::URLencode(model, reserved = TRUE) else "<model>", ep, fixed = TRUE)
}

# Where a test stopped (the transport's stage), in words
.ai_settings_stage <- function(stage, t) {
  w <- c(no_key = "no key", auth = "auth refused", expired = "the AWS keys have expired", model = "model not found",
         network = "no network", timeout = "a time-out", busy = "the service busy or failing",
         not_service = "a reply that is not the service's", http = "an error")
  t(if (isTRUE(stage %in% names(w))) w[[stage]] else w[["http"]])
}

# A send that stopped because the connection has no key, on the screen: where
# to put it in
.ai_settings_no_key_text <- function(e, t) {
  sprintf(t("Stopped at: no key (connection %s). Nothing was sent. Put the key in at \"0 AI settings\" with \"Put the key in the keyring\", then press again."),
          e$connection)
}

# The kept last test as it may be shown: an OK of a connection that has no
# key now is not true any more (its key was in a variable that is gone)
.ai_settings_last_test <- function(lt, where) {
  if (isTRUE(lt$ok) && identical(where, "none")) NULL else lt
}

# A variable's name, in code type
.ai_settings_code <- function(x) lapply(x, function(v) shiny::tags$span(class = "ai-conn-k", v))

# The study's connection name in study.yml (ai: connection); NA when none
.ai_settings_study_conn <- function(path) {
  if (is.null(path)) return(NA_character_)
  f <- tflspec::.study_path("study", path)
  y <- if (file.exists(f)) tryCatch(tflspec::.yaml_read(f), error = function(e) NULL)
  nm <- if (is.list(y) && is.list(y$ai)) y$ai$connection
  nm <- as.character(unlist(nm))[1L]
  if (length(nm) != 1L || is.na(nm) || !nzchar(nm)) NA_character_ else nm
}

# The connections as the list shows them: tfl_ai_api_connections() and
# what the person set (a field left out: the kind's default)
.ai_settings_rows <- function() {
  d <- tfl_ai_api_connections()
  raw <- .ai_api_settings_read()
  d$model_set <- vapply(d$name, function(n) !is.null(raw[[n]]$model), NA, USE.NAMES = FALSE)
  d$endpoint_set <- vapply(d$name, function(n) !is.null(raw[[n]]$endpoint), NA, USE.NAMES = FALSE)
  d$where <- vapply(d$name, function(n) tryCatch(tfl_ai_api_key_where(n), error = function(e) "none"),
                    "", USE.NAMES = FALSE)
  d
}

# The connection selected on load: the study's (study.yml ai: connection)
# when it is one of `names`, else the only one; NULL when neither
.ai_settings_first <- function(names, study = NA) {
  if (length(study) == 1L && !is.na(study) && study %in% names) return(study)
  if (length(names) == 1L) return(names[[1L]])
  NULL
}

# Where a key is, in words (never its value): the place, and for "env" the
# variables' names.  sigv4: the AWS variables too while the keys are not in the keyring.
.ai_settings_where <- function(where, kind, auth, t) {
  vars <- .ai_api_env_vars(kind, auth)
  place <- switch(where,
                  keyring = paste0(t("The keyring"), " (keyring)"),
                  env = paste0(t("Environment variable"), " (env)"),
                  paste0(t("None"), " (none)"))
  list(place = place, vars = if (identical(where, "env") || (identical(auth, "sigv4") && !identical(where, "keyring"))) vars)
}

# A long URL shortened in the list (the whole of it in the form and its tip)
.ai_settings_short <- function(x, n = 32L) {
  if (is.na(x) || nchar(x) <= n) return(x)
  paste0(substr(x, 1L, n - 12L), "\u2026", substr(x, nchar(x) - 11L, nchar(x)))
}

# A test's result: OK / ERROR and when (MM-DD HH:MM)
.ai_settings_badge <- function(ok) {
  if (isTRUE(ok)) {
    shiny::span(class = "badge bg-success-subtle text-success-emphasis fw-normal", "OK")
  } else {
    shiny::span(class = "badge bg-danger-subtle text-danger-emphasis fw-normal", "ERROR")
  }
}
.ai_settings_when <- function(at) sub("^[0-9]{4}-", "", as.character(at %||% ""))

# The words after a test's badge: OK, the model, seconds and tokens; ERROR,
# where it stopped and what to check.  `lt`: the kept last test;
# `conn`: the connection (filled); `msg`: the function's message, when the
# test was this session's.
.ai_settings_test_words <- function(lt, conn, where, t, msg = NULL) {
  if (isTRUE(lt$ok)) {
    tok <- paste(lt$input_tokens %||% "?", "/", lt$output_tokens %||% "?")
    return(paste0(sprintf(t("model %s, %s s, tokens %s"), lt$model %||% conn$model,
                          format(lt$seconds %||% NA), tok),
                  " (", .ai_settings_when(lt$at), ")"))
  }
  stage <- lt$stage %||% "http"
  st <- if (!is.null(lt$status)) paste0(" (HTTP ", lt$status, ")") else ""
  vars <- .ai_api_env_vars(conn$kind, conn$auth)
  # (the variables' names in code type, inside the sentence)
  with_vars <- function(x) {
    shiny::HTML(sprintf(htmltools::htmlEscape(x),
                        paste(vapply(.ai_settings_code(vars), as.character, ""), collapse = " ")))
  }
  check <- switch(
    stage,
    no_key = if (identical(conn$auth, "sigv4")) {
      with_vars(t("Put the AWS keys in the keyring, or in %s."))
    } else {
      t("Put its key in the keyring, or in its environment variable.")
    },
    auth = if (identical(where, "keyring") || !length(vars)) {
      t("Check the key in the keyring, and its access.")
    } else {
      with_vars(t("Check the key in %s, and its access."))
    },
    expired = t("Take new keys from the AWS access portal and put them in the keyring again."),
    model = t("Check the connection's model (model)."),
    network = t("Check the endpoint (endpoint) and the network."),
    not_service = t("A company proxy may have answered, not the service. Check the endpoint (endpoint) and the network."),
    timeout = t("No reply in time: it may still have been made and billed. Check the usage in the provider's console before sending again."),
    busy = t("Try again later."),
    NULL)
  shiny::tagList(
    sprintf(t("Stopped at: %s%s."), .ai_settings_stage(stage, t), st), " ", check,
    shiny::span(class = "small text-muted ms-1", paste0("(", .ai_settings_when(lt$at), ")")),
    if (identical(stage, "http") && length(msg)) shiny::div(class = "small text-muted", .error_view(msg, t)))
}

#' @noRd
ai_settings_panel <- function(ns, t) {
  bslib::nav_panel(
    paste0("0 ", t("AI settings")), value = "settings",
    shiny::tags$style(shiny::HTML(.ai_settings_css)),
    shiny::tags$script(shiny::HTML(.ai_settings_aws_js)),
    # (one block: the card's gaps are not put between its parts)
    shiny::div(
      shiny::div(
        class = "d-flex flex-wrap align-items-center gap-2 mb-2 ai-conn-study",
        shiny::tags$b(t("This study's connection (study.yml's ai: connection)")),
        shiny::selectInput(ns("conn_study"), NULL, choices = c(" " = ""), width = "13rem",
                           selectize = FALSE),
        shiny::span(class = "small text-muted",
                    t("The API sends for \"2 The agent writes the SPEC\" use this connection. They are sent there, with \"Send to the AI (tfl_ai_api_start)\"."))),
      shiny::uiOutput(ns("conn_study_note")),
      shiny::h6(class = "mt-3 mb-1", paste0(t("Connections"), " (tfl_ai_api_connections)")),
      shiny::uiOutput(ns("conn_list")),
      shiny::uiOutput(ns("conn_last")),
      shiny::div(class = "d-flex gap-2 mb-3",
                 .btn(ns("conn_add"), t("Add a connection"), class = "btn-sm btn-outline-primary")),
      shiny::uiOutput(ns("conn_form"))))
}

.ai_settings_css <- "
.ai-conn-study .form-group, .ai-conn-study .shiny-input-container { margin-bottom: 0; }
.ai-conn-k { font-family: var(--bs-font-monospace); font-size: .76rem;
  background: var(--bs-tertiary-bg); padding: 0 .25rem; border-radius: .2rem; }
.ai-conn-tbl { font-size: .74rem; }
.ai-conn-tbl th { white-space: nowrap; font-weight: 600; color: var(--bs-secondary-color); }
.ai-conn-tbl td { vertical-align: middle; }
.ai-conn-tbl th:nth-child(2) { min-width: 9.5rem; }
.ai-conn-tbl tr.ai-conn-row { cursor: pointer; }
.ai-conn-tbl tr.ai-conn-sel > td { background: var(--bs-primary-bg-subtle); }
.ai-conn-form label { font-size: .78rem; color: var(--bs-secondary-color); margin-bottom: 0; }
.ai-conn-form .form-control, .ai-conn-form .form-select { font-size: .82rem; padding: .15rem .4rem; }
.ai-conn-form .shiny-input-container { width: 100%; margin-bottom: 0; }
"

# The server part: the AI module's input, output and session.  `path()` the
# study's folder, `ver()` bumped when the study's files change,
# `reload_now()`, `dirty()` the app's.
#' @noRd
ai_settings_server <- function(input, output, session, path, ver, reload_now, dirty, notify, t) {
  ns <- session$ns
  # (the keyring dialog's fields: never in a bookmark)
  shiny::setBookmarkExclude(c("key_value", .ai_settings_aws_fields))
  conns_ver <- shiny::reactiveVal(0L)
  study_ver <- shiny::reactiveVal(0L)
  sel <- shiny::reactiveVal(NULL)      # the connection in the form ("" a new one)
  form_ver <- shiny::reactiveVal(0L)   # a save: the form's fields are those of the file again
  pending <- shiny::reactiveVal(NULL)  # a save that waits for "yes, delete the keys"
  said <- shiny::reactiveVal(list())   # this session's test messages, by name
  fail <- function(e) {
    notify(.error_view(conditionMessage(e), t), "error")
    NULL
  }
  rows <- shiny::reactive({
    conns_ver()
    tryCatch(.ai_settings_rows(), error = fail)
  })
  study_conn <- shiny::reactive({
    study_ver()
    ver()
    .ai_settings_study_conn(path())
  })

  # -- the study's connection (6-1-2, 6-6-2-5) --------------------------------
  shiny::observe({
    d <- rows()
    now <- study_conn()
    nms <- if (is.data.frame(d)) d$name else character()
    pick <- if (!is.na(now) && now %in% nms) now else ""
    ch <- c(stats::setNames("", t("(choose)")), stats::setNames(nms, nms))
    shiny::updateSelectInput(session, "conn_study", choices = ch, selected = pick)
  })
  conn_was <- NULL
  shiny::observeEvent(input$conn_study, {
    v <- input$conn_study
    was <- conn_was
    conn_was <<- v
    p <- shiny::isolate(path())
    now <- shiny::isolate(study_conn())
    # ("(choose)" taken by the person where the study's connection stood: the
    # connection goes.  Not the empty select of a page just opened, nor of a
    # connection that is not in the list)
    d <- shiny::isolate(rows())
    none <- !nzchar(v %||% "") && !is.na(now) && identical(was, now) && is.data.frame(d) && now %in% d$name
    if (is.null(p) || (!none && (!nzchar(v %||% "") || identical(v, now)))) return()
    if (isTRUE(dirty())) {
      notify(t("Save first: the study has unsaved changes."), "warning")
      study_ver(study_ver() + 1L)
      return()
    }
    done <- tryCatch({
      tfl_ai_api_study_connection_set(p, if (!none) v)
      TRUE
    }, error = fail)
    if (isTRUE(done)) {
      reload_now()
      notify(if (none) t("The study has no connection now (ai: connection taken out of study.yml): choose one before you send.") else
        sprintf(t("The study's connection written into study.yml (ai: connection): %s"), v))
    }
    study_ver(study_ver() + 1L)
  })
  output$conn_study_note <- shiny::renderUI({
    if (is.null(path())) {
      return(shiny::div(class = "small text-muted mb-2", t("Open a study to choose its connection.")))
    }
    now <- study_conn()
    d <- rows()
    if (!is.na(now) && !(is.data.frame(d) && now %in% d$name)) {
      # 6-6-2-5-1
      shiny::div(class = "alert alert-warning py-1 px-2 small mb-2",
                 sprintf(t("study.yml's connection \"%s\" is not among your connections: choose a connection again here."),
                         now))
    }
  })

  # -- the list -----------------------------------------------------------------
  output$conn_list <- shiny::renderUI({
    d <- rows()
    if (!is.data.frame(d) || !nrow(d)) {
      return(shiny::div(class = "small text-muted mb-2", t("No connections yet: Add a connection.")))
    }
    raw <- .ai_api_settings_read()
    mine <- study_conn()
    cur <- sel()
    head <- c(paste0(t("Name"), " (name)"), paste0(t("Kind"), " (kind)"), paste0(t("Model"), " (model)"),
              paste0(t("Endpoint"), " (endpoint)"), paste0(t("Region"), " (region)"),
              paste0(t("Auth method"), " (auth)"), paste0(t("Where the key is"), " (tfl_ai_api_key_where)"),
              t("Last test"))
    body <- lapply(seq_len(nrow(d)), function(i) {
      r <- d[i, ]
      w <- .ai_settings_where(r$where, r$kind, r$auth, t)
      lt <- .ai_settings_last_test(raw[[r$name]]$last_test, r$where)
      shiny::tags$tr(
        class = paste("ai-conn-row", if (identical(cur, r$name)) "ai-conn-sel"),
        onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("conn_pick"), r$name),
        shiny::tags$td(class = "text-nowrap", shiny::tags$b(r$name),
                       if (identical(mine, r$name)) shiny::span(class = "badge text-bg-primary ms-1", t("This study"))),
        shiny::tags$td(.ai_settings_kind_label(r$kind, t),
                       if (isTRUE(r$untested)) shiny::div(class = "text-muted", paste0(t("Untested"), " (untested)"))),
        shiny::tags$td(if (is.na(r$model)) "\u2014" else r$model,
                       if (!r$model_set && !is.na(r$model)) shiny::span(class = "text-muted", t("(default)"))),
        shiny::tags$td(if (r$endpoint_set || is.na(.ai_api_kinds[[r$kind]]$endpoint)) {
          shiny::span(class = "text-muted text-break", title = r$endpoint, .ai_settings_short(r$endpoint))
        } else {
          t("default")
        }),
        shiny::tags$td(if (is.na(r$region)) "\u2014" else r$region),
        shiny::tags$td(r$auth),
        shiny::tags$td(
          paste0(w$place, if (length(w$vars) && identical(r$where, "env")) ":"), " ",
          .ai_settings_code(w$vars)),
        shiny::tags$td(class = "text-nowrap",
                       if (is.null(lt)) "\u2014" else shiny::tagList(
                         .ai_settings_badge(lt$ok), shiny::br(),
                         shiny::span(class = "text-muted", .ai_settings_when(lt$at)))))
    })
    shiny::tags$table(
      class = "table table-sm table-hover ai-conn-tbl mb-1",
      shiny::tags$thead(shiny::tags$tr(lapply(head, shiny::tags$th))),
      shiny::tags$tbody(body))
  })
  # the study's connection's last test, under the list
  output$conn_last <- shiny::renderUI({
    nm <- study_conn()
    d <- rows()
    if (is.na(nm) || !is.data.frame(d) || !nm %in% d$name) return(NULL)
    lt <- .ai_settings_last_test(.ai_api_settings_read()[[nm]]$last_test, d$where[d$name == nm])
    if (is.null(lt)) return(NULL)
    conn <- as.list(d[d$name == nm, ])
    shiny::div(class = "small text-muted mb-2",
               shiny::tags$b(nm), " ", t("tested:"), " ", .ai_settings_badge(lt$ok), " ",
               .ai_settings_test_words(lt, conn, conn$where, t, said()[[nm]]))
  })
  shiny::observeEvent(input$conn_pick, sel(input$conn_pick))
  shiny::observeEvent(input$conn_add, sel(""))
  # (on load -- after a restart too -- and when another study is opened: the
  # study's connection, else the only one, in the form, so its key and its
  # test show without a click; #1185, 6-6-2-5)
  picked_for <- NA
  shiny::observe({
    d <- rows()
    now <- study_conn()
    p <- path() %||% ""
    if (identical(p, picked_for) || !is.data.frame(d) || !nrow(d)) return()
    picked_for <<- p
    nm <- .ai_settings_first(d$name, now)
    if (!is.null(nm) && is.null(shiny::isolate(sel()))) sel(nm)
  })

  # -- the form: a connection added or changed (6-6-2, 6-6-2-1, 6-6-2-3) ---------
  form_conn <- shiny::reactive({
    form_ver()
    nm <- sel()
    if (is.null(nm) || !nzchar(nm)) return(NULL)
    .ai_api_settings_read()[[nm]]
  })
  output$conn_form <- shiny::renderUI({
    nm <- sel()
    if (is.null(nm)) return(NULL)
    x <- shiny::isolate(form_conn())
    if (nzchar(nm) && is.null(x)) return(NULL)
    kind <- x$kind %||% "anthropic"
    bslib::card(
      class = "mb-3",
      bslib::card_header(class = "py-1", shiny::tags$b(if (nzchar(nm)) nm else t("New connection"))),
      bslib::card_body(
        class = "py-2 ai-conn-form",
        shiny::div(
          class = "row g-2 mb-2",
          shiny::div(class = "col-2", shiny::textInput(ns("conn_name"), paste0(t("Name"), " (name)"),
                                                       value = x$name %||% "")),
          shiny::div(class = "col-4", shiny::selectInput(ns("conn_kind"), paste0(t("Kind"), " (kind)"),
                                                         choices = .ai_settings_kind_choices(t),
                                                         selected = kind, selectize = FALSE)),
          shiny::div(class = "col-2", shiny::textInput(ns("conn_model"), paste0(t("Model"), " (model)"),
                                                       value = x$model %||% "")),
          shiny::div(class = "col-2", shiny::uiOutput(ns("conn_auth_ui"))),
          shiny::div(class = "col-2", shiny::uiOutput(ns("conn_region_ui"))),
          shiny::div(class = "col-7", shiny::textInput(ns("conn_endpoint"), paste0(t("Endpoint"), " (endpoint)"),
                                                       value = x$endpoint %||% "")),
          shiny::div(class = "col-5 d-flex align-items-end gap-2 text-nowrap",
                     .btn(ns("conn_save"), paste0(t("Save"), " (tfl_ai_api_connection_save)"),
                          class = "btn-sm btn-primary"),
                     if (nzchar(nm)) .btn(ns("conn_delete"), t("Delete"), class = "btn-sm btn-outline-danger"))),
        # (settings the form has no field for, kept as they are)
        if (length(more <- x[intersect(names(x), c("aws_service", "workspace_id"))])) {
          shiny::div(class = "small text-muted mb-2",
                     paste0(t("Other settings, kept:"), " ",
                            paste(names(more), unlist(more), sep = ": ", collapse = ", ")))
        },
        if (nzchar(nm)) shiny::tagList(
          shiny::tags$hr(class = "my-2"),
          shiny::uiOutput(ns("conn_key")),
          shiny::div(class = "d-flex align-items-center gap-2",
                     .btn(ns("conn_test"), paste0(t("Try the connection"), " (tfl_ai_api_connection_test)"),
                          class = "btn-sm btn-outline-primary text-nowrap flex-shrink-0"),
                     shiny::uiOutput(ns("conn_test_out"))))))
  })
  # the kind's own fields: its auth methods (only when it has a choice), its
  # region (the kinds that take one), the defaults as placeholders
  # (drawn again for another connection and after a save, not only for
  # another kind: the form is drawn anew then, and the browser would put
  # the last auth and region it was sent into it -- those of the connection
  # shown before, or the empty ones of a new connection)
  output$conn_auth_ui <- shiny::renderUI({
    sel()
    form_ver()
    k <- .ai_api_kinds[[input$conn_kind %||% "anthropic"]]
    if (length(k$auth) < 2L) return(NULL)
    x <- shiny::isolate(form_conn())
    shiny::tagList(
      shiny::selectInput(ns("conn_auth"), paste0(t("Auth method"), " (auth)"), choices = k$auth,
                         selected = if (isTRUE(x$auth %in% k$auth)) x$auth else k$auth[1L], selectize = FALSE),
      shiny::span(class = "small text-muted", paste(k$auth, collapse = " / ")))
  })
  output$conn_region_ui <- shiny::renderUI({
    sel()
    form_ver()
    k <- .ai_api_kinds[[input$conn_kind %||% "anthropic"]]
    if (!isTRUE(k$region)) return(NULL)
    x <- shiny::isolate(form_conn())
    shiny::textInput(ns("conn_region"), paste0(t("Region"), " (region)"), value = x$region %||% "")
  })
  shiny::observe({
    kind <- input$conn_kind
    shiny::req(kind %in% names(.ai_api_kinds))
    k <- .ai_api_kinds[[kind]]
    region <- input$conn_region
    dflt <- function(v) if (is.na(v)) "" else paste(v, t("(default)"))
    ep <- .ai_settings_endpoint_hint(k$endpoint, region, input$conn_model)
    # (bedrock-runtime has no default model: an example of the form it takes)
    shiny::updateTextInput(session, "conn_model",
                           placeholder = if (identical(kind, "bedrock_runtime")) "jp.anthropic.claude-sonnet-5-5" else dflt(k$model))
    shiny::updateTextInput(session, "conn_endpoint",
                           placeholder = if (is.na(ep)) "https://..." else dflt(ep))
  })
  shiny::observeEvent(input$conn_save, {
    one <- function(v) {
      v <- trimws(v %||% "")
      if (nzchar(v)) v
    }
    kind <- input$conn_kind
    k <- .ai_api_kinds[[kind]]
    name <- trimws(input$conn_name %||% "")
    args <- list(name = name, kind = kind, model = one(input$conn_model), endpoint = one(input$conn_endpoint),
                 auth = if (length(k$auth) > 1L) one(input$conn_auth), region = if (isTRUE(k$region)) one(input$conn_region))
    # (the settings the form has no field for: kept when they still apply)
    old <- shiny::isolate(form_conn())
    if (identical(old$name, name)) {
      if (!is.null(old$aws_service) && kind %in% c("bedrock", "bedrock_runtime") && identical(args$auth, "sigv4")) {
        args$aws_service <- old$aws_service
      }
      if (!is.null(old$workspace_id) && identical(kind, "claude_platform_aws")) args$workspace_id <- old$workspace_id
    }
    # (6-6-3-1-3: a key is never deleted without a word -- the save that
    # changes the way of signing in asks first)
    loses <- tryCatch(nzchar(name) && kind %in% names(.ai_api_kinds) &&
                        .ai_api_auth_changes(name, kind, args$auth) && .ai_api_key_stored(name),
                      error = function(e) FALSE)
    if (isTRUE(loses)) {
      pending(args)
      shiny::showModal(shiny::modalDialog(
        title = sprintf(t("Save the connection %s?"), name),
        t("The keys of this connection are deleted from the keyring, because its way of signing in changes."),
        footer = shiny::tagList(shiny::modalButton(t("Cancel")),
                                .btn(ns("conn_save_ok"), t("Save and delete the keys"), class = "btn-sm btn-danger"))))
      return()
    }
    save_conn(args)
  })
  save_conn <- function(args) {
    done <- tryCatch({
      # (the function's own word about a deleted key: said in the dialog already)
      suppressMessages(do.call(tfl_ai_api_connection_save, args))
      TRUE
    }, error = fail)
    if (!isTRUE(done)) return()
    notify(sprintf(t("Connection saved: %s"), args$name))
    sel(args$name)
    form_ver(form_ver() + 1L)
    conns_ver(conns_ver() + 1L)
  }
  shiny::observeEvent(input$conn_save_ok, {
    args <- pending()
    pending(NULL)
    shiny::removeModal()
    if (!is.null(args)) save_conn(args)
  })
  shiny::observeEvent(input$conn_delete, {
    shiny::showModal(shiny::modalDialog(
      sprintf(t("Delete the connection %s?"), sel()), " ",
      t("Its key in the keyring is deleted too."),
      footer = shiny::tagList(shiny::modalButton(t("Cancel")),
                              .btn(ns("conn_delete_ok"), t("Delete"), class = "btn-sm btn-danger"))))
  })
  shiny::observeEvent(input$conn_delete_ok, {
    nm <- sel()
    shiny::removeModal()
    done <- tryCatch({
      tfl_ai_api_connection_delete(nm)
      TRUE
    }, error = fail)
    if (!isTRUE(done)) return()
    notify(sprintf(t("Connection deleted: %s"), nm))
    sel(NULL)
    conns_ver(conns_ver() + 1L)
  })

  # -- where the key is, and the keyring (6-6-3-1 .. 6-6-3-4) --------------------
  output$conn_key <- shiny::renderUI({
    nm <- sel()
    d <- rows()
    if (is.null(nm) || !is.data.frame(d) || !nm %in% d$name) return(NULL)
    r <- d[d$name == nm, ]
    w <- .ai_settings_where(r$where, r$kind, r$auth, t)
    ring_ok <- .ai_api_keyring_ok()
    shiny::div(
      class = "d-flex flex-wrap align-items-center gap-2 mb-2",
      shiny::span(paste0(t("Where the key is"), " (tfl_ai_api_key_where):")),
      shiny::tags$b(w$place), .ai_settings_code(w$vars),
      shiny::tagList(
        .btn(ns("key_open"), paste0(t("Put the key in the keyring"), " (tfl_ai_api_key_set)"),
             class = "btn-sm btn-outline-secondary ms-3", disabled = !ring_ok),
        if (!ring_ok) shiny::span(class = "small text-muted",
                                  t("The keyring package is not installed: run install.packages(\"keyring\") in R and start the app again, or put the key in its environment variable."))))
  })
  key_for <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$key_open, {
    nm <- sel()
    if (is.null(nm) || !.ai_api_keyring_ok()) return()
    key_for(nm)
    d <- rows()
    if (is.data.frame(d) && identical(d$auth[match(nm, d$name)], "sigv4")) {
      aws_note(NULL)
      shiny::showModal(.ai_settings_aws_dialog(ns, t, nm))
      return()
    }
    shiny::showModal(shiny::modalDialog(
      title = shiny::span(class = "fs-6 fw-bold", paste0(t("Put the key in the keyring"), " (tfl_ai_api_key_set)")),
      # (no spelling or completion help: a browser may send a field's text to a spelling service)
      htmltools::tagQuery(shiny::passwordInput(ns("key_value"), sprintf(t("The key or token of the connection %s"), nm),
                                               value = "", width = "100%"))$
        find("input")$addAttrs(spellcheck = "false", autocomplete = "new-password", autocorrect = "off",
                               autocapitalize = "off")$allTags(),
      shiny::div(class = "small text-muted",
                 sprintf(t("The key is not shown on the screen and is written to no file. It is saved only in the OS keyring (keyring: %s / %s)."),
                         .ai_api_keyring_service, nm)),
      footer = shiny::tagList(.btn(ns("key_cancel"), t("Cancel"), class = "btn-sm btn-outline-secondary"),
                              .btn(ns("key_save"), t("Save"), class = "btn-sm btn-primary")),
      easyClose = FALSE))
  })
  # the field emptied, then the dialog closed (after the page has the
  # empty value: the field is gone once the dialog is)
  key_close <- function() {
    .ai_settings_key_clear(session)
    session$onFlushed(function() shiny::removeModal(session), once = TRUE)
  }
  shiny::observeEvent(input$key_cancel, key_close())
  # the AWS keys of a sigv4 connection: three values, one set.  A temporary
  # key without its session token is not saved, said beside the field (the
  # dialog stays); any other failure as the key's
  aws_note <- shiny::reactiveVal(NULL)
  output$aws_note <- shiny::renderUI({
    if (!is.null(aws_note())) shiny::div(class = "small text-danger", role = "alert", aws_note())
  })
  shiny::observeEvent(input$aws_cancel, key_close())
  shiny::observeEvent(input$aws_save, {
    nm <- key_for()
    done <- tryCatch({
      .ai_api_key_store(nm, list(id = input$aws_id %||% "", secret = input$aws_secret %||% "",
                                 token = input$aws_token %||% ""))
      TRUE
    }, tflplanner_aws_token_needed = function(e) {
      aws_note(t("This is a temporary key (the access key ID starts with ASIA): the session token is needed too. Nothing was saved."))
      NULL
    }, error = fail)
    if (is.null(done)) return()
    key_close()
    if (isTRUE(done)) {
      notify(sprintf(t("AWS keys saved in the keyring: %s"), nm))
      said(said()[setdiff(names(said()), nm)])
      conns_ver(conns_ver() + 1L)
    }
  })
  shiny::observeEvent(input$key_save, {
    nm <- key_for()
    # (the value goes from the field to the keyring: no copy is kept, and
    # the message of a failure does not hold it)
    done <- tryCatch({
      .ai_api_key_store(nm, input$key_value %||% "")
      TRUE
    }, error = fail)
    key_close()
    if (isTRUE(done)) {
      notify(sprintf(t("Key saved in the keyring: %s"), nm))
      said(said()[setdiff(names(said()), nm)])
      conns_ver(conns_ver() + 1L)
    }
  })

  # -- the test (6-6-2-4, 6-6-2-4-1): a request only when clicked --------------
  shiny::observeEvent(input$conn_test, {
    nm <- sel()
    if (is.null(nm) || !nzchar(nm)) return()
    res <- tryCatch(tfl_ai_api_connection_test(nm), error = function(e) e)
    m <- said()
    if (inherits(res, "error")) {
      .ai_api_last_test_set(nm, error = res)
      m[[nm]] <- conditionMessage(res)
    } else {
      .ai_api_last_test_set(nm, result = res)
      m[nm] <- list(NULL)
    }
    said(m)
    conns_ver(conns_ver() + 1L)
  })
  output$conn_test_out <- shiny::renderUI({
    nm <- sel()
    d <- rows()
    if (is.null(nm) || !is.data.frame(d) || !nm %in% d$name) return(NULL)
    lt <- .ai_settings_last_test(.ai_api_settings_read()[[nm]]$last_test, d$where[d$name == nm])
    if (is.null(lt)) return(NULL)
    conn <- as.list(d[d$name == nm, ])
    shiny::span(.ai_settings_badge(lt$ok), " ", .ai_settings_test_words(lt, conn, conn$where, t, said()[[nm]]))
  })
  invisible(list(selected = sel, rows = rows))
}

# The keyring dialog's field emptied (its own function: the tests see it called)
.ai_settings_key_clear <- function(session) {
  for (id in c("key_value", .ai_settings_aws_fields)) shiny::updateTextInput(session, id, value = "")
}

# ---- the AWS keys' dialog (sigv4; 6-6-3-4-1) ---------------------------------
# Three password fields, and above them a box for the block the AWS access
# portal offers for copying.  The box has no id: it is no Shiny input, and
# its text never reaches the server.  The page's script (.ai_settings_aws_js)
# takes a paste before the browser draws it, finds the three values, fills
# the fields and leaves the box empty.  No spelling or completion help on
# any of them (a browser may send a plain field's text to a spelling service).
.ai_settings_aws_fields <- c("aws_id", "aws_secret", "aws_token")

.ai_settings_aws_dialog <- function(ns, t, nm) {
  off <- list(spellcheck = "false", autocomplete = "off", autocorrect = "off", autocapitalize = "off")
  field <- function(id, key, label) {
    shiny::div(
      class = "form-group shiny-input-container mb-2", style = "width: 100%;",
      shiny::tags$label(class = "control-label small mb-0", `for` = ns(id), label),
      do.call(shiny::tags$input, c(list(id = ns(id), type = "password", value = "",
                                        class = "shiny-input-password form-control form-control-sm",
                                        `data-aws` = key, `data-label` = label),
                                   utils::modifyList(off, list(autocomplete = "new-password")))))
  }
  shiny::modalDialog(
    title = shiny::span(class = "fs-6 fw-bold", paste0(t("Put the key in the keyring"), " (tfl_ai_api_key_set)")),
    shiny::div(
      class = "ai-aws-keys",
      shiny::div(class = "small mb-1", sprintf(t("The AWS keys of the connection %s"), nm)),
      shiny::div(class = "small text-muted mb-1",
                 t("Where to get them: the AWS access portal, your account, \"Access keys\", then copy option 1 or 2 and paste it here. The region is not taken from it.")),
      do.call(shiny::tags$textarea, c(list(
        class = "form-control form-control-sm ai-aws-paste", rows = 2,
        placeholder = t("Paste the copied block here: the three fields below are filled, and this box stays empty."),
        `aria-label` = t("Paste the copied block here: the three fields below are filled, and this box stays empty."),
        `data-miss` = t("Not in the pasted text: %s"), `data-none` = t("No AWS key was found in the pasted text.")), off)),
      shiny::div(class = "small text-danger ai-aws-miss mb-2", role = "status"),
      field("aws_id", "id", t("Access key ID (AWS_ACCESS_KEY_ID)")),
      field("aws_secret", "secret", t("Secret access key (AWS_SECRET_ACCESS_KEY)")),
      field("aws_token", "token", t("Session token (AWS_SESSION_TOKEN; temporary keys)")),
      shiny::uiOutput(ns("aws_note")),
      shiny::div(class = "small text-muted",
                 sprintf(t("The keys are not shown on the screen and are written to no file. They are saved only in the OS keyring (keyring: %s / %s), as one set that replaces the old one. Temporary keys expire: then put new ones in here."),
                         .ai_api_keyring_service, .ai_api_aws_entry(nm)))),
    footer = shiny::tagList(.btn(ns("aws_cancel"), t("Cancel"), class = "btn-sm btn-outline-secondary"),
                            .btn(ns("aws_save"), t("Save"), class = "btn-sm btn-primary")),
    easyClose = FALSE)
}

# The paste box's script, once in the page.  export / set / $Env: lines and
# the credentials-file form (any case, quotes, spaces, CRLF, a [profile] line).
.ai_settings_aws_js <- "
(function () {
  if (window.tflAwsPaste) return;
  window.tflAwsPaste = true;
  var find = {
    id: /aws_access_key_id\\s*=\\s*[\"']?([^\"'\\s;]+)/i,
    secret: /aws_secret_access_key\\s*=\\s*[\"']?([^\"'\\s;]+)/i,
    token: /aws_session_token\\s*=\\s*[\"']?([^\"'\\s;]+)/i
  };
  function fill(box, text) {
    var wrap = box.closest('.ai-aws-keys');
    if (!wrap) return;
    var miss = [], n = 0;
    Object.keys(find).forEach(function (k) {
      var f = wrap.querySelector('input[data-aws=\"' + k + '\"]');
      var m = find[k].exec(text);
      if (!f) return;
      if (m) {
        n += 1;
        f.value = m[1];
        f.dispatchEvent(new Event('input', { bubbles: true }));
        f.dispatchEvent(new Event('change', { bubbles: true }));
      } else {
        miss.push(f.getAttribute('data-label'));
      }
    });
    var note = wrap.querySelector('.ai-aws-miss');
    if (note) {
      note.textContent = n === 0 ? box.getAttribute('data-none') :
        (miss.length ? box.getAttribute('data-miss').replace('%s', miss.join(', ')) : '');
    }
  }
  function mine(el) { return el && el.classList && el.classList.contains('ai-aws-paste'); }
  document.addEventListener('paste', function (e) {
    if (!mine(e.target)) return;
    var cb = e.clipboardData || window.clipboardData;
    if (!cb) return;
    e.preventDefault();
    e.target.value = '';
    fill(e.target, cb.getData('text') || '');
  }, true);
  document.addEventListener('input', function (e) {
    if (!mine(e.target)) return;
    var text = e.target.value;
    e.target.value = '';
    if (text) fill(e.target, text);
  }, true);
})();
"
