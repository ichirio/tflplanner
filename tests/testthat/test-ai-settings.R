# The AI tab's step "0 AI settings" (R/ai_settings_ui.R; spec 6-1-2, 6-6-2,
# 6-6-3): no real key, keyring or request -- the keyring and the transport
# are fakes.

# A home with three connections and a study naming `study_conn`; the
# keyring a fake (`ring`: its entries by name), the key variables unset.
local_settings <- function(study_conn = "my-api", ring_ok = TRUE, env = parent.frame()) {
  withr::local_options(tflplanner.home = withr::local_tempdir(.local_envir = env), .local_envir = env)
  withr::local_envvar(c(ANTHROPIC_API_KEY = NA, ANTHROPIC_AUTH_TOKEN = NA, AWS_BEARER_TOKEN_BEDROCK = NA,
                        AWS_ACCESS_KEY_ID = NA, AWS_SECRET_ACCESS_KEY = NA, AWS_SESSION_TOKEN = NA),
                      .local_envir = env)
  ring <- new.env()
  ring$stored <- list()
  ring$cleared <- 0L
  testthat::local_mocked_bindings(
    .ai_api_keyring_ok = function() ring_ok,
    .ai_api_keyring_get = function(name) ring$stored[[name]],
    .ai_api_keyring_set = function(name, value = NULL) {
      ring$stored[[name]] <- value %||% "prompted"
      invisible()
    },
    .ai_settings_key_clear = function(session) ring$cleared <- ring$cleared + 1L,
    .package = "tflplanner", .env = env)
  tfl_ai_api_connection_save("my-api", "anthropic")
  tfl_ai_api_connection_save("company-bedrock", "bedrock", region = "ap-northeast-1")
  tfl_ai_api_connection_save("bedrock-sigv4", "bedrock", region = "us-east-1", auth = "sigv4")
  d <- withr::local_tempdir(.local_envir = env)
  writeLines(c("study_id: X", if (!is.null(study_conn)) c("ai:", paste0("  connection: ", study_conn))),
             file.path(d, "study.yml"))
  ring$dir <- d
  ring
}

settings_server <- function(dir) {
  function(input, output, session) {
    ai_settings_server(input, output, session, path = function() dir, ver = function() 0L,
                       reload_now = function() TRUE, dirty = function() FALSE,
                       notify = function(...) NULL, t = identity)
  }
}

html_of <- function(x) as.character(x$html)

test_that("the list shows the saved connections, the study's marked, and where each key is, never a value", {
  ring <- local_settings()
  ring$stored[["my-api"]] <- "fake-ring-value"
  withr::local_envvar(AWS_BEARER_TOKEN_BEDROCK = "fake-env-value")
  shiny::testServer(settings_server(ring$dir), {
    h <- html_of(output$conn_list)
    for (n in c("my-api", "company-bedrock", "bedrock-sigv4")) expect_match(h, n, fixed = TRUE)
    expect_match(h, "This study", fixed = TRUE)
    expect_match(h, "Untested (untested)", fixed = TRUE)
    expect_match(h, "The keyring (keyring)", fixed = TRUE)
    expect_match(h, "Environment variable (env)", fixed = TRUE)
    expect_match(h, "AWS_BEARER_TOKEN_BEDROCK", fixed = TRUE)
    session$setInputs(conn_pick = "my-api")
    k <- html_of(output$conn_key)
    expect_match(k, "The keyring (keyring)", fixed = TRUE)
    session$setInputs(conn_pick = "company-bedrock")
    k <- c(k, html_of(output$conn_key))
    for (x in c(h, k)) expect_no_match(x, "fake-ring-value|fake-env-value")
  })
})

test_that("a connection is added and deleted through the form", {
  ring <- local_settings()
  shiny::testServer(settings_server(ring$dir), {
    session$setInputs(conn_add = 1L)
    session$setInputs(conn_name = "eu", conn_kind = "bedrock", conn_model = "", conn_endpoint = "",
                      conn_auth = "bearer", conn_region = "eu-west-1")
    session$setInputs(conn_save = 1L)
    d <- tfl_ai_api_connections()
    expect_identical(d$region[d$name == "eu"], "eu-west-1")
    expect_match(html_of(output$conn_list), "eu-west-1", fixed = TRUE)
    session$setInputs(conn_delete = 1L)
    session$setInputs(conn_delete_ok = 1L)
    expect_false("eu" %in% tfl_ai_api_connections()$name)
  })
})

# (shiny's mock session keeps the excluded names in its newer versions only;
# in 1.11.0, the oldest allowed, it takes none and answers none)
expect_bookmark_excluded <- function(session, ids) {
  probe <- shiny::MockShinySession$new()
  probe$setBookmarkExclude("a")
  if (identical(probe$getBookmarkExclude(), "a")) {
    expect_true(all(ids %in% session$getBookmarkExclude()))
  }
}

test_that("the keyring dialog stores the key through the one path and empties its field", {
  ring <- local_settings()
  shiny::testServer(settings_server(ring$dir), {
    expect_bookmark_excluded(session, "key_value")
    session$setInputs(conn_pick = "my-api")
    expect_match(html_of(output$conn_key), "Put the key in the keyring (tfl_ai_api_key_set)", fixed = TRUE)
    session$setInputs(key_open = 1L)
    session$setInputs(key_value = "fake-typed")
    session$setInputs(key_save = 1L)
    expect_identical(ring$stored[["my-api"]], "fake-typed")
    expect_identical(ring$cleared, 1L)
    expect_match(html_of(output$conn_key), "The keyring (keyring)", fixed = TRUE)
  })
  expect_no_match(paste(readLines(.ai_api_settings_file()), collapse = "\n"), "fake-typed")
  # the function keeps its own prompt (no value given) through the same path
  tfl_ai_api_key_set("company-bedrock")
  expect_identical(ring$stored[["company-bedrock"]], "prompted")
})

test_that("with no keyring package the button is off, saying why (sigv4 too)", {
  ring <- local_settings(ring_ok = FALSE)
  shiny::testServer(settings_server(ring$dir), {
    for (n in c("bedrock-sigv4", "my-api")) {
      session$setInputs(conn_pick = n)
      h <- html_of(output$conn_key)
      expect_match(h, "<button[^>]*(disabled[^>]*key_open|key_open[^>]*disabled)")
      expect_match(h, "The keyring package is not installed", fixed = TRUE)
      # (#1182: how to install it, in one line)
      expect_match(h, "install.packages(", fixed = TRUE)
    }
    session$setInputs(conn_pick = "bedrock-sigv4")
    expect_match(html_of(output$conn_key), "AWS_ACCESS_KEY_ID", fixed = TRUE)
  })
})

test_that("6-6-3-4-1: a sigv4 connection's dialog has three hidden fields and a paste box that is no input", {
  ring <- local_settings()
  h <- as.character(.ai_settings_aws_dialog(shiny::NS("ai"), function(x) x, "bedrock-sigv4"))
  # three password fields, no spelling or completion help
  expect_length(gregexpr("type=\"password\"", h)[[1L]], 3L)
  for (id in c("ai-aws_id", "ai-aws_secret", "ai-aws_token")) expect_match(h, paste0("id=\"", id, "\""), fixed = TRUE)
  expect_length(gregexpr("autocomplete=\"new-password\"", h)[[1L]], 3L)
  expect_length(gregexpr("spellcheck=\"false\"", h)[[1L]], 4L)
  # the paste box: a textarea with no id and no name, so Shiny has no input of it
  box <- regmatches(h, regexpr("<textarea[^>]*>", h))
  expect_match(box, "ai-aws-paste", fixed = TRUE)
  expect_no_match(box, "\\b(id|name)=")
  expect_match(box, "autocomplete=\"off\"", fixed = TRUE)
  expect_match(h, "AWS access portal", fixed = TRUE)
  # the script takes the paste before it is drawn and finds the three names in any case
  expect_match(.ai_settings_aws_js, "preventDefault", fixed = TRUE)
  expect_match(.ai_settings_aws_js, "aws_session_token", fixed = TRUE)
})

test_that("6-6-3-4-1: the dialog saves the three as one set through the one path, and empties its fields", {
  ring <- local_settings()
  ring$deleted <- character()
  testthat::local_mocked_bindings(.ai_api_keyring_delete = function(name) {
    ring$stored[[name]] <- NULL
    invisible()
  })
  k <- fake_aws(2500L)
  .ai_api_last_test_set("bedrock-sigv4", error = list(stage = "expired", status = 403L))
  shiny::testServer(settings_server(ring$dir), {
    expect_bookmark_excluded(session, c("aws_id", "aws_secret", "aws_token"))
    session$setInputs(conn_pick = "bedrock-sigv4")
    expect_match(html_of(output$conn_key), "key_open", fixed = TRUE)
    session$setInputs(key_open = 1L)
    # a temporary key without its token: said beside the field, nothing saved, the dialog stays
    session$setInputs(aws_id = k$id, aws_secret = k$secret, aws_token = "")
    session$setInputs(aws_save = 1L)
    expect_match(html_of(output$aws_note), "session token is needed too", fixed = TRUE)
    expect_length(ring$stored, 0L)
    expect_identical(ring$cleared, 0L)
    session$setInputs(aws_token = k$token)
    session$setInputs(aws_save = 2L)
    expect_identical(ring$cleared, 1L)
    expect_identical(.ai_api_secret("bedrock-sigv4"), list(value = k, where = "keyring"))
    h <- html_of(output$conn_key)
    expect_match(h, "The keyring (keyring)", fixed = TRUE)
    expect_no_match(h, "AWS_ACCESS_KEY_ID", fixed = TRUE)
    # the last test was the old keys': gone
    expect_null(.ai_api_settings_read()[["bedrock-sigv4"]]$last_test)
    for (v in c(k$id, k$secret, substr(k$token, 1L, 30L))) {
      expect_no_match(paste(html_of(output$conn_key), html_of(output$conn_list)), v, fixed = TRUE)
    }
  })
  txt <- paste(readLines(.ai_api_settings_file()), collapse = "\n")
  for (v in c(k$id, k$secret, substr(k$token, 1L, 30L))) expect_no_match(txt, v, fixed = TRUE)
})

test_that("6-6-2-4: a new key, or a saved change of the connection, empties its last test", {
  ring <- local_settings()
  res <- list(model = "claude-opus-5-5", seconds = 1.2, input_tokens = 12L, output_tokens = 4L)
  .ai_api_last_test_set("my-api", result = res)
  expect_true(.ai_api_settings_read()[["my-api"]]$last_test$ok)
  .ai_api_key_store("my-api", "fake-new-key")
  expect_null(.ai_api_settings_read()[["my-api"]]$last_test)
  # (the other connections keep theirs)
  .ai_api_last_test_set("company-bedrock", result = res)
  .ai_api_key_store("my-api", "fake-newer-key")
  expect_true(.ai_api_settings_read()[["company-bedrock"]]$last_test$ok)
  # a changed address, model, auth or region: saved again
  .ai_api_last_test_set("my-api", result = res)
  tfl_ai_api_connection_save("my-api", "anthropic", model = "claude-sonnet-5-5")
  expect_null(.ai_api_settings_read()[["my-api"]]$last_test)
})

test_that("the greyed default address has the typed region and model in place; none yet: <model>", {
  ep <- .ai_api_kinds$bedrock_runtime$endpoint
  expect_identical(.ai_settings_endpoint_hint(ep, "ap-northeast-1", "jp.anthropic.claude-sonnet-5-5"),
                   "https://bedrock-runtime.ap-northeast-1.amazonaws.com/model/jp.anthropic.claude-sonnet-5-5/invoke")
  expect_identical(.ai_settings_endpoint_hint(ep, "ap-northeast-1", ""),
                   "https://bedrock-runtime.ap-northeast-1.amazonaws.com/model/<model>/invoke")
  expect_identical(.ai_settings_endpoint_hint(ep, NULL, NULL), "https://bedrock-runtime.{region}.amazonaws.com/model/<model>/invoke")
  expect_identical(.ai_settings_endpoint_hint(NA_character_, "x", "y"), NA_character_)
  expect_match(.ai_settings_endpoint_hint(ep, "us-east-1", "arn:aws:bedrock:us-east-1:1:inference-profile/p"),
               "/model/arn%3Aaws%3Abedrock%3Aus-east-1%3A1%3Ainference-profile%2Fp/invoke", fixed = TRUE)
})

test_that("a new sigv4 connection saved: the form shows its auth and region, and a second save keeps auth, region and keys", {
  ring <- local_settings()
  testthat::local_mocked_bindings(.ai_api_keyring_delete = function(name) {
    ring$stored[[name]] <- NULL
    invisible()
  })
  k <- fake_aws(2500L)
  picked <- function(h) regmatches(h, regexpr("<option value=\"[a-z0-9]+\" selected", h))
  shiny::testServer(settings_server(ring$dir), {
    session$setInputs(conn_add = 1L)
    session$setInputs(conn_name = "sso", conn_kind = "bedrock_runtime", conn_model = "jp.anthropic.claude-sonet-5-5",
                      conn_endpoint = "")
    # a new connection's own fields: the kind's first auth, no region
    expect_match(picked(html_of(output$conn_auth_ui)), "bearer", fixed = TRUE)
    session$setInputs(conn_auth = "sigv4", conn_region = "ap-northeast-1")
    session$setInputs(conn_save = 1L)
    # the form is the saved connection's now: these two are drawn again with what the file has
    expect_match(picked(html_of(output$conn_auth_ui)), "sigv4", fixed = TRUE)
    expect_match(html_of(output$conn_region_ui), "value=\"ap-northeast-1\"", fixed = TRUE)
    session$setInputs(key_open = 1L)
    session$setInputs(aws_id = k$id, aws_secret = k$secret, aws_token = k$token)
    session$setInputs(aws_save = 1L)
    expect_identical(tfl_ai_api_key_where("sso"), "keyring")
    # the model corrected, saved again: nothing else changes
    session$setInputs(conn_model = "jp.anthropic.claude-sonnet-5-5")
    session$setInputs(conn_save = 2L)
    x <- .ai_api_connection_get("sso")
    expect_identical(x[c("model", "auth", "region")],
                     list(model = "jp.anthropic.claude-sonnet-5-5", auth = "sigv4", region = "ap-northeast-1"))
    expect_identical(.ai_api_secret("sso"), list(value = k, where = "keyring"))
    # another connection of the same kind picked: its own auth, not the one shown before
    tfl_ai_api_connection_save("other-rt", "bedrock_runtime", model = "jp.anthropic.claude-sonnet-5-5", region = "us-east-1")
    session$setInputs(conn_pick = "other-rt")
    expect_match(picked(html_of(output$conn_auth_ui)), "bearer", fixed = TRUE)
    expect_match(html_of(output$conn_region_ui), "value=\"us-east-1\"", fixed = TRUE)
  })
})

test_that("6-6-3-1-3: a save that changes the auth asks before the keys are deleted; cancelled, nothing changes", {
  ring <- local_settings()
  testthat::local_mocked_bindings(.ai_api_keyring_delete = function(name) {
    ring$stored[[name]] <- NULL
    invisible()
  })
  k <- fake_aws(900L)
  .ai_api_key_store("bedrock-sigv4", k)
  shiny::testServer(settings_server(ring$dir), {
    session$setInputs(conn_pick = "bedrock-sigv4")
    session$setInputs(conn_name = "bedrock-sigv4", conn_kind = "bedrock", conn_model = "", conn_endpoint = "",
                      conn_auth = "bearer", conn_region = "us-east-1")
    session$setInputs(conn_save = 1L)
    # asked, not saved: auth and keys as they were
    expect_identical(.ai_api_connection_get("bedrock-sigv4")$auth, "sigv4")
    expect_identical(.ai_api_secret("bedrock-sigv4"), list(value = k, where = "keyring"))
    # "save and delete the keys"
    session$setInputs(conn_save_ok = 1L)
    expect_identical(.ai_api_connection_get("bedrock-sigv4")$auth, "bearer")
    expect_length(ring$stored, 0L)
    # no key in the keyring: saved at once, nothing to ask
    session$setInputs(conn_auth = "sigv4")
    session$setInputs(conn_save = 2L)
    expect_identical(.ai_api_connection_get("bedrock-sigv4")$auth, "sigv4")
  })
  # from R: the deleted key is said
  .ai_api_key_store("bedrock-sigv4", k)
  expect_message(tfl_ai_api_connection_save("bedrock-sigv4", "bedrock", region = "us-east-1"),
                 "was deleted from the keyring")
  expect_silent(tfl_ai_api_connection_save("bedrock-sigv4", "bedrock", region = "us-east-1", auth = "sigv4"))
})

test_that("the form's errors are said in the app's language", {
  ja <- function(x) tr(x, "ja")
  for (m in c("A connection of kind \"bedrock\" needs its `region`.",
              "A connection of kind \"other\" needs its `endpoint`.",
              "A connection's name is letters, digits, '.', '_' and '-'.",
              "Type the key or token for the connection \"my-api\".")) {
    v <- .error_view(m, ja)
    expect_false(identical(v, m))
    expect_no_match(v, "A connection|Type the key")
  }
  expect_match(.error_view("A connection of kind \"bedrock\" needs its `region`.", ja), "\"bedrock\"", fixed = TRUE)
})

test_that("6-6-3-3: a send of a connection with no key says so in the app's language and names the button", {
  ring <- local_settings()
  withr::local_envvar(AWS_ACCESS_KEY_ID = NA, AWS_SECRET_ACCESS_KEY = NA, AWS_SESSION_TOKEN = NA)
  e <- tryCatch(.ai_api_fail_no_key(.ai_api_connection_get("bedrock-sigv4")), error = function(e) e)
  # (R's own words stay for R)
  expect_match(conditionMessage(e), "tfl_ai_api_key_set", fixed = TRUE)
  en <- .error_text(e, function(x) tr(x, "en"))
  expect_match(en, "no key (connection bedrock-sigv4). Nothing was sent.", fixed = TRUE)
  expect_match(en, "\"Put the key in the keyring\"", fixed = TRUE)
  ja <- .error_text(e, function(x) tr(x, "ja"))
  expect_match(ja, "止まった所: キーが無い", fixed = TRUE)
  expect_match(ja, "「キーを鍵の保管所に入れる」", fixed = TRUE)
  expect_false(grepl("tfl_ai_api_key_set|AWS_", ja))
})

test_that("6-6-3-4: a kept OK is not shown while the connection has no key; an error is, and with a key the OK too", {
  ring <- local_settings()
  withr::local_envvar(AWS_ACCESS_KEY_ID = NA, AWS_SECRET_ACCESS_KEY = NA, AWS_SESSION_TOKEN = NA)
  ok <- list(ok = TRUE, at = "2026-12-24 21:11", model = "m", input_tokens = 1L, output_tokens = 1L)
  set <- function(lt) {
    cs <- .ai_api_settings_read()
    cs[["bedrock-sigv4"]]$last_test <- lt
    .ai_api_settings_write(cs)
  }
  list_of <- function() {
    h <- NULL
    shiny::testServer(settings_server(ring$dir), {
      session$setInputs(conn_pick = "bedrock-sigv4")
      h <<- c(html_of(output$conn_list), paste(html_of(output$conn_test_out), collapse = ""))
    })
    h
  }
  set(ok)
  expect_no_match(list_of(), "12-24 21:11", fixed = TRUE)
  set(list(ok = FALSE, stage = "no_key", at = "2026-12-24 21:12"))
  expect_match(list_of(), "12-24 21:12", fixed = TRUE)
  set(ok)
  withr::local_envvar(AWS_ACCESS_KEY_ID = "AKIDFICTIONAL", AWS_SECRET_ACCESS_KEY = "fictional-secret")
  expect_match(list_of(), "12-24 21:11", fixed = TRUE)
})
