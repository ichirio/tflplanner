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
    expect_match(h, "The keyring is not used (sigv4)", fixed = TRUE)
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

test_that("the keyring dialog stores the key through the one path and empties its field", {
  ring <- local_settings()
  shiny::testServer(settings_server(ring$dir), {
    expect_true("key_value" %in% session$getBookmarkExclude())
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

test_that("sigv4 has no keyring button; with no keyring package the button is off, saying why", {
  ring <- local_settings(ring_ok = FALSE)
  shiny::testServer(settings_server(ring$dir), {
    session$setInputs(conn_pick = "bedrock-sigv4")
    h <- html_of(output$conn_key)
    expect_no_match(h, "key_open", fixed = TRUE)
    expect_match(h, "AWS_ACCESS_KEY_ID", fixed = TRUE)
    expect_match(h, "The keyring is not used (sigv4)", fixed = TRUE)
    session$setInputs(conn_pick = "my-api")
    h <- html_of(output$conn_key)
    expect_match(h, "<button[^>]*(disabled[^>]*key_open|key_open[^>]*disabled)")
    expect_match(h, "The keyring package is not installed", fixed = TRUE)
    # (#1182: how to install it, in one line)
    expect_match(h, "install.packages(", fixed = TRUE)
  })
})

test_that("Try the connection shows OK or where it stopped, and the last result is kept", {
  ring <- local_settings()
  ring$stored[["my-api"]] <- "fake-ring-value"
  withr::local_options(tflplanner.ai_api_transport = function(conn, body) {
    list(status = 200L, body = list(model = "claude-opus-5-5", content = list(list(type = "text", text = "OK")),
                                    usage = list(input_tokens = 12L, output_tokens = 4L)))
  })
  shiny::testServer(settings_server(ring$dir), {
    session$setInputs(conn_pick = "my-api")
    session$setInputs(conn_test = 1L)
    h <- html_of(output$conn_test_out)
    expect_match(h, ">OK<", fixed = TRUE)
    expect_match(h, "model claude-opus-5-5", fixed = TRUE)
    expect_match(h, "tokens 12 / 4", fixed = TRUE)
  })
  expect_true(.ai_api_last_test("my-api")$ok)
  withr::local_options(tflplanner.ai_api_transport = function(conn, body) {
    list(status = 403L, body = list(message = "Forbidden"))
  })
  shiny::testServer(settings_server(ring$dir), {
    session$setInputs(conn_pick = "my-api")
    session$setInputs(conn_test = 1L)
    h <- html_of(output$conn_test_out)
    expect_match(h, ">ERROR<", fixed = TRUE)
    expect_match(h, "Stopped at: auth refused (HTTP 403).", fixed = TRUE)
    expect_no_match(h, "fake-ring-value", fixed = TRUE)
  })
  lt <- .ai_api_last_test("my-api")
  expect_false(lt$ok)
  expect_identical(lt$stage, "auth")
  # (a later session shows it from the settings file)
  shiny::testServer(settings_server(ring$dir), {
    expect_match(html_of(output$conn_list), ">ERROR<", fixed = TRUE)
  })
  expect_no_match(paste(readLines(.ai_api_settings_file()), collapse = "\n"), "fake-ring-value|Forbidden")
})

test_that("the study's connection chosen is written into study.yml", {
  ring <- local_settings(study_conn = NULL)
  shiny::testServer(settings_server(ring$dir), {
    session$setInputs(conn_study = "company-bedrock")
  })
  y <- yaml::read_yaml(file.path(ring$dir, "study.yml"))
  expect_identical(y$ai$connection, "company-bedrock")
  expect_identical(y$study_id, "X")
})

test_that("a study naming a connection that is not there says to choose again", {
  ring <- local_settings(study_conn = "gone")
  shiny::testServer(settings_server(ring$dir), {
    expect_match(html_of(output$conn_study_note), "study.yml's connection \"gone\" is not among your connections",
                 fixed = TRUE)
  })
})

test_that("the step's texts have their Japanese, and the step comes first in the tab", {
  st <- .strings()
  f <- test_path("..", "..", "R", "ai_settings_ui.R")
  if (file.exists(f)) {
    code <- readLines(f, encoding = "UTF-8", warn = FALSE)
    lits <- unlist(regmatches(code, gregexpr('\\bt\\("((?:[^"\\\\]|\\\\.)*)"\\)', code, perl = TRUE)))
    lits <- unique(eval(parse(text = paste0("c(", paste(sub("^t", "", lits), collapse = ","), ")"))))
    expect_identical(setdiff(lits, st$en), character(0))
  }
  html <- as.character(ai_ui("ai", "ja"))
  expect_match(html, "0 AI の設定", fixed = TRUE)
  expect_lt(regexpr("data-value=\"settings\"", html), regexpr("data-value=\"prepare\"", html))
})

test_that("#1185: on load the study's connection, else the only one, is selected", {
  expect_identical(.ai_settings_first(c("a", "b"), "b"), "b")
  expect_identical(.ai_settings_first("a", NA), "a")
  expect_identical(.ai_settings_first("a", "gone"), "a")
  expect_null(.ai_settings_first(c("a", "b"), NA))
  expect_null(.ai_settings_first(character(), NA))
})

test_that("6-6-2-1: the kind list tells the two Bedrock entrances apart by the words in their address", {
  ch <- names(.ai_settings_kind_choices(identity))
  expect_true(all(c("Amazon Bedrock, bedrock-mantle (bedrock)", "Amazon Bedrock, bedrock-runtime (bedrock_runtime)") %in% ch))
})

test_that("6-6-2-4: a new key, or a saved change of the connection, empties its last test", {
  ring <- local_settings()
  res <- list(model = "claude-opus-5-5", seconds = 1.2, input_tokens = 12L, output_tokens = 4L)
  .ai_api_last_test_set("my-api", result = res)
  expect_true(.ai_api_last_test("my-api")$ok)
  .ai_api_key_store("my-api", "fake-new-key")
  expect_null(.ai_api_last_test("my-api"))
  # (the other connections keep theirs)
  .ai_api_last_test_set("company-bedrock", result = res)
  .ai_api_key_store("my-api", "fake-newer-key")
  expect_true(.ai_api_last_test("company-bedrock")$ok)
  # a changed address, model, auth or region: saved again
  .ai_api_last_test_set("my-api", result = res)
  tfl_ai_api_connection_save("my-api", "anthropic", model = "claude-sonnet-5-5")
  expect_null(.ai_api_last_test("my-api"))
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
