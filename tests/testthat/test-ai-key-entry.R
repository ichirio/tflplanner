# The API key typed on screen 0 (R/ai_store.R's secret store, R/ai_connect_ui.R):
# kept by the OS key store (keyring) alone, never in a file or on the screen.
# A fake key store stands in for keyring: no real key, no OS store touched.

# A fake keyring: the four calls .ai_secret_pc() uses, its entries in `e`
fake_ring <- function() {
  e <- new.env(parent = emptyenv())
  e$kv <- list()
  list(e = e,
       ring = list(names = function() names(e$kv),
                   get = function(ref) e$kv[[ref]],
                   set = function(ref, value) e$kv[[ref]] <- value,
                   delete = function(ref) e$kv[[ref]] <- NULL))
}

# (a made-up value, shaped like a key so the file stores' guard would see it)
not_a_key <- "sk-ant-test-NOT-A-REAL-KEY-0123456789"

test_that("with keyring the key goes to the key store; the status says where, never what", {
  f <- fake_ring()
  s <- .ai_secret_pc(ring = f$ring)
  withr::local_envvar(TFLP_TEST_KEY_VAR = NA)
  expect_identical(s$kind, "keyring")
  expect_true(s$can_set)
  expect_identical(s$where("TFLP_TEST_KEY_VAR"), "none")
  expect_false(s$has("TFLP_TEST_KEY_VAR"))
  s$set("TFLP_TEST_KEY_VAR", not_a_key)
  expect_identical(s$where("TFLP_TEST_KEY_VAR"), "keyring")
  expect_identical(s$get("TFLP_TEST_KEY_VAR"), not_a_key)
  # the environment variable is the fallback, the key store first
  withr::local_envvar(TFLP_TEST_KEY_VAR = "from-env")
  expect_identical(s$get("TFLP_TEST_KEY_VAR"), not_a_key)
  s$delete("TFLP_TEST_KEY_VAR")
  expect_null(f$e$kv$TFLP_TEST_KEY_VAR)
  expect_identical(s$where("TFLP_TEST_KEY_VAR"), "env")
  expect_identical(s$get("TFLP_TEST_KEY_VAR"), "from-env")
  # a key is one line of text with a name
  expect_error(s$set("TFLP_TEST_KEY_VAR", ""), "one line")
  expect_error(s$set("TFLP_TEST_KEY_VAR", "a\nb"), "one line")
  expect_error(s$set("", "abc"), "key name")
  # a key store that cannot be listed: no key there, no error
  bad <- f$ring
  bad$names <- function() stop("locked")
  expect_identical(.ai_secret_pc(ring = bad)$where("TFLP_TEST_KEY_VAR"), "env")
})

test_that("without keyring the key is the environment variable's; the app cannot set it", {
  s <- .ai_secret_pc(ring = NULL)
  expect_identical(s$kind, "env")
  expect_false(s$can_set)
  withr::local_envvar(TFLP_TEST_KEY_VAR = NA)
  expect_identical(s$where("TFLP_TEST_KEY_VAR"), "none")
  withr::local_envvar(TFLP_TEST_KEY_VAR = "x")
  expect_identical(s$where("TFLP_TEST_KEY_VAR"), "env")
  expect_error(s$set("TFLP_TEST_KEY_VAR", "y"), "outside the app")
})

test_that("the mock keeps a saved key's name only, and reads nothing", {
  s <- .ai_secret_mock(found = "ENV_ONE", ring = TRUE)
  expect_true(s$can_set)
  expect_identical(s$where("ANTHROPIC_API_KEY"), "none")
  expect_identical(s$where("ENV_ONE"), "env")
  s$set("ANTHROPIC_API_KEY", not_a_key)
  expect_identical(s$where("ANTHROPIC_API_KEY"), "keyring")
  expect_false(any(grepl(not_a_key, unlist(as.list(environment(s$set)$kept)), fixed = TRUE)))
  expect_error(s$get("ANTHROPIC_API_KEY"), "nothing")
  s$delete("ANTHROPIC_API_KEY")
  expect_identical(s$where("ANTHROPIC_API_KEY"), "none")
  s2 <- .ai_secret_mock(found = character(), ring = FALSE)
  expect_false(s2$can_set)
  expect_error(s2$set("ANTHROPIC_API_KEY", "x"), "outside the app")
})

# -- screen 0 (shiny::testServer on the connections' part) -------------------

key_screen <- function(secret, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  study <- file.path(d, "study")
  dir.create(study)
  writeLines("study_id: X", file.path(study, "study.yml"))
  st <- list(secret = secret,
             person = .ai_person_file(file.path(d, "person", "ai-connections.yml")),
             study = .ai_study_yml(), company = list(kind = "none", get = function(key) NULL))
  withr::local_options(tflplanner.ai_stores = st, tflplanner.ai_mock = FALSE, .local_envir = env)
  c1 <- modifyList(.ai_conn_new("Anthropic API", "anthropic"), list(key_env = "TFLP_TEST_KEY_VAR"))
  .ai_conns_write(list(c1), st)
  st$study$set(study, "connection", "Anthropic API")
  notes <- new.env()
  notes$said <- character()
  server <- function(input, output, session) {
    ai_connect_server(input, output, session, path = shiny::reactive(study),
                      requests = shiny::reactive(NULL), collected = shiny::reactive(NULL),
                      act = function(...) "", notify = function(msg, ...) notes$said <- c(notes$said, msg),
                      t = identity, lang = "en")
  }
  list(dir = d, study = study, server = server, notes = notes)
}

# every file under a folder, searched for a text (as bytes)
files_with <- function(dir, text) {
  f <- list.files(dir, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  Filter(function(x) {
    b <- readBin(x, "raw", file.size(x))
    length(grepRaw(text, b, fixed = TRUE)) > 0L
  }, f)
}

test_that("screen 0: Save puts the key in the key store, clears the field, writes no file; Delete takes it out", {
  withr::local_envvar(TFLP_TEST_KEY_VAR = NA)
  f <- fake_ring()
  k <- key_screen(.ai_secret_pc(ring = f$ring))
  shiny::testServer(k$server, {
    session$flushReact()
    form <- output$conn_form$html
    expect_match(form, "API key (keyring)", fixed = TRUE)
    expect_match(form, "type=\"password\"", fixed = TRUE)
    expect_match(output$key_status$html, "Key: none", fixed = TRUE)
    # Save with nothing typed: nothing kept
    session$setInputs(c_key_env = "TFLP_TEST_KEY_VAR", c_key = "", key_save = 1)
    expect_length(f$e$kv, 0L)
    expect_match(tail(k$notes$said, 1L), "Type the key first", fixed = TRUE)
    session$setInputs(c_key = not_a_key, key_save = 2)
    expect_identical(f$e$kv$TFLP_TEST_KEY_VAR, not_a_key)
    expect_match(output$key_status$html, "Key: in the OS key store", fixed = TRUE)
    # never on the screen or in a message
    expect_false(grepl(not_a_key, output$key_status$html, fixed = TRUE))
    expect_false(grepl(not_a_key, output$conn_form$html, fixed = TRUE))
    expect_false(any(grepl(not_a_key, k$notes$said, fixed = TRUE)))
    expect_match(tail(k$notes$said, 1L), "TFLP_TEST_KEY_VAR", fixed = TRUE)
    # the connection saved too: still no key in any file
    session$setInputs(c_name = "Anthropic API", c_auth = "api_key", conn_save = 1)
    expect_length(files_with(k$dir, not_a_key), 0L)
    expect_true(file.exists(file.path(k$dir, "person", "ai-connections.yml")))
    # Delete: out of the key store; the environment variable still counts
    session$setInputs(key_delete = 1)
    expect_null(f$e$kv$TFLP_TEST_KEY_VAR)
    expect_match(output$key_status$html, "Key: none", fixed = TRUE)
    withr::local_envvar(TFLP_TEST_KEY_VAR = "from-env")
    session$setInputs(key_delete = 2)
    expect_match(output$key_status$html, "Key: in the environment variable", fixed = TRUE)
  })
  # and nothing under the person's settings or the study, after all of it
  expect_length(files_with(k$dir, not_a_key), 0L)
})

test_that("screen 0: Save clears the password field", {
  withr::local_envvar(TFLP_TEST_KEY_VAR = NA)
  f <- fake_ring()
  k <- key_screen(.ai_secret_pc(ring = f$ring))
  sent <- list()
  shiny::testServer(k$server, {
    session$flushReact()
    real <- session$sendInputMessage
    session$sendInputMessage <- function(id, message) {
      sent[[length(sent) + 1L]] <<- list(id = id, message = message)
      real(id, message)
    }
    session$setInputs(c_key_env = "TFLP_TEST_KEY_VAR", c_key = not_a_key, key_save = 1)
  })
  cleared <- Filter(function(m) identical(m$id, "c_key"), sent)
  expect_length(cleared, 1L)
  expect_identical(cleared[[1]]$message$value, "")
})

test_that("screen 0 without keyring: no key field, a note on the environment variable", {
  withr::local_envvar(TFLP_TEST_KEY_VAR = NA)
  k <- key_screen(.ai_secret_pc(ring = NULL))
  shiny::testServer(k$server, {
    session$flushReact()
    form <- output$conn_form$html
    expect_false(grepl("type=\"password\"", form, fixed = TRUE))
    expect_match(form, "The keyring package is not installed", fixed = TRUE)
    expect_match(output$key_status$html, "Key: none", fixed = TRUE)
  })
})

test_that("Try the connection reads the key the store keeps (mock: its status only)", {
  s <- .ai_secret_mock(found = character(), ring = TRUE)
  k <- key_screen(s)
  withr::local_options(tflplanner.ai_mock = TRUE)
  shiny::testServer(k$server, {
    session$flushReact()
    session$setInputs(c_key_env = "TFLP_TEST_KEY_VAR", c_auth = "api_key", conn_test = 1)
    expect_match(output$conn_result$html, "Stopped: no key", fixed = TRUE)
    session$setInputs(c_key = not_a_key, key_save = 1)
    session$setInputs(conn_test = 2)
    expect_match(output$conn_result$html, "Connected (mock)", fixed = TRUE)
  })
})
