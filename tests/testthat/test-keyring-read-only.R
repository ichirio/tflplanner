# An install that only reads the keys of another version (TFLPLANNER_KEYRING=read):
# nothing is written to or deleted from the keyring.  Made-up connection
# name and key, a made-up keyring (the OS functions of the keyring package
# replaced), no real one touched.

skip_if_not_installed("keyring")

local_made_up_ring <- function(env = parent.frame()) {
  ring <- new.env()
  ring$e <- list(`zz-made-up` = "sk-made-up-0000", `aws:zz-made-up` = "1\nid\nsecret\n1", `aws:zz-made-up:1` = "tok")
  ring$calls <- character()
  testthat::local_mocked_bindings(
    key_get = function(service, username, ...) {
      ring$calls <- c(ring$calls, paste("get", username))
      ring$e[[username]] %||% stop("no such entry")
    },
    key_set_with_value = function(service, username, password, ...) {
      ring$calls <- c(ring$calls, paste("set", username))
      ring$e[[username]] <- password
      invisible()
    },
    key_set = function(service, username, ...) {
      ring$calls <- c(ring$calls, paste("set", username))
      invisible()
    },
    key_delete = function(service, username, ...) {
      ring$calls <- c(ring$calls, paste("delete", username))
      ring$e[[username]] <- NULL
      invisible()
    },
    .package = "keyring", .env = env)
  testthat::local_mocked_bindings(.ai_api_keyring_ok = function() TRUE, .package = "tflplanner", .env = env)
  ring
}

test_that("read only: a key is never written or deleted, the keys are still read", {
  home <- local_home()
  ring <- local_made_up_ring()
  withr::local_envvar(TFLPLANNER_KEYRING = "read")
  tfl_ai_api_connection_save("zz-made-up", "other", endpoint = "https://example.invalid/v1/messages",
                             model = "made-up-model", auth = "x-api-key")
  # (reads work: the entry of the other version is found)
  expect_identical(.ai_api_keyring_get("zz-made-up"), "sk-made-up-0000")
  expect_identical(tfl_ai_api_key_where("zz-made-up"), "keyring")
  # (writing stops with the sentence; nothing is written)
  expect_error(.ai_api_keyring_set("zz-made-up", "sk-other"), "reads the keys of the other version", fixed = FALSE)
  expect_error(.ai_api_key_store("zz-made-up", "sk-other"), "reads the keys of the other version")
  expect_identical(ring$e[["zz-made-up"]], "sk-made-up-0000")
  # (a sign-in way changed: only the settings change, the entries stay)
  tfl_ai_api_connection_save("zz-made-up", "other", endpoint = "https://example.invalid/v1/messages",
                             model = "made-up-model", auth = "bearer")
  expect_identical(.ai_api_connection_get("zz-made-up")$auth, "bearer")
  expect_true(all(c("zz-made-up", "aws:zz-made-up", "aws:zz-made-up:1") %in% names(ring$e)))
  # (the connection deleted: gone from the settings, its entries stay)
  tfl_ai_api_connection_delete("zz-made-up")
  expect_false("zz-made-up" %in% names(.ai_api_settings_read()))
  expect_identical(sort(names(ring$e)), sort(c("zz-made-up", "aws:zz-made-up", "aws:zz-made-up:1")))
  expect_false(any(grepl("^(set|delete) ", ring$calls)))
})

test_that("not read only (the control): the same two actions do delete the entries", {
  home <- local_home()
  ring <- local_made_up_ring()
  withr::local_envvar(TFLPLANNER_KEYRING = "")
  tfl_ai_api_connection_save("zz-made-up", "other", endpoint = "https://example.invalid/v1/messages",
                             model = "made-up-model", auth = "x-api-key")
  tfl_ai_api_connection_delete("zz-made-up")
  expect_false("zz-made-up" %in% names(ring$e))
  expect_true(any(grepl("^delete ", ring$calls)))
})

test_that("the option does the same as the variable, and what a sending process takes over", {
  withr::local_envvar(TFLPLANNER_KEYRING = "")
  expect_false(.ai_api_keyring_read_only())
  withr::local_options(tflplanner.keyring = "read")
  expect_true(.ai_api_keyring_read_only())
  expect_identical(.ai_api_spawn_options()$tflplanner.keyring, "read")
  withr::local_options(tflplanner.keyring = NULL)
  withr::local_envvar(TFLPLANNER_KEYRING = "read")
  expect_true(.ai_api_keyring_read_only())
  # (the detached job is started with the environment as it is)
  p <- processx::run(file.path(R.home("bin"), "Rscript"),
                     c("--no-init-file", "--no-environ", "-e", "cat(Sys.getenv('TFLPLANNER_KEYRING'))"),
                     env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)))
  expect_identical(p$stdout, "read")
  expect_match(.error_view("This install reads the keys of the other version and does not write them; to change a key, use the other version.", function(x) paste0("JA:", x)), "^JA:")
})

test_that("read only: AWS keys say the same sentence as a bearer key, and no entry is touched", {
  home <- local_home()
  ring <- local_made_up_ring()
  ring$e[["aws:zz-aws"]] <- "1\nAKIAMADEUP0000\nmade-up-secret\n0"
  withr::local_envvar(TFLPLANNER_KEYRING = "read")
  tfl_ai_api_connection_save("zz-aws", "bedrock", model = "made-up-model", region = "us-east-1", auth = "sigv4")
  expect_identical(.ai_api_connection_get("zz-aws")$auth, "sigv4")
  before <- ring$e
  e <- expect_error(.ai_api_key_store("zz-aws", list(id = "AKIAMADEUP0001", secret = "made-up-secret-2")),
                    "reads the keys of the other version")
  expect_false(grepl("were not saved|gone too", conditionMessage(e)))
  expect_error(.ai_api_aws_set("zz-aws", "AKIAMADEUP0001", "made-up-secret-2"), "reads the keys of the other version")
  expect_identical(ring$e, before)
  expect_false(any(grepl("^(set|delete) ", ring$calls)))
})
