# ============================================================================
#  The settings' places (AI screens draft 2026-12-01, section 6.2)
# ----------------------------------------------------------------------------
#  Four stores behind one entrance, .ai_stores():
#    secret   keys and tokens: the OS key store (the keyring package, when
#             installed), else an environment variable named by the
#             connection.  Never in a file, on the screen, or in a log.
#    person   a person's settings (the AI connections): a YAML file in R's
#             user config folder (tools::R_user_dir("tflplanner", "config")).
#    study    the study's own (study.yml's ai: connection): handed on with it.
#    company  the company standards (the connections a company allows):
#             read only here.
#  Each store is a list of functions.  A server version swaps the backends
#  (options(tflplanner.ai_stores = <a list of the four>)); the screens call
#  only this entrance.  Mock mode (.ai_mock_on()): the secret store answers
#  from a mock and reads nothing.
# ============================================================================

# The four stores in use
.ai_stores <- function() {
  s <- getOption("tflplanner.ai_stores")
  if (is.list(s) && all(c("secret", "person", "study", "company") %in% names(s))) return(s)
  list(secret = if (.ai_mock_on()) .ai_secret_mock() else .ai_secret_pc(),
       person = .ai_person_file(),
       study = .ai_study_yml(),
       company = .ai_company_file())
}

# A field name that holds a secret: never written by the person store
.ai_secret_fields <- c("key", "api_key", "token", "secret", "password", "access_key", "secret_key",
                       "session_token", "authorization")

# A value that looks like a key or token (an Anthropic key, an AWS access
# key, a bearer token): refused by every file store
.ai_secret_like <- function(v) {
  v <- unlist(v, use.names = FALSE)
  v <- v[is.character(v)]
  any(grepl("^(sk-ant-|sk-|AKIA|ASIA|Bearer |ya29\\.|eyJ)", v))
}

# -- secret ------------------------------------------------------------------
# list(kind, can_set, where(ref), has(ref), get(ref), set(ref, value),
# delete(ref)); `ref` a connection's key_env (the variable's name, and the key
# store's entry under the service "tflplanner").  where() tells only where a
# key is ("keyring", "env" or "none"), has() whether there is one; get() is
# for the sender alone.  can_set: whether the app can keep a key (keyring).

# The PC's: keyring when installed (Suggests), else the environment variable.
# `ring` the key store's four calls (the tests give a fake one); NULL without
# keyring.
.ai_secret_pc <- function(ring = .ai_keyring_os()) {
  if (is.null(ring)) {
    return(list(kind = "env", can_set = FALSE,
                where = function(ref) if (nzchar(Sys.getenv(ref))) "env" else "none",
                has = function(ref) nzchar(Sys.getenv(ref)),
                get = function(ref) Sys.getenv(ref),
                set = function(ref, value) {
                  stop("Without the keyring package a key is set outside the app, as the environment variable ",
                       ref, ".", call. = FALSE)
                },
                delete = function(ref) invisible()))
  }
  in_ring <- function(ref) isTRUE(ref %in% tryCatch(ring$names(), error = function(e) character()))
  where <- function(ref) if (in_ring(ref)) "keyring" else if (nzchar(Sys.getenv(ref))) "env" else "none"
  list(kind = "keyring", can_set = TRUE,
       where = where,
       has = function(ref) where(ref) != "none",
       get = function(ref) if (in_ring(ref)) ring$get(ref) else Sys.getenv(ref),
       set = function(ref, value) {
         .ai_key_check(ref, value)
         ring$set(ref, value)
         invisible(TRUE)
       },
       delete = function(ref) {
         if (in_ring(ref)) ring$delete(ref)
         invisible(TRUE)
       })
}

# The OS key store through keyring (service "tflplanner"), NULL without it.
# Only the entries' names are listed; a value is read by the sender alone.
.ai_keyring_os <- function(svc = "tflplanner") {
  if (!requireNamespace("keyring", quietly = TRUE)) return(NULL)
  list(names = function() {
         k <- keyring::key_list(service = svc)
         if (is.data.frame(k)) k$username else character()
       },
       get = function(ref) keyring::key_get(svc, ref),
       set = function(ref, value) keyring::key_set_with_value(svc, ref, value),
       delete = function(ref) keyring::key_delete(svc, ref))
}

# A key to keep: a name and one line of text
.ai_key_check <- function(ref, value) {
  if (!is.character(ref) || length(ref) != 1L || !nzchar(ref)) {
    stop("A key needs the connection's key name (key_env).", call. = FALSE)
  }
  if (!is.character(value) || length(value) != 1L || is.na(value) || !nzchar(value) ||
      grepl("[\r\n]", value)) {
    stop("A key is one line of text.", call. = FALSE)
  }
  invisible(TRUE)
}

# The prototype's: answers from a list of names, holds no value, never reads
# the environment or the OS key store.  `found` the names an environment
# variable "has"; `ring` whether keyring is "installed".  A key "saved" keeps
# only its name, for the session.
.ai_secret_mock <- function(found = getOption("tflplanner.ai_mock_keys", c("ANTHROPIC_API_KEY")),
                            ring = getOption("tflplanner.ai_mock_keyring", TRUE)) {
  kept <- new.env(parent = emptyenv())
  kept$names <- character()
  where <- function(ref) {
    if (isTRUE(ring) && isTRUE(ref %in% kept$names)) "keyring" else if (isTRUE(ref %in% found)) "env" else "none"
  }
  list(kind = "mock", can_set = isTRUE(ring),
       where = where,
       has = function(ref) where(ref) != "none",
       get = function(ref) stop("The prototype sends nothing: no key is read.", call. = FALSE),
       set = function(ref, value) {
         if (!isTRUE(ring)) stop("Without the keyring package a key is set outside the app.", call. = FALSE)
         .ai_key_check(ref, value)
         kept$names <- union(kept$names, ref)
         invisible(TRUE)
       },
       delete = function(ref) {
         kept$names <- setdiff(kept$names, ref)
         invisible(TRUE)
       })
}

# -- person ------------------------------------------------------------------
# list(kind, where(), get(key), set(key, value)): one YAML file, a key a top
# entry ("connections").

.ai_person_path <- function() file.path(tools::R_user_dir("tflplanner", "config"), "ai-connections.yml")

.ai_person_file <- function(path = .ai_person_path()) {
  list(kind = "file",
       where = function() path,
       get = function(key) {
         if (!file.exists(path)) return(NULL)
         y <- tryCatch(yaml::read_yaml(path), error = function(e) NULL)
         y[[key]]
       },
       set = function(key, value) {
         value <- .ai_strip_secrets(value)
         if (.ai_secret_like(value)) stop("A key or token is never written into a file.", call. = FALSE)
         y <- if (file.exists(path)) tryCatch(yaml::read_yaml(path), error = function(e) list()) else list()
         if (!is.list(y)) y <- list()
         y[[key]] <- value
         dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
         yaml::write_yaml(y, path)
         invisible(TRUE)
       })
}

# The fields of a secret dropped, at any depth
.ai_strip_secrets <- function(x) {
  if (!is.list(x)) return(x)
  if (!is.null(names(x))) x <- x[!tolower(names(x)) %in% .ai_secret_fields]
  lapply(x, .ai_strip_secrets)
}

# -- study ---------------------------------------------------------------------
# list(kind, get(dir, key), set(dir, key, value)): study.yml's ai: block, every
# other line of the file kept (.yml_set_key())

# PROTOTYPE: tflspec's study.yml keys (spec-keys-v2) do not take
# `ai: connection` yet -- written there, the study opens with an error.  Until
# tflspec takes it, the study's choice is kept in the study's
# ai/connection.yml (handed on with the study, as study.yml is); the store's
# shape stays, so moving it into study.yml changes only this function.
.ai_study_yml <- function() {
  file_of <- function(dir) file.path(dir, "ai", "connection.yml")
  list(kind = "ai/connection.yml",
       get = function(dir, key) {
         f <- file_of(dir)
         if (!file.exists(f)) return(NULL)
         y <- tryCatch(yaml::read_yaml(f), error = function(e) NULL)
         if (is.list(y)) y[[key]] else NULL
       },
       set = function(dir, key, value) {
         if (.ai_secret_like(value)) stop("A key or token is never written into a file.", call. = FALSE)
         f <- file_of(dir)
         y <- if (file.exists(f)) tryCatch(yaml::read_yaml(f), error = function(e) list()) else list()
         if (!is.list(y)) y <- list()
         y[[key]] <- value
         dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
         yaml::write_yaml(y, f)
         invisible(TRUE)
       })
}

# -- company -------------------------------------------------------------------
# list(kind, get(key)): the company standards' ai-connections.yml (the
# connections allowed); read only

.ai_company_file <- function() {
  list(kind = "file",
       get = function(key) {
         d <- tryCatch(dirname(.standards_file(tflplanner_home())), error = function(e) NULL)
         f <- if (is.character(d) && length(d) == 1L) file.path(d, "ai-connections.yml")
         if (is.null(f) || !file.exists(f)) return(NULL)
         y <- tryCatch(yaml::read_yaml(f), error = function(e) NULL)
         y[[key]]
       })
}
