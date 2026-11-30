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
#  only this entrance.  Prototype: the secret store answers from a mock
#  unless options(tflplanner.ai_secret = "pc").
# ============================================================================

# The four stores in use
.ai_stores <- function() {
  s <- getOption("tflplanner.ai_stores")
  if (is.list(s) && all(c("secret", "person", "study", "company") %in% names(s))) return(s)
  list(secret = if (identical(getOption("tflplanner.ai_secret"), "pc")) .ai_secret_pc() else .ai_secret_mock(),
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
# list(kind, has(ref), get(ref), set(ref, value), delete(ref)); `ref` a
# connection's key_env (the variable's name, or the key store's entry).
# has() tells only whether there is one; get() is for the sender alone.

# The PC's: keyring when installed (Suggests), else the environment variable
.ai_secret_pc <- function() {
  if (requireNamespace("keyring", quietly = TRUE)) {
    svc <- "tflplanner"
    in_ring <- function(ref) {
      k <- tryCatch(keyring::key_list(service = svc), error = function(e) NULL)
      is.data.frame(k) && ref %in% k$username
    }
    list(kind = "keyring",
         has = function(ref) in_ring(ref) || nzchar(Sys.getenv(ref)),
         get = function(ref) if (in_ring(ref)) keyring::key_get(svc, ref) else Sys.getenv(ref),
         set = function(ref, value) keyring::key_set_with_value(svc, ref, value),
         delete = function(ref) if (in_ring(ref)) keyring::key_delete(svc, ref))
  } else {
    list(kind = "env",
         has = function(ref) nzchar(Sys.getenv(ref)),
         get = function(ref) Sys.getenv(ref),
         set = function(ref, value) {
           stop("Without the keyring package a key is set outside the app, as the environment variable ",
                ref, ".", call. = FALSE)
         },
         delete = function(ref) invisible())
  }
}

# The prototype's: answers from a list of names, holds no value, never reads
# the environment
.ai_secret_mock <- function(found = getOption("tflplanner.ai_mock_keys", c("ANTHROPIC_API_KEY"))) {
  list(kind = "mock",
       has = function(ref) isTRUE(ref %in% found),
       get = function(ref) stop("The prototype sends nothing: no key is read.", call. = FALSE),
       set = function(ref, value) invisible(),
       delete = function(ref) invisible())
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
