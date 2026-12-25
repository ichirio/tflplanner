# ============================================================================
#  The AI API's connections (spec 6-6-2, 6-6-3): where a request goes, and
#  where its key is
# ============================================================================
#
#  A connection is a name for one way to reach Claude: its kind (the
#  Anthropic API, Amazon Bedrock, ...), its endpoint, its auth method, its
#  model and its region.  The person's connections are kept in one YAML
#  file in the tflplanner home, `ai_connections.yml` (beside config.yml, the
#  person's other settings).  The file holds no secret (6-6-3-3).
#
#  A key or token is read from the OS keyring (the keyring package, in
#  Suggests: service "tflplanner-ai", user name the connection's name),
#  else from the environment variable of the connection's kind (6-6-3-1,
#  6-6-3-2).  Only the transport (R/ai_api_transport.R) gets the value;
#  everything else gets where it came from: "keyring", "env" or "none".
#
#  The policy (spec 6-6): the settings and the secrets are read and
#  written through one entry point each -- .ai_api_settings_read() /
#  .ai_api_settings_write() and .ai_api_secret() -- so a server version
#  swaps their insides and nothing else.
#
#  Endpoints, headers and auth come from the claude-api reference
#  (shared/claude-platform-on-aws.md, shared/model-migration.md "Amazon
#  Bedrock model IDs", curl/examples.md, php/claude-api/README.md for
#  Foundry).  Only "anthropic" is to be run against the live API; every
#  other kind is "untested" (the list's column and the docs).

.ai_api_keyring_service <- "tflplanner-ai"

# The kinds (6-6-2-1).  endpoint: the URL a request is POSTed to ("{region}"
# filled from the connection; NA: the person gives it); auth: the methods,
# the first the default; model: the default (NA: the person gives it).
.ai_api_kinds <- list(
  # curl/examples.md: POST https://api.anthropic.com/v1/messages, x-api-key
  anthropic = list(endpoint = "https://api.anthropic.com/v1/messages",
                   auth = c("x-api-key", "bearer"), model = "claude-opus-5-5",
                   region = FALSE, untested = FALSE),
  # model-migration.md: Claude in Amazon Bedrock (Mantle) is
  # https://bedrock-mantle.{region}.api.aws/anthropic, the Messages API's
  # shape, model IDs with the "anthropic." prefix; region required
  bedrock = list(endpoint = "https://bedrock-mantle.{region}.api.aws/anthropic/v1/messages",
                 auth = c("bearer", "sigv4"), model = "anthropic.claude-opus-5-5",
                 region = TRUE, untested = TRUE),
  # claude-on-amazon-bedrock-legacy (platform.claude.com) and AWS's
  # InvokeModel reference: POST https://bedrock-runtime.<region>.amazonaws.com/model/<modelId>/invoke;
  # the model is in the path (URL-encoded here), not in the body; the
  # model is an inference profile ID with a region prefix (global., us.,
  # eu., jp., au.), as the person types it: no default, no prefix guessed
  bedrock_runtime = list(endpoint = "https://bedrock-runtime.{region}.amazonaws.com/model/{model}/invoke",
                         auth = c("bearer", "sigv4"), model = NA_character_,
                         region = TRUE, untested = TRUE),
  # Vertex AI: the reference gives no URL (only "a host containing
  # aiplatform") -- the person gives the whole URL
  vertex = list(endpoint = NA_character_, auth = "bearer", model = "claude-opus-5-5",
                region = FALSE, untested = TRUE),
  # php/claude-api/README.md: base https://<resource>.services.ai.azure.com/anthropic/v1
  # -- the person gives the URL, .../anthropic/v1/messages
  foundry = list(endpoint = NA_character_, auth = c("x-api-key", "bearer"),
                 model = "claude-opus-5-5", region = FALSE, untested = TRUE),
  # claude-platform-on-aws.md: https://aws-external-anthropic.{region}.api.aws/v1/...,
  # SigV4 with service aws-external-anthropic, bare model IDs, region required
  claude_platform_aws = list(endpoint = "https://aws-external-anthropic.{region}.api.aws/v1/messages",
                             auth = "sigv4", model = "claude-opus-5-5",
                             region = TRUE, untested = TRUE),
  # a relay that takes the Messages API's shape (6-6-2-2): all given
  other = list(endpoint = NA_character_, auth = c("x-api-key", "bearer"),
               model = NA_character_, region = FALSE, untested = TRUE)
)

# The environment variables of a kind and auth method (6-6-3-2).  sigv4:
# the AWS keys, AWS_SESSION_TOKEN optional.  vertex, foundry's bearer: the
# reference names no variable, so only the keyring.
.ai_api_env_vars <- function(kind, auth) {
  if (identical(auth, "sigv4")) return(c("AWS_ACCESS_KEY_ID", "AWS_SECRET_ACCESS_KEY"))
  switch(paste(kind, auth),
         "anthropic x-api-key" = "ANTHROPIC_API_KEY",
         "anthropic bearer" = "ANTHROPIC_AUTH_TOKEN",
         "bedrock bearer" = ,
         "bedrock_runtime bearer" = "AWS_BEARER_TOKEN_BEDROCK",
         "foundry x-api-key" = "ANTHROPIC_FOUNDRY_API_KEY",
         "other x-api-key" = "ANTHROPIC_API_KEY",
         "other bearer" = "ANTHROPIC_AUTH_TOKEN",
         character())
}

# ---- the settings: one entry point (the file) -------------------------------

.ai_api_settings_file <- function(home = tflplanner_home()) {
  file.path(home, "ai_connections.yml")
}

# The person's connections, a list of lists by name
.ai_api_settings_read <- function() {
  f <- .ai_api_settings_file()
  y <- if (file.exists(f)) yaml::read_yaml(f) else list()
  cs <- y$connections
  if (!length(cs)) return(list())
  stats::setNames(cs, vapply(cs, function(x) as.character(x$name), ""))
}

.ai_api_settings_write <- function(connections) {
  f <- .ai_api_settings_file()
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  keep <- function(x) x[!vapply(x, function(v) is.null(v) || (length(v) == 1L && is.na(v)), NA)]
  yaml::write_yaml(list(connections = unname(lapply(connections, keep))), f)
  invisible(f)
}

.ai_api_stop <- function(...) stop(paste0(...), call. = FALSE)

# One connection by name, its defaults filled in (no secret)
.ai_api_connection_get <- function(name) {
  cs <- .ai_api_settings_read()
  if (!is.character(name) || length(name) != 1L || !name %in% names(cs)) {
    .ai_api_stop("There is no AI API connection named ", encodeString(as.character(name)[1L], quote = "\""),
                 ". Your connections: tfl_ai_api_connections().")
  }
  .ai_api_connection_fill(cs[[name]])
}

.ai_api_connection_fill <- function(x) {
  k <- .ai_api_kinds[[x$kind]]
  x$auth <- x$auth %||% k$auth[1L]
  x$model <- x$model %||% k$model
  ep <- x$endpoint %||% k$endpoint
  if (!is.null(x$region)) ep <- gsub("{region}", x$region, ep, fixed = TRUE)
  # the model in the path: what a URL needs encoded (an ARN's ":" and "/"), dots kept
  if (!is.null(x$model) && !is.na(x$model)) {
    ep <- gsub("{model}", utils::URLencode(x$model, reserved = TRUE), ep, fixed = TRUE)
  }
  x$endpoint <- ep
  x$untested <- isTRUE(k$untested)
  x
}

#' Save, list and delete the AI API's connections
#'
#' A connection is a name for one way to reach Claude through its API (spec
#' 6-6-2): its kind, endpoint, auth method, model and region.  They are kept
#' in `ai_connections.yml` in the tflplanner home ([tflplanner_home()]),
#' which holds **no key or token**: those are in the OS keyring
#' ([tfl_ai_api_key_set()]) or in an environment variable
#' ([tfl_ai_api_key_where()]).
#'
#' The kinds:
#'
#' | `kind` | Endpoint | `auth` | Default model | Key (environment variable) |
#' |---|---|---|---|---|
#' | `"anthropic"` | `https://api.anthropic.com/v1/messages` | `"x-api-key"`, `"bearer"` | `claude-opus-5-5` | `ANTHROPIC_API_KEY`; bearer `ANTHROPIC_AUTH_TOKEN` |
#' | `"bedrock"` | `https://bedrock-mantle.<region>.api.aws/anthropic/v1/messages` | `"bearer"`, `"sigv4"` | `anthropic.claude-opus-5-5` | `AWS_BEARER_TOKEN_BEDROCK`; sigv4 `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY` (`AWS_SESSION_TOKEN`) |
#' | `"bedrock_runtime"` | `https://bedrock-runtime.<region>.amazonaws.com/model/<model>/invoke` | `"bearer"`, `"sigv4"` | given: an inference profile ID with a region prefix | `AWS_BEARER_TOKEN_BEDROCK`; sigv4 `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY` (`AWS_SESSION_TOKEN`) |
#' | `"vertex"` | given | `"bearer"` | `claude-opus-5-5` | keyring only |
#' | `"foundry"` | given (`https://<resource>.services.ai.azure.com/anthropic/v1/messages`) | `"x-api-key"`, `"bearer"` | `claude-opus-5-5` | `ANTHROPIC_FOUNDRY_API_KEY`; bearer keyring only |
#' | `"claude_platform_aws"` | `https://aws-external-anthropic.<region>.api.aws/v1/messages` | `"sigv4"` | `claude-opus-5-5` | `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY` (`AWS_SESSION_TOKEN`) |
#' | `"other"` | given | `"x-api-key"`, `"bearer"` | given | `ANTHROPIC_API_KEY`; bearer `ANTHROPIC_AUTH_TOKEN` |
#'
#' `"bedrock_runtime"` is Amazon Bedrock's older entrance, `bedrock-runtime`
#' (InvokeModel).  Its model is an inference profile ID **with a region
#' prefix** (`jp.`, `global.`, `us.`, `eu.`, `au.`), e.g.
#' `jp.anthropic.claude-sonnet-5-5`, typed as it is: a bare `claude-*` or
#' `anthropic.claude-*` ID is refused there by AWS (HTTP 400), and no
#' prefix is added.  The model goes in the address, not in the body.  The
#' request carries no `fallbacks`, no `anthropic-version` or
#' `anthropic-beta` header; the connection test sends the version, `max_tokens`
#' and one message only.  There is no token count for this kind: the dry
#' run's estimate (characters / 3.5) is used.
#'
#' Only `"anthropic"` is meant to be tested against the live API; the other
#' kinds are **untested** (the list's `untested` column): their requests
#' follow the reference, but no request has been sent with them.  For
#' Vertex AI the reference gives no URL, so the URL is yours to give.
#'
#' @param name The connection's name: letters, digits, `.`, `_` and `-`.
#'   Saving a name again replaces that connection.
#' @param kind One of `"anthropic"`, `"bedrock"`, `"bedrock_runtime"`, `"vertex"`, `"foundry"`,
#'   `"claude_platform_aws"`, `"other"` (spec 6-6-2-1).
#' @param model The model.  `NULL`: the kind's default.  On Bedrock a
#'   `claude-*` ID gets the `anthropic.` prefix.  `"bedrock_runtime"` has
#'   no default: give an inference profile ID with a region prefix, as it is.
#' @param endpoint The URL a request is sent to.  `NULL`: the kind's.
#'   Required for `"vertex"`, `"foundry"` and `"other"`.
#' @param auth The auth method (see the table).  `NULL`: the kind's first.
#' @param region The region (`"bedrock"`, `"bedrock_runtime"`, `"claude_platform_aws"`: required).
#' @param ... Other settings, none of them secret: `workspace_id` (Claude
#'   Platform on AWS; otherwise `ANTHROPIC_AWS_WORKSPACE_ID` is read);
#'   `aws_service` (`"bedrock"` or `"bedrock_runtime"` with `auth = "sigv4"`): the service name
#'   the request is signed with (AWS Signature Version 4), e.g.
#'   `"bedrock"` or `"bedrock-mantle"`.  None: `"bedrock-mantle"` for
#'   `"bedrock"`, `"bedrock"` for `"bedrock_runtime"`.
#' @return `tfl_ai_api_connection_save()`, `tfl_ai_api_connection_delete()`:
#'   the file, invisibly.  `tfl_ai_api_connections()`: a data frame, a row
#'   per connection: `name`, `kind`, `model`, `endpoint`, `auth`, `region`,
#'   `aws_service`, `untested`.
#' @examples
#' old <- options(tflplanner.home = tempfile("tflplanner-home"))
#' tfl_ai_api_connection_save("claude", "anthropic")
#' tfl_ai_api_connection_save("relay", "other", model = "claude-sonnet-5-5",
#'                            endpoint = "https://relay.example.com/v1/messages",
#'                            auth = "bearer")
#' tfl_ai_api_connections()
#' tfl_ai_api_connection_delete("relay")
#' options(old)
#' @export
tfl_ai_api_connection_save <- function(name, kind, model = NULL, endpoint = NULL,
                                       auth = NULL, region = NULL, ...) {
  if (!is.character(name) || length(name) != 1L || !grepl("^[A-Za-z0-9._-]+$", name)) {
    .ai_api_stop("A connection's name is letters, digits, '.', '_' and '-'.")
  }
  if (!is.character(kind) || length(kind) != 1L || !kind %in% names(.ai_api_kinds)) {
    .ai_api_stop("A connection's kind is one of ",
                 paste0("\"", names(.ai_api_kinds), "\"", collapse = ", "), ".")
  }
  k <- .ai_api_kinds[[kind]]
  extra <- list(...)
  bad <- setdiff(names(extra), c("workspace_id", "aws_service"))
  if (length(bad) || (length(extra) && is.null(names(extra)))) {
    .ai_api_stop("A connection takes no setting ", paste(bad, collapse = ", "),
                 "; a key or token is never saved with it: tfl_ai_api_key_set().")
  }
  one <- function(v, what) {
    if (is.null(v)) return(NULL)
    if (!is.character(v) || length(v) != 1L || !nzchar(v)) .ai_api_stop("`", what, "` is one text.")
    v
  }
  model <- one(model, "model"); endpoint <- one(endpoint, "endpoint")
  auth <- one(auth, "auth"); region <- one(region, "region")
  extra$aws_service <- one(extra$aws_service, "aws_service")
  if (!is.null(extra$aws_service) && !(kind %in% c("bedrock", "bedrock_runtime") && identical(auth, "sigv4"))) {
    .ai_api_stop("`aws_service` is for a connection of kind \"bedrock\" or \"bedrock_runtime\" with auth \"sigv4\".")
  }
  # "other" (6-6-2-2), and the kinds whose URL the reference does not give
  if (is.na(k$endpoint) && is.null(endpoint)) {
    .ai_api_stop("A connection of kind \"", kind, "\" needs its `endpoint`.")
  }
  if (identical(kind, "bedrock_runtime") && is.null(model)) {
    .ai_api_stop("A connection of kind \"bedrock_runtime\" needs its `model`: an inference profile ID with a region prefix, ",
                 "e.g. \"jp.anthropic.claude-sonnet-5-5\".")
  }
  if (identical(kind, "other") && (is.null(auth) || is.null(model))) {
    .ai_api_stop("A connection of kind \"other\" needs its `endpoint`, `auth` and `model`.")
  }
  if (!is.null(auth) && !auth %in% k$auth) {
    .ai_api_stop("A connection of kind \"", kind, "\" signs in with ",
                 paste0("\"", k$auth, "\"", collapse = " or "), "; not \"", auth, "\".")
  }
  if (isTRUE(k$region) && is.null(region)) {
    .ai_api_stop("A connection of kind \"", kind, "\" needs its `region`.")
  }
  if (identical(kind, "bedrock") && !is.null(model) && startsWith(model, "claude-")) {
    model <- paste0("anthropic.", model)
  }
  cs <- .ai_api_settings_read()
  # (saved again with another way of signing in: the key kept for the old
  # way is of no use to it, and is not left in the keyring)
  # (never without a word: the screen asks before it comes here)
  if (.ai_api_auth_changes(name, kind, auth)) {
    had <- .ai_api_key_stored(name)
    .ai_api_key_forget(name)
    if (had) {
      message("The key of the connection \"", name, "\" was deleted from the keyring, ",
              "because its way of signing in changed.")
    }
  }
  cs[[name]] <- c(list(name = name, kind = kind, model = model, endpoint = endpoint,
                       auth = auth, region = region), extra)
  .ai_api_settings_write(cs)
}

#' @rdname tfl_ai_api_connection_save
#' @export
tfl_ai_api_connections <- function() {
  cs <- lapply(.ai_api_settings_read(), .ai_api_connection_fill)
  cell <- function(k) vapply(cs, function(x) as.character(x[[k]] %||% NA_character_), "", USE.NAMES = FALSE)
  data.frame(name = cell("name"), kind = cell("kind"), model = cell("model"),
             endpoint = cell("endpoint"), auth = cell("auth"), region = cell("region"),
             aws_service = cell("aws_service"), untested = vapply(cs, function(x) x$untested, NA, USE.NAMES = FALSE),
             stringsAsFactors = FALSE)
}

#' @rdname tfl_ai_api_connection_save
#' @export
tfl_ai_api_connection_delete <- function(name) {
  .ai_api_connection_get(name)
  # (its key goes with it: no keyring entry that no connection owns -- a
  # new connection of this name would take it without a word)
  .ai_api_key_forget(name)
  cs <- .ai_api_settings_read()
  cs[[name]] <- NULL
  .ai_api_settings_write(cs)
}

# ---- the secrets: one entry point -------------------------------------------

.ai_api_keyring_ok <- function() .pkg_installed("keyring")

# The keyring's entry, or NULL (none, or no keyring)
.ai_api_keyring_get <- function(name) {
  if (!.ai_api_keyring_ok()) return(NULL)
  v <- tryCatch(keyring::key_get(service = .ai_api_keyring_service, username = name),
                error = function(e) NULL)
  if (is.character(v) && length(v) == 1L && nzchar(v)) v else NULL
}

# The AWS keys of a "sigv4" connection in the keyring (6-6-3-1-1): the
# access key ID, the secret access key and the session token as ONE set.
# Windows Credential Manager takes at most 2,560 bytes an entry (keyring
# writes the text's bytes as one credential and stops over that), and a
# session token can be longer.  So, on every OS alike:
#   "<connection>#aws"            the head: version, ID, secret, the number
#                                 of the token's parts (0: no token)
#   "<connection>#aws-token-<i>"  the token, in parts of 2,000 characters
# A set is read only whole: a head whose parts are not all there is no set.
.ai_api_aws_part <- 2000L
.ai_api_aws_entry <- function(name, i = NULL) {
  if (is.null(i)) paste0(name, "#aws") else paste0(name, "#aws-token-", i)
}
.ai_api_aws_head <- function(name) {
  h <- .ai_api_keyring_get(.ai_api_aws_entry(name))
  if (is.null(h)) return(NULL)
  h <- strsplit(h, "\n", fixed = TRUE)[[1L]]
  n <- suppressWarnings(as.integer(h[4L]))
  if (length(h) != 4L || !identical(h[1L], "1") || !nzchar(h[2L]) || !nzchar(h[3L]) || is.na(n) || n < 0L) {
    return(NULL)
  }
  list(id = h[2L], secret = h[3L], parts = n)
}
.ai_api_aws_get <- function(name) {
  h <- .ai_api_aws_head(name)
  if (is.null(h)) return(NULL)
  tok <- NULL
  if (h$parts > 0L) {
    p <- lapply(seq_len(h$parts), function(i) .ai_api_keyring_get(.ai_api_aws_entry(name, i)))
    if (any(vapply(p, is.null, NA))) return(NULL)
    tok <- paste(unlist(p), collapse = "")
  }
  list(id = h$id, secret = h$secret, token = tok)
}
# A set saved in place of the old one, as a whole: the head goes first (no
# set while the parts change), the parts, what an older, longer token left
# beyond them, and the head last.
.ai_api_aws_set <- function(name, id, secret, token = NULL) {
  if (.ai_api_keyring_read_only()) .ai_api_keyring_read_only_stop()
  old <- .ai_api_aws_head(name)$parts %||% 0L
  tok <- if (length(token) == 1L && !is.na(token) && nzchar(token)) token else ""
  n <- ceiling(nchar(tok) / .ai_api_aws_part)
  all <- seq_len(max(old, n))
  done <- tryCatch({
    .ai_api_keyring_delete(.ai_api_aws_entry(name))
    for (i in seq_len(n)) {
      .ai_api_keyring_set(.ai_api_aws_entry(name, i),
                          substr(tok, (i - 1L) * .ai_api_aws_part + 1L, i * .ai_api_aws_part))
    }
    for (i in all[all > n]) .ai_api_keyring_delete(.ai_api_aws_entry(name, i))
    .ai_api_keyring_set(.ai_api_aws_entry(name), paste("1", id, secret, n, sep = "\n"))
    TRUE
  }, error = function(e) FALSE)
  if (!isTRUE(done)) {
    # (the keyring refused -- locked, no room, no backend: no part stays,
    # and the keyring's own words, which could hold what it was given, are
    # not passed on)
    for (i in all) .ai_api_keyring_delete(.ai_api_aws_entry(name, i))
    .ai_api_keyring_delete(.ai_api_aws_entry(name))
    .ai_api_stop("The AWS keys of the connection \"", name, "\" were not saved: the OS keyring refused them ",
                 "(is it locked, or not available in this session?). Nothing of them is kept; the keys saved before are gone too.")
  }
  invisible()
}

# Does the keyring hold a key (or a set of AWS keys) for the connection?
.ai_api_key_stored <- function(name) {
  .ai_api_keyring_ok() &&
    (!is.null(.ai_api_aws_head(name)) || !is.null(.ai_api_keyring_get(name)))
}

# Would saving the connection `name` with this kind and auth change the way
# it signs in?  (Its key is for the old way: .ai_api_key_forget().)
.ai_api_auth_changes <- function(name, kind, auth) {
  old <- .ai_api_settings_read()[[name]]
  !is.null(old) && !identical(.ai_api_connection_fill(old)$auth, auth %||% .ai_api_kinds[[kind]]$auth[[1L]])
}

# Every keyring entry of a connection deleted (6-6-3-1-3): its key or token, and the AWS
# set with all the token's parts (those the head counts, and any beyond
# them a broken set may have left)
.ai_api_key_forget <- function(name) {
  if (!.ai_api_keyring_ok() || .ai_api_keyring_read_only()) return(invisible())
  n <- .ai_api_aws_head(name)$parts %||% 0L
  i <- 0L
  repeat {
    i <- i + 1L
    if (i > n && (i > 64L || is.null(.ai_api_keyring_get(.ai_api_aws_entry(name, i))))) break
    .ai_api_keyring_delete(.ai_api_aws_entry(name, i))
  }
  .ai_api_keyring_delete(.ai_api_aws_entry(name))
  .ai_api_keyring_delete(name)
  invisible()
}

# A connection's key or token and where it came from (6-6-3-1, 6-6-3-2):
# list(value, where), where "keyring", "env" or "none".  Only the transport
# takes `value`; for "sigv4" it is the AWS keys, a list(id, secret, token)
# -- all three from ONE place: the keyring's set, else the environment's
# (a session token is never taken from the other place).  `what`: the
# secret asked for ("key", the only one today).
.ai_api_secret <- function(connection, what = "key") {
  conn <- if (is.character(connection)) .ai_api_connection_get(connection) else connection
  if (!identical(what, "key")) .ai_api_stop("Unknown secret: ", what, ".")
  v <- if (identical(conn$auth, "sigv4")) .ai_api_aws_get(conn$name) else .ai_api_keyring_get(conn$name)
  if (!is.null(v)) return(list(value = v, where = "keyring"))
  vars <- .ai_api_env_vars(conn$kind, conn$auth)
  vals <- Sys.getenv(vars)
  if (length(vars) && all(nzchar(vals))) {
    if (identical(conn$auth, "sigv4")) {
      tok <- Sys.getenv("AWS_SESSION_TOKEN")
      v <- list(id = vals[[1L]], secret = vals[[2L]], token = if (nzchar(tok)) tok)
      return(list(value = v, where = "env"))
    }
    return(list(value = unname(vals[[1L]]), where = "env"))
  }
  list(value = NULL, where = "none")
}

# Where a connection's key is looked for, in words (names only, never a value)
.ai_api_secret_places <- function(conn) {
  vars <- .ai_api_env_vars(conn$kind, conn$auth)
  if (identical(conn$auth, "sigv4")) vars <- c(vars, "AWS_SESSION_TOKEN")
  env <- if (length(vars)) paste0("the environment variable", if (length(vars) > 1L) "s", " ",
                                  paste(vars, collapse = ", "))
  ring <- sprintf("the keyring entry \"%s\" / \"%s\" (tfl_ai_api_key_set(\"%s\"))",
                  .ai_api_keyring_service,
                  if (identical(conn$auth, "sigv4")) .ai_api_aws_entry(conn$name) else conn$name, conn$name)
  paste(c(ring, env), collapse = " or ")
}

#' Where an AI API connection's key is, and saving it in the keyring
#'
#' A key or token is never written to a file (spec 6-6-3-3) and never
#' shown.  `tfl_ai_api_key_where()` says only where it is found: the OS
#' keyring (the keyring package; service `"tflplanner-ai"`, user name the
#' connection's name), else the environment variable of the connection's
#' kind (see [tfl_ai_api_connection_save()]).
#'
#' `tfl_ai_api_key_set()` asks for the key with hidden input (it takes no
#' value: a key typed into code would stay in the history).
#'
#' A connection that signs with AWS keys (`auth = "sigv4"`) has three
#' values: the access key ID, the secret access key and, for temporary
#' keys (AWS SSO), the session token.  `tfl_ai_api_key_set()` asks for the
#' three, one after another, and saves them as one set, which replaces an
#' older one as a whole; a long session token is kept in several keyring
#' entries (Windows Credential Manager takes 2,560 bytes an entry).  They
#' are read from one place: the keyring's set, else the environment
#' variables `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY` and
#' `AWS_SESSION_TOKEN` -- never some from each.  Temporary keys expire:
#' take new ones from the AWS access portal and save them again.
#'
#' @param name The connection's name.
#' @return `tfl_ai_api_key_where()`: `"keyring"`, `"env"` or `"none"`.
#'   `tfl_ai_api_key_set()`: `"keyring"`, invisibly.
#' @examples
#' old <- options(tflplanner.home = tempfile("tflplanner-home"))
#' tfl_ai_api_connection_save("claude", "anthropic")
#' tfl_ai_api_key_where("claude")
#' options(old)
#' @export
tfl_ai_api_key_where <- function(name) {
  .ai_api_secret(.ai_api_connection_get(name))$where
}

#' @rdname tfl_ai_api_key_where
#' @export
tfl_ai_api_key_set <- function(name) {
  .ai_api_key_store(name)
  invisible("keyring")
}

# The one way a key goes into the keyring: tfl_ai_api_key_set() (`value`
# NULL: asked for with hidden input) and the AI settings screen's fields
# (`value` the text typed, straight on to the keyring; for a "sigv4"
# connection list(id, secret, token), the token NULL or "" when the keys
# have none).  The value is never kept, shown, logged or put in a message.
# A key saved starts the connection's last test afresh (it was the old key's).
.ai_api_key_store <- function(name, value = NULL) {
  # (before anything is looked at: a bearer key and AWS keys say the same, and no part is touched)
  if (.ai_api_keyring_read_only()) .ai_api_keyring_read_only_stop()
  conn <- .ai_api_connection_get(name)
  aws <- identical(conn$auth, "sigv4")
  one <- function(v) is.character(v) && length(v) == 1L && !is.na(v) && nzchar(v)
  if (!is.null(value)) {
    if (aws) {
      ok <- is.list(value) && one(value$id) && one(value$secret) &&
        (is.null(value$token) || identical(value$token, "") || one(value$token))
      # (no line break in a value: the three are kept as lines)
      ok <- ok && !any(grepl("[\r\n]", unlist(value[c("id", "secret", "token")])))
      if (!ok) {
        .ai_api_stop("Give the access key ID and the secret access key of the connection \"", name,
                     "\" (and the session token, when the keys are temporary).")
      }
      .ai_api_aws_need_token(value$id, value$token)
    } else if (!one(value)) {
      .ai_api_stop("Type the key or token for the connection \"", name, "\".")
    }
  }
  if (!.ai_api_keyring_ok()) .need_pkg("keyring")
  if (aws) {
    if (is.null(value)) {
      value <- .ai_api_aws_ask(name)
      .ai_api_aws_need_token(value$id, value$token)
    }
    .ai_api_aws_set(name, trimws(value$id), trimws(value$secret), trimws(value$token %||% ""))
  } else {
    .ai_api_keyring_set(name, value)
  }
  # a new key: the last test said something about the old one
  .ai_api_last_test_clear(name)
  invisible("keyring")
}

# An access key ID that starts with ASIA is a temporary key (AWS STS, AWS
# SSO; 6-6-3-1-2).  IAM's "Understanding unique ID prefixes"
# (https://docs.aws.amazon.com/IAM/latest/UserGuide/reference_identifiers.html#identifiers-prefixes,
# read 2026-12-24): AKIA "Access key"; ASIA "Temporary (AWS STS) access key
# IDs use this prefix, but are unique only in combination with the secret
# access key and the session token."  So such a set is not saved without one.
# The condition's class lets the screen say it beside the field.
.ai_api_aws_need_token <- function(id, token) {
  if (grepl("^ASIA", trimws(id)) && !(length(token) == 1L && !is.na(token) && nzchar(trimws(token)))) {
    stop(structure(class = c("tflplanner_aws_token_needed", "error", "condition"), list(
      message = "This is a temporary key (its access key ID starts with ASIA): the session token is needed too. Nothing was saved.",
      call = NULL)))
  }
  invisible()
}

# The three AWS values asked for with hidden input (never an argument:
# it would stand in the R history)
.ai_api_aws_ask <- function(name) {
  if (!.ai_api_interactive()) {
    .ai_api_stop("tfl_ai_api_key_set(\"", name, "\") asks for the AWS keys with hidden input, so it needs an ",
                 "interactive R session; or use the AI settings screen of the app.")
  }
  .need_pkg("askpass")
  ask <- function(what) .ai_api_ask_hidden(sprintf("%s for the connection %s: ", what, name))
  id <- ask("AWS access key ID")
  secret <- ask("AWS secret access key")
  token <- ask("AWS session token (empty: none)")
  if (!length(id) || !length(secret) || !nzchar(id) || !nzchar(secret)) {
    .ai_api_stop("Nothing saved: the access key ID and the secret access key are both needed.")
  }
  list(id = id, secret = secret, token = token %||% "")
}
# (the tests' seams: no test opens a prompt)
.ai_api_interactive <- function() interactive()
.ai_api_ask_hidden <- function(prompt) askpass::askpass(prompt)

# The keyring's entry set or deleted (the tests' seams: no test touches a
# real keyring)
# An install that only reads the keys another version put in the keyring
# (TFLPLANNER_KEYRING=read, or option tflplanner.keyring = "read"): it writes
# and deletes none
.ai_api_keyring_read_only <- function() {
  identical(getOption("tflplanner.keyring", Sys.getenv("TFLPLANNER_KEYRING")), "read")
}

# (the one sentence, for every kind of key and every way in: set, store, AWS parts)
.ai_api_keyring_read_only_stop <- function() {
  .ai_api_stop("This install reads the keys of the other version and does not write them; to change a key, use the other version.")
}

.ai_api_keyring_set <- function(name, value = NULL) {
  if (.ai_api_keyring_read_only()) .ai_api_keyring_read_only_stop()
  if (is.null(value)) {
    keyring::key_set(service = .ai_api_keyring_service, username = name,
                     prompt = sprintf("Key or token for the connection %s: ", name))
  } else {
    keyring::key_set_with_value(service = .ai_api_keyring_service, username = name, password = value)
  }
  invisible()
}
.ai_api_keyring_delete <- function(name) {
  if (.ai_api_keyring_read_only()) return(invisible())
  tryCatch(keyring::key_delete(service = .ai_api_keyring_service, username = name),
           error = function(e) NULL)
  invisible()
}

# ---- the connection test (6-6-2-4, 6-6-2-4-1) --------------------------------

#' Try an AI API connection
#'
#' Sends one short message ("Reply with OK.") to the connection and says
#' what came back (spec 6-6-2-4).  It costs a few tokens.  On failure it
#' stops, saying where (6-6-2-4-1): no key, auth refused (HTTP 401 / 403),
#' model not found, no network -- or the service still busy after the
#' retries (6-6-1-13).
#'
#' @param name The connection's name.
#' @return A list: `name`, `kind`, `auth_ok` (`TRUE`), `key_where`,
#'   `model` (the model that answered), `seconds`, `input_tokens`,
#'   `output_tokens`, `reply` (its text).
#' @examples
#' \dontrun{
#' # sends a request (with your key)
#' tfl_ai_api_connection_save("claude", "anthropic")
#' tfl_ai_api_connection_test("claude")
#' }
#' @export
tfl_ai_api_connection_test <- function(name) {
  conn <- .ai_api_connection_get(name)
  where <- .ai_api_secret(conn)$where
  if (identical(where, "none")) .ai_api_fail_no_key(conn)
  body <- list(model = conn$model, max_tokens = 256L,
               messages = list(list(role = "user", content = "Reply with OK.")))
  r <- .ai_api_send(conn, body)
  res <- r$response
  text <- vapply(Filter(function(b) identical(b$type, "text"), res$content %||% list()),
                 function(b) as.character(b$text), "")
  list(name = conn$name, kind = conn$kind, auth_ok = TRUE, key_where = where,
       model = as.character(res$model %||% conn$model), seconds = r$seconds,
       input_tokens = as.integer(res$usage$input_tokens %||% NA_integer_),
       output_tokens = as.integer(res$usage$output_tokens %||% NA_integer_),
       reply = paste(text, collapse = "\n"))
}

# The last test of a connection (6-6-2-4), kept beside it in the settings
# file between sessions: `last_test`, list(ok, at, model, seconds,
# input_tokens, output_tokens; stage, status when it failed) -- no key, no
# reply text.  Saving the connection again, or a new key, starts it afresh.
.ai_api_last_test_set <- function(name, result = NULL, error = NULL) {
  cs <- .ai_api_settings_read()
  if (!name %in% names(cs)) return(invisible(NULL))
  num <- function(v) if (length(v) == 1L && !is.na(v)) v
  lt <- if (is.null(error)) {
    list(ok = TRUE, at = format(Sys.time(), "%Y-%m-%d %H:%M"), model = as.character(result$model)[1L],
         seconds = num(round(as.numeric(result$seconds), 1L)),
         input_tokens = num(as.integer(result$input_tokens)),
         output_tokens = num(as.integer(result$output_tokens)))
  } else {
    list(ok = FALSE, at = format(Sys.time(), "%Y-%m-%d %H:%M"),
         stage = as.character(error$stage %||% "http")[1L],
         status = num(suppressWarnings(as.integer(error$status %||% NA_integer_))))
  }
  cs[[name]]$last_test <- lt[!vapply(lt, is.null, NA)]
  .ai_api_settings_write(cs)
  invisible(cs[[name]]$last_test)
}

# Empty a connection's last test (a new key; saving the connection again
# does it by replacing the entry)
.ai_api_last_test_clear <- function(name) {
  cs <- .ai_api_settings_read()
  if (!name %in% names(cs) || is.null(cs[[name]]$last_test)) return(invisible(NULL))
  cs[[name]]$last_test <- NULL
  .ai_api_settings_write(cs)
  invisible(NULL)
}

.ai_api_last_test <- function(name) .ai_api_settings_read()[[name]]$last_test

# ---- the study's connection (6-6-2-5-1) ---------------------------------------

#' The AI API connection a study uses
#'
#' Reads the connection's name from the study's `study.yml` (`ai:
#' connection`) and finds it among your connections (spec 6-6-2-5-1).
#' Writing the name into `study.yml` comes with tflspec taking the key.
#'
#' @param study_dir The study folder.
#' @return The connection, a list (no key): `name`, `kind`, `model`,
#'   `endpoint`, `auth`, `region`, `untested` (and `aws_service`, when set).
#' @examples
#' old <- options(tflplanner.home = tempfile("tflplanner-home"))
#' tfl_ai_api_connection_save("claude", "anthropic")
#' d <- tempfile("study")
#' dir.create(d)
#' writeLines(c("study_id: X", "ai:", "  connection: claude"), file.path(d, "study.yml"))
#' tfl_ai_api_study_connection(d)$kind
#' options(old)
#' @export
tfl_ai_api_study_connection <- function(study_dir) {
  f <- tflspec::.study_path("study", study_dir)
  y <- if (file.exists(f)) tflspec::.yaml_read(f) else list()
  nm <- if (is.list(y) && is.list(y$ai)) y$ai$connection
  again <- "choose a connection again in the AI tab's \"0 AI settings\"."
  if (is.null(nm) || !nzchar(as.character(nm)[1L])) {
    .ai_api_stop("study.yml names no AI API connection (ai: connection): ", again)
  }
  nm <- as.character(nm)[1L]
  if (!nm %in% names(.ai_api_settings_read())) {
    .ai_api_stop("study.yml's AI API connection \"", nm, "\" is not among your connections ",
                 "(tfl_ai_api_connections()): ", again)
  }
  .ai_api_connection_get(nm)
}
