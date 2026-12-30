# Every sentence of the checks and the helpers, as it goes to the AI: built
# from the message calls of tflspec, tflplanner and the helpers, and from
# tflspec's fixed sentences, with each pasted piece in turn a value one subject
# of a made-up study has, its id, and a number of it rounded.
# .ai_values_said() leaves none of them in (the rounded number: none in quotes
# or after a word that a value follows)

# The calls in a function's body of one of `names`, each list(name, call)
calls_of <- function(x, names) {
  out <- list()
  walk <- function(e) {
    if (is.call(e)) {
      h <- e[[1L]]
      f <- if (is.symbol(h)) as.character(h) else if (is.call(h) && as.character(h[[1L]])[1L] %in% c("::", ":::")) as.character(h[[3L]]) else ""
      if (f %in% names) out[[length(out) + 1L]] <<- list(name = f, call = e)
    }
    if (is.call(e) || is.pairlist(e)) for (i in seq_along(e)) if (!identical(e[[i]], quote(expr = ))) walk(e[[i]])
  }
  walk(x)
  out
}

# The message sites of the checks' functions of tflspec and tflplanner (those
# that make a check's row, or are named as a check or a rule) and of every
# helper of the written programs: list(name, call, pkg), `pkg` where it is
message_sites <- function() {
  helpers <- new.env(parent = asNamespace("tflspec"))
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), helpers)
  envs <- list(tflspec = asNamespace("tflspec"), tflplanner = asNamespace("tflplanner"), helpers = helpers)
  rows <- c(".check_rows", ".check_say", ".rv")
  out <- list()
  for (p in names(envs)) {
    for (n in ls(envs[[p]], all.names = TRUE)) {
      f <- get(n, envs[[p]])
      if (!is.function(f)) next
      if (p != "helpers" && !grepl("check|rules?_|_rules?$|^[.]nc_|review", n) && !length(calls_of(body(f), rows))) next
      out <- c(out, lapply(calls_of(body(f), c("stop", "warning", "message", ".ard_stop", rows)), c, pkg = p))
    }
  }
  out
}

# An expression of a message with its words kept and its pieces filled in:
# piece number `take` is `value`, the others "x".  `at`: an environment that
# counts the pieces (`n`) and notes words (`words`).  `second`: the other
# branch of each `if`
build <- function(e, take, value, at, second = FALSE) {
  if (missing(e) || is.null(e)) return(NULL)
  if (is.character(e)) {
    if (any(grepl("[^[:space:]]", e))) at$words <- TRUE
    return(e)
  }
  if (is.numeric(e) || is.logical(e)) return(e)
  f <- if (is.call(e) && is.symbol(e[[1L]])) as.character(e[[1L]]) else ""
  go <- function(x) build(x, take, value, at, second)
  if (f %in% c("(", "{")) return(go(e[[length(e)]]))
  if (f == "if") {
    k <- if (second) 4L else 3L
    return(if (length(e) >= k) go(e[[k]]))
  }
  if (f %in% c("paste", "paste0", "c")) {
    a <- as.list(e)[-1L]
    how <- (names(a) %||% rep("", length(a))) %in% c("collapse", "sep")
    a[!how] <- lapply(a[!how], go)
    return(do.call(f, a, quote = TRUE))
  }
  if (f == "sprintf") {
    a <- as.list(e)[-1L]
    fmt <- go(a[[1L]])
    spec <- regmatches(fmt[1L], gregexpr("%%|%[-+ #0-9.]*[a-zA-Z]", fmt[1L]))[[1L]]
    spec <- spec[spec != "%%"]
    rest <- lapply(seq_along(a)[-1L], function(i) {
      # (a number's place takes no text: a count)
      if (grepl("[difge]$", spec[i - 1L])) 1L else go(a[[i]])
    })
    return(do.call(sprintf, c(list(fmt), rest), quote = TRUE))
  }
  at$n <- at$n + 1L
  if (at$n == take) value else "x"
}

# The sentence of a site, or NULL: a check's row of the catalogue (.rv()) by
# its own rule and `args`, any other by the words and pieces of its call
sentence <- function(site, take, value, at, second) {
  a <- as.list(site$call)[-1L]
  named <- names(a) %||% rep("", length(a))
  if (site$name == ".check_say") return(NULL)
  if (site$name == ".rv" && "args" %in% named) {
    rule <- a[[1L]]
    cat <- .ai_cat()
    if (!is.character(rule) || !rule %in% cat$rule) return(NULL)
    args <- build(a[[which(named == "args")]], take, value, at, second)
    at$words <- TRUE
    return(getFromNamespace(".rv", "tflspec")(rule, args = args, cat = cat)$message)
  }
  a <- if (site$name %in% c(".check_rows", ".rv")) a[named == "message"] else a[!named %in% c("call.", "domain", "immediate.")]
  # (an empty frame of rows: no sentence; rows handed over: not to be built)
  if (!length(a)) return(if (length(site$call) > 1L) NULL else "")
  paste(unlist(lapply(a, build, take = take, value = value, at = at, second = second)), collapse = "")
}

# The forms with patterns of their own: the sentence as it comes, and what it
# still looks like when said
known_forms <- list(
  there = c("The values there are .*[.] Change it with", "The values there are .*[.] Change it with"),
  its = c("is not a value of \\S+; its values are .*[.] A value no subject has", "its values are .*[.] A value no subject has"),
  worst = c("worst_var \\S+: ", "worst_var (\\S+|\\(a value\\)): "),
  counted = c("of the data \\(.*\\), counted under", "of the data, counted under"),
  parent = c("\\); the missing row of ", "; the missing row of "),
  flag = c("The population flag \\S+ of \\S+ has the values .*, not Y / N", "has the values .*, not Y / N"))

test_that("no sentence of a check or a helper lets a value one subject has through", {
  skip_on_covr()
  id <- sprintf("ZZ-9-%03d", 1:4)
  made_up <- data.frame(USUBJID = id, PLACE = c("Quiet Harbour", "Zyxol", "North", "North"),
                        DOSE = c(73.4567, 12.5, 40, 40), stringsAsFactors = FALSE)
  testthat::local_mocked_bindings(
    .ai_study_facts_of = function(study_dir) list(sets = list(.ai_facts_of(made_up)), names = "ADSL"),
    .ai_subject_ids = function(study_dir) c(.ai_ids_of(made_up), list(unread = character(), n = 1L)),
    .ai_known_words = function(study_dir) "")
  rounded <- "73.46"
  values <- c("Quiet Harbour", "Zyxol", id[1L], rounded)
  got <- list()
  # (a piece that stands against a word here is a word of its own in the
  # sentence that is written: the plural's s, the "x" of another piece)
  add <- function(s, value) {
    if (!grepl(value, s, fixed = TRUE)) return(invisible())
    s <- gsub(paste0("(?<=[A-Za-z0-9])", value), paste0(" ", value), s, perl = TRUE)
    s <- gsub(paste0(value, "(?=[A-Za-z0-9])"), paste0(value, " "), s, perl = TRUE)
    got[[length(got) + 1L]] <<- c(s, value)
  }
  not_built <- c(tflspec = 0L, tflplanner = 0L, helpers = 0L)
  for (site in message_sites()) {
    before <- length(got)
    pieces <- FALSE
    for (second in c(FALSE, TRUE)) {
      for (value in values) {
        take <- 1L
        repeat {
          at <- list2env(list(n = 0L, words = FALSE))
          s <- tryCatch(suppressWarnings(sentence(site, take, value, at, second)), error = function(e) NULL)
          pieces <- pieces || is.null(s) || at$n > 0L
          # (one piece and no word: nothing of the sentence is known here)
          if (is.null(s) || !at$words) break
          for (one in s) add(one, value)
          if (take >= at$n) break
          take <- take + 1L
        }
      }
    }
    # (a sentence of words alone, or with counts alone, pastes no text)
    if (pieces && length(got) == before) not_built[[site$pkg]] <- not_built[[site$pkg]] + 1L
  }
  # tflspec's fixed sentences, each slot in turn
  for (t in getFromNamespace(".check_sentences", "tflspec")) {
    n <- length(regmatches(t, gregexpr("%s", t, fixed = TRUE))[[1L]])
    for (value in values) {
      for (k in seq_len(n)) add(do.call(sprintf, c(list(t), as.list(replace(rep("x", n), k, value)))), value)
    }
  }
  built <- vapply(got, `[[`, "", 1L)
  value <- vapply(got, `[[`, "", 2L)
  said <- .ai_values_said(built, "x")
  expect_gt(length(built), 500L)
  through <- mapply(grepl, value, said, MoreArgs = list(fixed = TRUE))
  # (a number elsewhere in a sentence is the sentence's own)
  as_value <- paste0("[\"'\u2018\u201c]", rounded, "|(?i)(?:values?|levels?|groups?|at|of|=)(?: is| are|:)? ", rounded)
  through <- through & (value != rounded | grepl(as_value, said, perl = TRUE))
  cat("rounded number elsewhere in a sentence:", sum(value == rounded & grepl(rounded, said, fixed = TRUE)), "of", sum(value == rounded), "\n")
  expect_identical(unique(said[through]), character())
  for (k in names(known_forms)) {
    met <- grepl(known_forms[[k]][1L], built, perl = TRUE)
    expect_true(any(met), info = k)
    expect_identical(built[met][!grepl(known_forms[[k]][2L], said[met], perl = TRUE)], character(), info = k)
  }
  # The sites that paste something and whose sentence cannot be built from their
  # call: the words are in a variable (stop(msg), another error's words, a row's
  # text made above, the fixed sentences said by .check_say() -- built above),
  # or a rule of the catalogue is named by a variable.  This package's number
  # may only fall (tflspec's is not held here: its next sentence would stop this
  # package's tests)
  cat("sites not built:", paste(names(not_built), not_built, collapse = ", "), "of", length(message_sites()),
      "; sentences:", length(built), "\n")
  expect_lte(not_built[["tflplanner"]], 14L)
})
