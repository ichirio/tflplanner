# The study's own parts as objects (tflplanner#1513, step 4).  A screen of the
# study's own things -- settings, datasets and their paths, the populations,
# tokens, the setup code, the treatment, the ADaM levels -- changes the study's
# object (p$spec$study, tflspec's tfl_read_study_spec()); the files' text
# (study.yml, data.yml, options.yml, defaults.yml) is the lines of what
# changed, the comments and the keys the writer does not write staying as the
# file has them; the table view of those facts (p$study, p$setup, p$ard's
# study sheets) is made again from the object and is read-only.

# The study object's parts that have a file of their own
# (defaults.yml has no builder's writer: tflspec's tfl_write_study_part("defaults")
# stops; its blocks are written by their own screens, .set_study_block())
.study_object_parts <- c("study", "data", "options")

# A part's file text as the object says it: tflspec's writer for data and
# options, the same YAML for study.yml (`spec_version` first)
.study_object_lines <- function(study, part, old = NULL) {
  if (!identical(part, "study")) return(.study_part_lines(study, part, old = old))
  y <- study$study %||% list()
  y <- y[!vapply(y, function(v) is.null(v) || (is.list(v) && !length(v)), NA)]
  y <- c(list(spec_version = .tflspec_fn(".spec_version")), y[setdiff(names(y), "spec_version")])
  strsplit(sub("\n$", "", yaml::as.yaml(y, indent.mapping.sequence = TRUE,
                                          handlers = .tflspec_fn(".yaml_out_handlers")())), "\n")[[1L]]
}

# `lines` (YAML) parsed, with an R text (`!r`) as it is
.yaml_parsed <- function(lines) {
  yaml::yaml.load(paste(lines, collapse = "\n"), handlers = list(r = function(x) x))
}

# `new` (the writer's text of the object as it is now, with the keys the writer
# does not write already in it: .keep_study_yml_keys()) over `old` (the file's
# text): the lines of what changed are new's; what did not change is old's
# lines, its comments too; a key `old` has that `new` has not is gone.  Nested
# maps (a block) are merged the same way.  `new` itself when the result would
# not read as `new` does.
.yaml_lines_changed <- function(new, old) {
  new <- as.character(new)
  if (!length(old) || identical(as.character(old), new)) return(new)
  out <- tryCatch(.yaml_merge_level(new, as.character(old), 0L), error = function(e) NULL)
  if (is.null(out) || !.yaml_covers(out, new)) new else out
}

# every key of `new` in `out` with its value, and nothing else but what `out` kept
# from the old text (never a key the change took away)
.yaml_covers <- function(out, new) {
  o <- tryCatch(.yaml_parsed(out), error = function(e) NULL)
  n <- tryCatch(.yaml_parsed(new), error = function(e) NULL)
  if (is.null(o) && is.null(n)) return(TRUE)
  if (!is.list(o) || !is.list(n)) return(FALSE)
  all(names(n) %in% names(o)) && all(vapply(names(n), function(k) identical(o[[k]], n[[k]]), NA))
}

.yaml_merge_level <- function(new, old, indent) {
  cn <- .yaml_key_chunks(new, indent)
  co <- .yaml_key_chunks(old, indent)
  if (!length(co) && !length(cn)) return(new)
  if (!length(co) || !length(cn)) stop("no keys")
  # (the lines before the first key: the file's)
  first <- function(x, ch) {
    n <- length(ch[[1L]])
    at <- match(ch[[1L]][1L], x)
    if (is.na(at)) 0L else at - 1L
  }
  head <- old[seq_len(first(old, co))]
  val <- function(chunk) tryCatch(.yaml_parsed(sub("^[[:space:]]+", "", chunk[!grepl("^[[:space:]]*#", chunk)])),
                                  error = function(e) NULL)
  keys <- names(co)
  res <- list()
  for (k in keys) {
    if (k %in% names(cn)) {
      a <- co[[k]]
      b <- cn[[k]]
      same <- !is.null(vo <- val(a)) && identical(vo, val(b))
      if (same) {
        res[[k]] <- a
      } else {
        res[[k]] <- .yaml_chunk_changed(b, a, indent)
      }
    }
    # (a key `new` has not: the change takes it away)
  }
  # (a key only the new text has: after the key before it there)
  for (i in seq_along(cn)) {
    k <- names(cn)[i]
    if (k %in% names(res)) next
    prev <- rev(names(cn)[seq_len(i - 1L)])
    prev <- prev[prev %in% names(res)]
    pos <- if (length(prev)) match(prev[1L], names(res)) else 0L
    res <- append(res, stats::setNames(list(cn[[k]]), k), after = pos)
  }
  c(head, unlist(res, use.names = FALSE))
}

# A key's new lines `b` over its old `a`: the comment lines above the old
# key stay when `b` has none; a block map is merged by its keys, else `b`
.yaml_chunk_changed <- function(b, a, indent) {
  cm <- function(x) grepl("^[[:space:]]*#", x)
  up_a <- a[seq_len(sum(cumsum(!cm(a)) == 0L))]
  up_b <- b[seq_len(sum(cumsum(!cm(b)) == 0L))]
  ka <- a[length(up_a) + 1L]
  kb <- b[length(up_b) + 1L]
  body_a <- a[-seq_len(length(up_a) + 1L)]
  body_b <- b[-seq_len(length(up_b) + 1L)]
  above <- if (length(up_b)) up_b else up_a
  block <- grepl("^[^[:space:]#][^:]*:[[:space:]]*(#.*)?$", sub(paste0("^", strrep(" ", indent)), "", ka)) &&
    grepl(":[[:space:]]*$", kb) && length(body_a) && length(body_b) && !grepl("^[[:space:]]*-", body_a[1L])
  if (block) {
    ind2 <- nchar(sub("^( *).*$", "\\1", body_a[which(nzchar(trimws(body_a)))[1L]]))
    inner <- tryCatch(.yaml_merge_level(body_b, body_a, ind2), error = function(e) NULL)
    if (!is.null(inner)) return(c(above, ka, inner))
  }
  # (a key of one line: its comment at the end of the line stays when the value is another)
  if (length(a) == length(up_a) + 1L && length(b) == length(up_b) + 1L && grepl("[[:space:]]#", ka)) {
    bare <- sub("[[:space:]]+#.*$", "", ka)
    return(c(above, paste0(kb, substring(ka, nchar(bare) + 1L))))
  }
  c(above, b)
}

# ---- a change of the study's object -----------------------------------------------

# The planner with the study's object changed by `edit` (a function of the
# study object, giving the study object): the object the planner's spec holds
# now (.spec_now(): the view's edits taken in first), then written and shown
# by .spec_set_study_part() for each part that changed.
.spec_study_edit <- function(p, edit) {
  if (is.null(p$spec)) stop("The planner has no YAML spec.", call. = FALSE)
  p <- .spec_ensure(p)
  sp <- .spec_now(p)
  p$spec <- sp
  attr(p, "changed") <- NULL
  new <- edit(sp$study)
  parts <- .study_object_parts[!vapply(.study_object_parts, function(k) identical(new[[k]], sp$study[[k]]), NA)]
  p$spec$study <- new
  .spec_set_study_part(p, parts)
}

# The view's study facts (the study row's settings, the setup code, the study
# sheets of the ARD, the study's tokens) made again from the spec's object, and
# the base with it (so the bridge does not take them back).  Read-only for the
# screens: nobody in R/ assigns them (tests/testthat/test-study-object.R).
.spec_view_study <- function(p) {
  sp <- p$spec
  v <- .planner_from_spec(.spec_study_lean(sp$study, list()), list())
  for (k in names(v$study)) {
    if (!identical(p$study[[k]], v$study[[k]])) p$study[[k]] <- v$study[[k]]
  }
  # (a study key the object has no more: not set)
  gone <- setdiff(intersect(names(p$study), c(.study_own_settings, "rounding")), names(v$study))
  for (k in gone) p$study[[k]] <- NA_character_
  p$setup <- v$setup
  for (s in c("datasets", "populations", "study")) {
    if (!identical(p$ard[[s]], v$ard[[s]])) p$ard[[s]] <- v$ard[[s]]
  }
  tk <- p$sheets$tokens
  if (is.data.frame(tk) && "output_id" %in% names(tk)) {
    mine <- v$sheets$tokens
    mine <- if (is.data.frame(mine)) mine[is.na(mine$output_id), , drop = FALSE] else mine
    p$sheets$tokens <- rbind(mine, tk[!is.na(tk$output_id), , drop = FALSE])
    rownames(p$sheets$tokens) <- NULL
  }
  if (!is.null(p$spec$base)) p$spec$base <- .planner_body(p)
  p
}

