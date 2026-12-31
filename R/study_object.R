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

# ---- the lines of what changed (the one merge of a YAML text, #1513) -----------------
#
# A study file's text is the writer's lines of the object where something
# changed, and the file's own lines where nothing did: a key whose value is the
# same keeps its lines and its comments; a block is merged key by key, a list of
# maps entry by entry (by the entry's first key, as toc.yml's reports are).
# "The same" is the text of each scalar, not what YAML makes of it: Y is not
# true, 01 is not 1, 1.0 is not 1, ~ is not null.

# `lines` (YAML) read with every scalar kept as its text (marked: a plain `Y` is
# not the string "Y"), a tag (`!r`) kept as the tag's text
.yaml_strict <- function(lines) {
  txt <- function(x) structure(as.character(x), plain = TRUE)
  h <- list(r = function(x) structure(as.character(x), tag = "r"),
            unset = function(x) structure("", tag = "unset"))
  for (n in c("int", "int#hex", "int#oct", "int#na", "float", "float#fix", "float#exp", "float#base60",
              "float#inf", "float#neginf", "float#nan", "bool#yes", "bool#no", "null",
              "timestamp", "timestamp#ymd", "timestamp#iso8601", "timestamp#spaced")) h[[n]] <- txt
  # safe: a file's own lines, joined to be read
  yaml::yaml.load(paste(lines, collapse = "\n"), handlers = h)
}

# a read YAML with the keys of every map in one order; in a condition (`where:`) a
# plain scalar is its text, as tflspec reads it (`SAFFL: Y` and `SAFFL: 'Y'` are one condition)
.yaml_norm <- function(x, in_where = FALSE) {
  if (is.list(x)) {
    nm <- names(x)
    x <- lapply(seq_along(x), function(i) .yaml_norm(x[[i]], in_where || isTRUE(nm[i] %in% .where_args)))
    names(x) <- nm
    if (!is.null(nm)) x <- x[order(names(x), method = "radix")]
  } else if (in_where && is.character(x)) {
    attr(x, "plain") <- NULL
  }
  x
}

# A merge that cannot be done for a reason that is known (a flow map, keys that are
# not a line each, a list with no id): the caller writes the new lines of that
# part and says so
.yaml_unmerged <- function(why) {
  stop(structure(class = c("tfl_yaml_unmerged", "error", "condition"), list(message = why, call = NULL)))
}

# `new` (the writer's text of the object as it is now, with the keys the writer
# does not write already in it: .keep_study_yml_keys()) over `old` (the file's
# text): the lines of what changed are new's; what did not change is old's
# lines, its comments too; a key `old` has that `new` has not is gone.  The
# result read is `new` read (order aside), or it is `new`, with the attribute
# `unmerged` (why) -- the comments of the old text are then not kept.
.yaml_lines_changed <- function(new, old) {
  new <- as.character(new)
  # (a new text that cannot be read is no text to write: it stops here)
  want <- .yaml_norm(.yaml_strict(new))
  if (!length(old) || identical(as.character(old), new)) return(new)
  out <- tryCatch(.yaml_merge_level(new, as.character(old), 0L),
                  tfl_yaml_unmerged = function(e) structure(new, unmerged = conditionMessage(e)))
  if (!is.null(attr(out, "unmerged"))) return(out)
  # (the merged text must read as the new one; if it does not, the merge is at fault --
  # lines of the old file that do not fit the change -- and the new text is written whole)
  # safe: a merge that does not read is taken below: the new text is written whole
  got <- tryCatch(.yaml_norm(.yaml_strict(out)), error = function(e) NULL)
  if (is.null(got) || !identical(got, want)) {
    return(structure(new, unmerged = "the old file's lines did not merge with the change"))
  }
  out
}

# A part of a text that reads as a whole: one that does not read by itself (a line of a
# quoted text that begins with # is taken for a comment) cannot be merged by its parts
.yaml_part <- function(lines) {
  tryCatch(.yaml_strict(lines), error = function(e) .yaml_unmerged("lines that do not read by themselves"))
}

.yaml_merge_level <- function(new, old, indent) {
  cn <- .yaml_key_chunks(new, indent)
  co <- .yaml_key_chunks(old, indent)
  if (!length(co) && !length(cn)) return(new)
  if (!length(co) || !length(cn)) .yaml_unmerged("a map with no key on one side")
  # (the lines before the first key are the file's)
  head <- old[seq_len(match(co[[1L]][1L], old) - 1L)]
  # (the comment at the top of a file stays at the top when the first key is not
  # the first any more -- `spec_version:` put in front, the first key taken away)
  n_top <- sum(cumsum(!.yaml_comment(co[[1L]])) == 0L)
  if (indent == 0L && n_top && !identical(names(cn)[1L], names(co)[1L])) {
    head <- c(head, co[[1L]][seq_len(n_top)])
    co[[1L]] <- co[[1L]][-seq_len(n_top)]
  }
  # one key's value as read, without the indent its lines have
  val <- function(chunk) {
    x <- chunk[!grepl("^[[:space:]]*#", chunk)]
    .yaml_part(substring(x, indent + 1L))
  }
  res <- list()
  for (k in names(co)) {
    # (a key `new` has not: the change takes it away)
    if (!k %in% names(cn)) next
    same <- identical(.yaml_norm(val(co[[k]])), .yaml_norm(val(cn[[k]])))
    res[[k]] <- if (same) co[[k]] else .yaml_chunk_changed(cn[[k]], co[[k]], indent)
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
  # (the comment lines after the last key, at the end of the file or the block, are the old text's)
  last <- co[[length(co)]]
  at <- match(last[1L], old) + length(last)
  tail <- if (at <= length(old)) old[at:length(old)]
  c(head, unlist(res, use.names = FALSE), tail)
}

.yaml_comment <- function(x) grepl("^[[:space:]]*#", x)

# A key's new lines `b` over its old `a` (comment lines above the key included):
# a block map is merged by its keys, a list of maps by its entries, a value of
# one line keeps the comment at the end of the old line; else `b`
.yaml_chunk_changed <- function(b, a, indent) {
  n_up <- function(x) sum(cumsum(!.yaml_comment(x)) == 0L)
  up_a <- a[seq_len(n_up(a))]
  up_b <- b[seq_len(n_up(b))]
  ka <- a[length(up_a) + 1L]
  kb <- b[length(up_b) + 1L]
  body_a <- a[-seq_len(length(up_a) + 1L)]
  body_b <- b[-seq_len(length(up_b) + 1L)]
  above <- if (length(up_b)) up_b else up_a
  open <- function(k) grepl(":[[:space:]]*(#.*)?$", k)
  if (open(ka) && open(kb) && length(body_a) && length(body_b)) {
    first <- function(x) x[which(nzchar(trimws(x)) & !.yaml_comment(x))[1L]]
    ind <- function(x) nchar(sub("^( *).*$", "\\1", first(x)))
    inner <- tryCatch(
      if (grepl("^ *- ", first(body_a)) && grepl("^ *- ", first(body_b))) {
        .yaml_list_changed(body_b, body_a)
      } else if (!grepl("^ *- ", first(body_a)) && !grepl("^ *- ", first(body_b))) {
        .yaml_merge_level(body_b, body_a, ind(body_a))
      },
      tfl_yaml_unmerged = function(e) NULL)
    if (!is.null(inner)) return(c(above, ka, inner))
  }
  # (a key of one line: its comment at the end of the line stays)
  if (length(a) == length(up_a) + 1L && length(b) == length(up_b) + 1L && grepl("[[:space:]]#", ka)) {
    bare <- sub("[[:space:]]+#.*$", "", ka)
    return(c(above, paste0(kb, substring(ka, nchar(bare) + 1L))))
  }
  c(above, b)
}

# The entries of a list of maps (`- id: x`, then the entry's keys): each entry's
# lines from the comment lines above its dash, `head` the lines before the
# first, `ind` the column of the keys
.yaml_entries <- function(body) {
  dash <- grep("^ *- ", body)
  if (!length(dash)) .yaml_unmerged("no entry")
  at <- nchar(sub("^( *)- .*$", "\\1", body[dash[1L]]))
  dash <- dash[startsWith(body[dash], paste0(strrep(" ", at), "- "))]
  from <- vapply(dash, function(i) {
    while (i > 1L && .yaml_comment(body[i - 1L])) i <- i - 1L
    as.integer(i)
  }, 0L)
  to <- c(from[-1L] - 1L, length(body))
  list(head = body[seq_len(from[1L] - 1L)], items = Map(function(x, y) body[x:y], from, to), ind = at + 2L)
}

# an entry's lines with its `- ` as spaces, and back
.yaml_undash <- function(x, indent) {
  i <- grep("^ *- ", x)[1L]
  x[i] <- paste0(strrep(" ", indent), substring(x[i], indent + 1L))
  x
}
.yaml_dash <- function(x, indent) {
  i <- which(nzchar(trimws(x)) & !grepl("^[[:space:]]*#", x))[1L]
  x[i] <- paste0(strrep(" ", indent - 2L), "- ", substring(x[i], indent + 1L))
  x
}

# A changed key's lines (`new`) with the comment at the end of its old line
.yaml_with_note <- function(new, old, was) {
  if (length(new) != 1L || length(old) != 1L || !grepl("[[:space:]]#", old)) return(new)
  bare <- sub("[[:space:]]+#.*$", "", old)
  # safe: a line that does not read alone takes no comment over
  v <- tryCatch(.yaml_strict(trimws(bare))[[1L]], error = function(e) NULL)
  if (identical(v, was)) paste0(new, substring(old, nchar(bare) + 1L)) else new
}

# One entry's old lines with its changed keys' lines (`chunks`, the
# writer's), the keys gone left out and the new ones at its end
.yaml_item_changed <- function(lines, was, chunks, now, indent) {
  mine <- .yaml_key_chunks(.yaml_undash(lines, indent), indent)
  if (!setequal(names(mine), names(was)) || !all(names(now) %in% names(chunks))) .yaml_unmerged("an entry's keys are not one line each")
  # (the blank and comment lines after the last key: the entry's end)
  last <- mine[[length(mine)]]
  n <- max(which(nzchar(trimws(last)) & !grepl("^[[:space:]]*#", last)))
  end <- last[-seq_len(n)]
  mine[[length(mine)]] <- last[seq_len(n)]
  above <- function(x) x[seq_len(which(!grepl("^[[:space:]]*#", x))[1L] - 1L)]
  keep <- lapply(intersect(names(mine), names(now)), function(k) {
    if (identical(.yaml_norm(was[k]), .yaml_norm(now[k]))) return(mine[[k]])
    up <- above(mine[[k]])
    c(up, .yaml_with_note(chunks[[k]], mine[[k]][setdiff(seq_along(mine[[k]]), seq_along(up))], was[[k]]))
  })
  more <- chunks[setdiff(names(now), names(mine))]
  .yaml_dash(c(unlist(keep), unlist(more, use.names = FALSE), end), indent)
}

# A list of maps' lines `new` over `old`, entry by entry on the first key of an
# entry (the id: `id`, `dataset`): an entry with the same value keeps its lines,
# one that changed keeps its old lines but for the keys that changed
# (.yaml_item_changed()), a new one is its new lines, one that is not in `new` is gone
.yaml_list_changed <- function(new, old) {
  eo <- .yaml_entries(old)
  en <- .yaml_entries(new)
  parse <- function(e) lapply(e$items, function(x) {
    y <- .yaml_part(.yaml_undash(x[!.yaml_comment(x)], e$ind))
    if (!is.list(y) || is.null(names(y))) .yaml_unmerged("an entry that is not a map")
    y
  })
  vo <- parse(eo)
  vn <- parse(en)
  id <- names(vo[[1L]])[1L]
  key <- function(v) vapply(v, function(e) if (is.null(e[[id]])) NA_character_ else as.character(e[[id]])[1L], "")
  ko <- key(vo)
  kn <- key(vn)
  if (anyNA(ko) || anyNA(kn) || anyDuplicated(ko) || anyDuplicated(kn)) .yaml_unmerged("entries with no one id")
  shift <- function(x) ifelse(nzchar(x), paste0(strrep(" ", eo$ind), substring(x, en$ind + 1L)), x)
  # (an entry whose id is another and the rest the same is the old one, renamed)
  at <- match(kn, ko)
  rest <- function(e) .yaml_norm(e[setdiff(names(e), id)])
  for (n in which(is.na(at))) {
    free <- setdiff(seq_along(ko)[vapply(vo, function(e) identical(rest(e), rest(vn[[n]])), NA)], at)
    if (length(free)) at[n] <- free[1L]
  }
  # (the blank lines after the last entry end the list, not that entry: a new entry
  # goes before them)
  n_old <- length(eo$items)
  last <- eo$items[[n_old]]
  k_end <- max(which(nzchar(trimws(last))))
  end <- last[-seq_len(k_end)]
  eo$items[[n_old]] <- last[seq_len(k_end)]
  items <- lapply(seq_along(kn), function(n) {
    k <- at[n]
    if (is.na(k)) return(.yaml_dash(shift(.yaml_undash(en$items[[n]], en$ind)), eo$ind))
    if (identical(.yaml_norm(vo[[k]]), .yaml_norm(vn[[n]]))) return(eo$items[[k]])
    chunks <- lapply(.yaml_key_chunks(.yaml_undash(en$items[[n]], en$ind), en$ind), shift)
    tryCatch(.yaml_item_changed(eo$items[[k]], vo[[k]], chunks, vn[[n]], eo$ind),
             tfl_yaml_unmerged = function(e) .yaml_dash(shift(.yaml_undash(en$items[[n]], en$ind)), eo$ind))
  })
  c(eo$head, unlist(items), end)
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
  # safe: here the view is made from the object
  p$setup <- v$setup
  for (s in c("datasets", "populations", "study")) {
    # safe: here the view is made from the object
    if (!identical(p$ard[[s]], v$ard[[s]])) p$ard[[s]] <- v$ard[[s]]
  }
  # safe: here the view is made from the object
  tk <- p$sheets$tokens
  if (is.data.frame(tk) && "output_id" %in% names(tk)) {
    mine <- v$sheets$tokens
    mine <- if (is.data.frame(mine)) mine[is.na(mine$output_id), , drop = FALSE] else mine
    # safe: here the view is made from the object
    p$sheets$tokens <- rbind(mine, tk[!is.na(tk$output_id), , drop = FALSE])
    # safe: here the view is made from the object
    rownames(p$sheets$tokens) <- NULL
  }
  if (!is.null(p$spec$base)) p$spec$base <- .planner_body(p)
  p
}

# ---- what a save says of the study ------------------------------------------------

# The planner with what a save itself says put into its study object and study.yml's
# text, the file's other lines as they are: the study's fields `meta` has another of
# than the object (`p$spec$meta`), and the two places of study_layout() the view says
# and the object does not yet.  With either, when the study was created and updated and
# by which tflplanner.  The view's other edits are left for .spec_sync(), which then
# finds nothing of these to do; a planner with no spec, or one never in step, is as it is.
.spec_put_study <- function(p, meta) {
  sp <- p$spec
  if (is.null(sp$base)) return(p)
  m <- .spec_meta(meta)
  fields <- names(m)[!vapply(names(m), function(k) identical(m[[k]], sp$meta[[k]]), NA)]
  places <- Filter(function(k) !identical(p$study[[k]], sp$base$study[[k]]), .study_keys$report)
  if (!length(fields) && !length(places)) return(p)
  st <- sp$study$study
  for (k in fields) st[[k]] <- if (!is.na(m[[k]])) m[[k]]
  for (k in places) {
    st$settings[[k]] <- if (!is.na(p$study[[k]])) p$study[[k]]
    sp$base$study[[k]] <- p$study[[k]]
  }
  st$created <- meta$created %||% st$created %||% format(Sys.Date())
  st$updated <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  st$tflplanner <- as.character(utils::packageVersion("tflplanner"))
  sp$study$study <- st
  old <- sp$text[[.study_file()]]
  text <- .yaml_lines_changed(.keep_study_yml_keys(.study_object_lines(sp$study, "study"), old)$lines, old)
  attr(text, "unmerged") <- NULL
  sp$text[[.study_file()]] <- text
  sp$meta <- m
  p$spec <- sp
  p
}
