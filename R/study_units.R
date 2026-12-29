# What a study is made of, unit by unit, as its SPEC has it (tflplanner#1513,
# step 7): the one way two states of a study are compared and merged -- a save
# over another session's, unsaved changes over files changed outside, files
# taken in.  A unit is a field of the study, a key of study.yml, data.yml or
# options.yml, an entry of the report list, a report, or a file that has no
# object writer.  Its name is what the messages say (.part_labels()).

# A report as a unit: its object, its file's lines and its place
.report_unit <- function(sp, id) {
  rel <- sp$where[[id]]
  list(output = sp$outputs[[id]], text = sp$text[[rel]], file = rel)
}

# The keys of study.yml that are the study's fields, or the save's own notes
.study_yml_not_units <- function() c(.study_fields(), "spec_version", "created", "updated", "tflplanner")

# The files a unit of their own: those no object writer has
.plain_files <- function(sp) {
  own <- c(unname(unlist(sp$where)), .study_file(),
           vapply(c("toc", "data", "options"), tflspec::.study_path, "", USE.NAMES = FALSE))
  f <- setdiff(names(sp$text), own)
  # (the study's copy of its series: written by its own screen, .other_edits())
  f[!.is_series_file(f)]
}

# A study's units, a named list (`sp`: its spec, read from its files, say).
# The attribute `ids`: the list's order
.study_units <- function(s, sp = .spec_now(s$planner)) {
  if (is.null(sp)) stop("The study has no YAML spec.", call. = FALSE)
  part <- function(kind, x, names = base::names(x)) stats::setNames(x[names], paste0(kind, ":", names, recycle0 = TRUE))
  st <- sp$study
  toc <- st$toc %||% list()
  e <- toc$outputs %||% list()
  ids <- .toc_ids(e)
  yml <- st$study %||% list()
  out <- c(
    stats::setNames(lapply(.study_fields(), function(k) s$meta[[k]]), paste0("meta:", .study_fields())),
    part("study", yml, setdiff(names(yml), .study_yml_not_units())),
    part("data", st$data %||% list()),
    part("options", st$options %||% list()),
    part("toc", toc, setdiff(names(toc), "outputs")),
    stats::setNames(e, paste0("entry:", ids, recycle0 = TRUE)),
    stats::setNames(lapply(names(sp$outputs), .report_unit, sp = sp), paste0("report:", names(sp$outputs), recycle0 = TRUE)),
    part("file", sp$text, .plain_files(sp)))
  # (a key that says nothing is as one that is not there)
  out <- out[lengths(out) > 0L]
  attr(out, "ids") <- ids
  out
}

# (the order of the report list: both sides', a unit of its own)
.order_unit <- "order:list"

.unit_kind <- function(name) sub(":.*$", "", name)
.unit_id <- function(name) sub("^[^:]*:", "", name)

.is_report_unit <- function(x) is.list(x) && inherits(x[["output"]], "tfl_output")

# Two values of a unit the same: as they are, or as their file says them (a
# number typed is a double, the same number read an integer).  A report's file
# is the same with its lines and its place too; `meaning`: a file's comments,
# form and place left out
.same_unit <- function(a, b, meaning = FALSE) {
  if (identical(a, b)) return(TRUE)
  if (is.null(a) || is.null(b)) return(FALSE)
  if (.is_report_unit(a) && .is_report_unit(b)) {
    if (!meaning && !identical(a[c("text", "file")], b[c("text", "file")])) return(FALSE)
    return(identical(a$output, b$output) || identical(.output_lines(a$output), .output_lines(b$output)))
  }
  # (a file with no object writer: its lines)
  if (meaning && is.character(a) && length(a) > 1L) {
    return(identical(.yaml_norm(.yaml_strict(a)), .yaml_norm(.yaml_strict(b))))
  }
  identical(.unit_yaml(a), .unit_yaml(b))
}
.same_units <- function(a, b, names, ...) vapply(names, function(n) .same_unit(a[[n]], b[[n]], ...), NA, USE.NAMES = FALSE)

.unit_yaml <- function(x) yaml::as.yaml(x, handlers = tflspec::.yaml_out_handlers())

# A report's lines as tflspec writes it
.output_lines <- function(o) {
  f <- tempfile("tflplanner-output", fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  tflspec::tfl_write_output(o, f)
  readLines(f, encoding = "UTF-8", warn = FALSE)
}

# The names of the units two studies' units differ in (`...`: .same_unit()'s)
.changed_units <- function(a, b, ...) {
  k <- union(names(a), names(b))
  k <- k[!.same_units(a, b, k, ...)]
  # (the order of the reports both have)
  ids <- attr(a, "ids")
  now <- attr(b, "ids")
  c(k, if (!identical(ids[ids %in% now], now[now %in% ids])) .order_unit)
}

# The reports among units' names: a report's own, its entry of the list
.unit_reports <- function(names) unique(.unit_id(names[.unit_kind(names) %in% c("report", "entry")]))

# What is answered as one thing, a key for each of the units `names`: a report's
# file and its entry of the list; a report renamed and the one it was
# (`renamed`: .renames())
.unit_wholes <- function(names, renamed = NULL) {
  of <- .unit_kind(names) %in% c("report", "entry")
  id <- .unit_id(names)
  key <- stats::setNames(nm = unique(c(id[of], names(renamed), renamed)))
  # (one report's old id can be another's new one: they go together)
  for (from in names(renamed)) key[key == key[[renamed[[from]]]]] <- key[[from]]
  names[of] <- paste0("report:", key[id[of]], recycle0 = TRUE)
  names
}

# A unit both sides changed, in different places: both changes; NULL when they
# changed the same place (or it is no map)
.both_changes <- function(mine, base, other) {
  if (is.null(mine) || is.null(base) || is.null(other)) return(NULL)
  if (.is_report_unit(mine)) {
    o <- .both_changes(unclass(mine$output), unclass(base$output), unclass(other$output))
    file <- if (identical(other$file, base$file)) mine$file else if (identical(mine$file, base$file)) other$file
    if (is.null(o) || is.null(file)) return(NULL)
    class(o) <- class(mine$output)
    # (over the lines with the more comments; lines that do not merge, or that
    # would lose a comment one side wrote or both have, are for the person)
    notes <- lapply(list(mine = mine, base = base, other = other), function(u) .yaml_comments(u$text))
    text <- .yaml_lines_changed(.output_lines(o), (if (length(notes$other) < length(notes$mine)) mine else other)$text)
    must <- c(setdiff(c(notes$mine, notes$other), notes$base), intersect(notes$mine, notes$other))
    if (!is.null(attr(text, "unmerged")) || length(setdiff(must, .yaml_comments(text)))) return(NULL)
    return(list(output = o, text = text, file = file))
  }
  if (!.is_map(mine) || !.is_map(base) || !.is_map(other)) return(NULL)
  a <- .merge3(mine, base, other)
  b <- .merge3(other, base, mine)
  if (.same_unit(a, b)) a
}

# What `other` changed since `base`, for `mine` (three studies' units): list(
# take = the units to put into `mine` (a NULL: taken away), clash = the names
# of those both changed in the same place, `ids` = other's order of the list,
# `reorder` = its order is another than base's, mine's is not).  What is one
# thing (.unit_wholes()) is asked about whole: when a part of it clashes, or one
# side took a part away and the other changed any.
.merge_units <- function(base, mine, other, renamed = NULL) {
  take <- list()
  clash <- character()
  all <- unique(c(names(other), names(base), names(mine)))
  theirs <- all[!.same_units(other, base, all)]
  for (k in theirs[!.same_units(other, mine, theirs)]) {
    if (.same_unit(mine[[k]], base[[k]])) {
      take[k] <- list(other[[k]])
    } else {
      both <- .both_changes(mine[[k]], base[[k]], other[[k]])
      if (is.null(both)) clash <- c(clash, k) else take[[k]] <- both
    }
  }
  whole <- .unit_wholes(all, renamed)
  for (w in unique(whole[all %in% theirs])) {
    k <- all[whole == w]
    away <- !all(intersect(k, names(base)) %in% intersect(names(mine), names(other)))
    if (!any(k %in% clash) && !(away && !all(.same_units(mine, base, k)))) next
    k <- k[!.same_units(other, mine, k)]
    take[k] <- NULL
    clash <- union(clash, k)
  }
  ids <- lapply(list(base = base, mine = mine, other = other), attr, "ids")
  all3 <- Reduce(intersect, ids)
  order_of <- function(x) x[x %in% all3]
  moved <- !identical(order_of(ids$other), order_of(ids$base))
  mine_moved <- !identical(order_of(ids$mine), order_of(ids$base))
  if (moved && mine_moved && !identical(order_of(ids$other), order_of(ids$mine))) clash <- c(clash, .order_unit)
  list(take = take, clash = clash, ids = ids$other, reorder = moved && !mine_moved)
}

# The study with units put in (`take`: by name, a NULL takes the unit away):
# each through its object's one writer.  `ids`, `reorder`: where a new entry of
# the list goes, and whether the list takes that order (.merge_units());
# `renamed`: the renames either side has made (.renames())
.put_units <- function(s, take, ids = NULL, reorder = FALSE, renamed = NULL) {
  if (!length(take) && !reorder) return(s)
  kind <- .unit_kind(names(take))
  of <- function(k) {
    x <- take[kind %in% k]
    stats::setNames(x, .unit_id(names(x)))
  }
  for (k in names(of("meta"))) s$meta[[k]] <- of("meta")[[k]] %||% NA_character_
  p <- .spec_in_step(s$planner)
  listed <- names(.toc_entries(p))
  if (length(of("file"))) p <- .put_plain_files(p, of("file"), s$path)
  reports <- of("report")
  if (any(kind %in% c("study", "data", "options"))) {
    p <- .spec_study_edit(p, function(study) {
      for (part in c("study", "data", "options")) {
        x <- of(part)
        for (k in names(x)) study[[part]][[k]] <- x[[k]]
      }
      study
    })
  }
  for (id in names(reports)) p <- .put_report_unit(p, id, reports[[id]])
  entries <- of("entry")
  if (length(entries) || length(of("toc")) || reorder) {
    toc <- p$spec$study$toc %||% list()
    e <- .toc_entries(p)
    for (k in names(of("toc"))) toc[[k]] <- of("toc")[[k]]
    e[names(entries)[vapply(entries, is.null, NA)]] <- NULL
    new <- Filter(Negate(is.null), entries)
    # (a new one after the one before it in the other's list)
    old <- intersect(listed, names(e))
    e[names(new)] <- new
    at <- .ids_after(old, setdiff(names(e), old), ids %||% names(new))
    # (the order of the other: what it does not have stays after the one before it)
    if (reorder) at <- .ids_after(intersect(ids, at), setdiff(at, ids), at)
    p$spec$study$toc <- toc
    # (an entry renamed, or named as it was again, keeps its lines)
    to <- c(renamed, stats::setNames(names(renamed), renamed))
    p <- .spec_set_toc(p, e[at], renamed = to[names(to) %in% setdiff(listed, at) & to %in% setdiff(at, listed)])
  }
  s$planner <- .carry_renames(p, renamed)
  s
}

# `ids` with each of `more` after the one before it in `all`
.ids_after <- function(ids, more, all) {
  for (i in more) {
    before <- intersect(rev(all[seq_len(match(i, all, nomatch = length(all) + 1L) - 1L)]), ids)
    ids <- append(ids, i, if (length(before)) match(before[1L], ids) else 0L)
  }
  ids
}

# A report's file as another state has it: its object, its own lines (its
# comments too) and its place; the view's rows from it
.put_report_unit <- function(p, id, u) {
  if (is.null(u)) return(.spec_set_output(p, id, NULL))
  p <- .spec_set_output(p, id, u$output)
  rel <- p$spec$where[[id]]
  p$spec$text[[rel]] <- NULL
  p$spec$where[[id]] <- u$file
  p$spec$text[[u$file]] <- u$text
  p
}

# Files with no object writer (spec/defaults.yml ...) put in as text (NULL: taken
# away), and the study read again with them, its view too
.put_plain_files <- function(p, files, root) {
  text <- p$spec$text
  for (f in names(files)) text[[f]] <- files[[f]]
  sp <- .spec_from_text(text, root)
  sp$origin <- p$spec$origin
  .put_other_edits(.planner_of_spec(sp, p$spec$meta), .other_edits(p))
}

# The planner of a spec read, its view made from it
.planner_of_spec <- function(sp, meta) {
  p <- .study_spec_keys(.planner_from_spec(sp$study, sp$outputs))
  attr(p, "not_converted") <- NULL
  p$spec <- sp
  p$spec$copy <- .study_series_md5(sp$study$dir)
  .spec_rebase(.spec_codelist_refs(p), meta)
}

# What a planner holds unsaved that is no unit: the edits its save writes into
# the study's copy of its series -- the Page tab's, the series card's, and the
# copy's texts the Study tab changed
.other_edits <- function(p) {
  text <- p$spec$text[.is_series_file(names(p$spec$text))]
  list(style_edits = p$style_edits, series_edits = p$series_edits, text = if (length(text)) text,
       kept = p$kept)
}
.put_other_edits <- function(p, e) {
  for (k in c("style_edits", "series_edits", "kept")) p[[k]] <- e[[k]]
  for (f in names(e$text)) p$spec$text[[f]] <- e$text[[f]]
  if (length(e$text)) p$spec$text <- p$spec$text[sort(names(p$spec$text), method = "radix")]
  p
}

# The file of the study's copy each of the edits `e` (.other_edits()) goes into
.edit_files <- function(e) {
  at <- function(series) file.path(tflspec::.study_path("series"), series)
  list(style_edits = vapply(names(e$style_edits), function(k) {
         tflspec::.series_template_file(at(sub("/.*$", "", k)), sub("^[^/]*/", "", k))
       }, "", USE.NAMES = FALSE),
       series_edits = vapply(names(e$series_edits), function(s) tflspec::.series_spec_file(at(s)), "", USE.NAMES = FALSE),
       text = names(e$text))
}

# Does the study `now` hold anything `saved` does not?  The one comparison: of
# the draft's offer, of its writing and of "unsaved changes".  An edit of the view
# that its spec does not have yet is one: the spec is not worked out for the answer.
.unsaved <- function(now, saved) {
  if (!identical(.spec_meta(now$meta), .spec_meta(saved$meta))) return(TRUE)
  p <- now$planner
  q <- saved$planner
  if (identical(p, q)) return(FALSE)
  if (!identical(.other_edits(p), .other_edits(q))) return(TRUE)
  view <- function(x) .put_other_edits(.planner_body(x), NULL)
  in_step <- function(x) !is.null(x$spec$base) && identical(view(x), view(x$spec$base))
  if (!in_step(p) || !in_step(q)) return(TRUE)
  length(.changed_units(.study_units(now, p$spec), .study_units(saved, q$spec))) > 0L
}

# Three states of a study: `mine` (a draft, a session's unsaved changes) and
# `now` (the definition files taken in) were both made from `base`.  list(study
# = `now` with what `mine` changed, conflicts = the units both changed in one
# place, left as `now` has them, mine = the study with `mine`'s of those).
# `files`: the files that differ (.spec_diff()): one of the study's copy of its
# series `mine` edits too is changed by both
.merge_studies <- function(base, mine, now, files = NULL) {
  here <- .study_units(mine)
  renamed <- .renames(mine$planner)
  m <- .merge_units(.study_units(base), .study_units(now), here, renamed)
  theirs <- now$planner
  edits <- rest <- .other_edits(mine$planner)
  at <- .edit_files(edits)
  both <- intersect(unlist(at), files$file[files$status %in% c("changed", "removed")])
  for (k in names(at)) rest[[k]] <- if (!all(at[[k]] %in% both)) edits[[k]][!at[[k]] %in% both]
  now$planner <- .put_other_edits(now$planner, rest)
  out <- .put_units(now, m$take, m$ids, m$reorder, renamed)
  # (kept rows: by report and sheet, as a save's merge)
  kept <- function(s) {
    s$planner <- .kept_merge(base$planner, s$planner, theirs, .spec_now(s$planner))
    s
  }
  out <- kept(out)
  clash <- c(m$clash, paste0("file:", both, recycle0 = TRUE))
  keep <- if (length(clash)) {
    k <- setdiff(m$clash, .order_unit)
    s <- .put_units(out, stats::setNames(here[k], k), m$ids, .order_unit %in% m$clash, renamed)
    # (`edits` has this session's own kept rows: merged again, so what the other
    # changed stays, and by the reports of `s`, whose header may be off again)
    s$planner <- .put_other_edits(s$planner, edits)
    kept(s)
  }
  list(study = out, conflicts = clash, mine = keep)
}

# The units in words, one each: the report, the field, the key and its file
.part_labels <- function(parts) {
  kind <- .unit_kind(parts)
  name <- .unit_id(parts)
  file <- c(study = .study_file(), data = "data.yml", options = "options.yml", toc = "toc.yml")
  out <- ifelse(kind %in% names(file), sprintf("%s (%s)", name, file[kind]), name)
  # (in the app's language: these are shown on the import screens)
  rep <- kind %in% c("report", "entry")
  out[rep] <- sprintf(tr("report %s"), name[rep])
  out[parts == .series_part] <- tr("the study's look (its copy of its series, spec/series/)")
  out[parts %in% .order_unit] <- tr("the order of the report list")
  unname(out)
}
# ... as one text, each once
.part_names <- function(parts) paste(unique(.part_labels(parts)), collapse = ", ")
