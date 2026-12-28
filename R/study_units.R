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
.study_yml_not_units <- function() c(.study_fields(), "spec_version", "created", "updated")

# The files a unit of their own: those no object writer has
.plain_files <- function(sp) {
  own <- c(unname(unlist(sp$where)), .study_file(),
           vapply(c("toc", "data", "options"), tflspec::.study_path, "", USE.NAMES = FALSE))
  f <- setdiff(names(sp$text), own)
  # (the study's copy of its series: written by its own screen, not merged)
  f[!startsWith(f, paste0(study_layout()[["spec"]], "/series/"))]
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

# Two values of a unit the same: as they are, or as their file says them (a
# number typed is a double, the same number read an integer)
.same_unit <- function(a, b) {
  if (identical(a, b)) return(TRUE)
  if (is.null(a) || is.null(b)) return(FALSE)
  if (is.list(a) && inherits(a$output, "tfl_output") && is.list(b) && inherits(b$output, "tfl_output")) {
    return(identical(a$output, b$output) || identical(a$text, b$text) ||
             identical(.output_lines(a$output), .output_lines(b$output)))
  }
  identical(.unit_yaml(a), .unit_yaml(b))
}

.unit_yaml <- function(x) yaml::as.yaml(x, handlers = tflspec::.yaml_out_handlers())

# A report's lines as tflspec writes it
.output_lines <- function(o) {
  f <- tempfile("tflplanner-output", fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  tflspec::tfl_write_output(o, f)
  readLines(f, encoding = "UTF-8", warn = FALSE)
}

# The names of the units two studies' units differ in
.changed_units <- function(a, b) {
  k <- union(names(a), names(b))
  k <- k[!vapply(k, function(n) .same_unit(a[[n]], b[[n]]), NA)]
  # (the order of the reports both have)
  ids <- attr(a, "ids")
  now <- attr(b, "ids")
  c(k, if (!identical(ids[ids %in% now], now[now %in% ids])) .order_unit)
}

# The reports among units' names: a report's own, its entry of the list
.unit_reports <- function(names) unique(.unit_id(names[.unit_kind(names) %in% c("report", "entry")]))

# A unit both sides changed, in different places: both changes; NULL when they
# changed the same place (or it is no map)
.both_changes <- function(mine, base, other) {
  if (is.null(mine) || is.null(base) || is.null(other)) return(NULL)
  if (inherits(mine$output, "tfl_output")) {
    o <- .both_changes(unclass(mine$output), unclass(base$output), unclass(other$output))
    if (is.null(o)) return(NULL)
    class(o) <- class(mine$output)
    return(list(output = o, text = .output_lines(o), file = mine$file))
  }
  if (!.is_map(mine) || !.is_map(base) || !.is_map(other)) return(NULL)
  a <- .merge3(mine, base, other)
  b <- .merge3(other, base, mine)
  if (.same_unit(a, b)) a
}

# What `other` changed since `base`, for `mine` (three studies' units): list(
# take = the units to put into `mine` (a NULL: taken away), clash = the names
# of those both changed in the same place, `ids` = other's order of the list,
# `reorder` = its order is another than base's, mine's is not)
.merge_units <- function(base, mine, other) {
  take <- list()
  clash <- character()
  for (k in union(names(other), names(base))) {
    if (.same_unit(other[[k]], base[[k]]) || .same_unit(other[[k]], mine[[k]])) next
    if (.same_unit(mine[[k]], base[[k]])) {
      take[k] <- list(other[[k]])
    } else {
      both <- .both_changes(mine[[k]], base[[k]], other[[k]])
      if (is.null(both)) clash <- c(clash, k) else take[[k]] <- both
    }
  }
  # (a report and its entry in the list are answered together: its label is in both)
  asked <- .unit_reports(clash)
  with <- intersect(names(take), c(paste0("report:", asked, recycle0 = TRUE), paste0("entry:", asked, recycle0 = TRUE)))
  take[with] <- NULL
  clash <- c(clash, with)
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
# the list goes, and whether the list takes that order (.merge_units())
.put_units <- function(s, take, ids = NULL, reorder = FALSE) {
  if (!length(take) && !reorder) return(s)
  kind <- .unit_kind(names(take))
  of <- function(k) {
    x <- take[kind %in% k]
    stats::setNames(x, .unit_id(names(x)))
  }
  for (k in names(of("meta"))) s$meta[[k]] <- of("meta")[[k]] %||% NA_character_
  p <- .spec_in_step(s$planner)
  if (length(of("file"))) p <- .put_plain_files(p, of("file"), s$path)
  if (any(kind %in% c("study", "data", "options"))) {
    p <- .spec_study_edit(p, function(study) {
      for (part in c("study", "data", "options")) {
        x <- of(part)
        for (k in names(x)) study[[part]][[k]] <- x[[k]]
      }
      study
    })
  }
  listed <- names(.toc_entries(p))
  reports <- of("report")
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
    p <- .spec_set_toc(p, e[at])
  }
  s$planner <- p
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

# Files with no object writer (spec/defaults.yml ...) put in as text, and the
# study read again with them
.put_plain_files <- function(p, files, root) {
  text <- p$spec$text
  for (f in names(files)) text[[f]] <- files[[f]]
  new <- .spec_from_text(text, root)
  new[c("base", "meta")] <- p$spec[c("base", "meta")]
  p$spec <- new
  p
}

# Three states of a study: `mine` (a draft, a session's unsaved changes) and
# `now` (the definition files taken in) were both made from `base`.  list(study
# = `now` with what `mine` changed, conflicts = the units both changed in one
# place, left as `now` has them, mine = the study with `mine`'s of those)
.merge_studies <- function(base, mine, now) {
  here <- .study_units(mine)
  m <- .merge_units(.study_units(base), .study_units(now), here)
  out <- .put_units(now, m$take, m$ids, m$reorder)
  keep <- if (length(m$clash)) {
    k <- setdiff(m$clash, .order_unit)
    .put_units(out, stats::setNames(here[k], k), m$ids, .order_unit %in% m$clash)
  }
  list(study = out, conflicts = m$clash, mine = keep)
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
