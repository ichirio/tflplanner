# The groups of a template's arguments: what each of them shapes.  A group is
# an object of the argument's own step -- a data row, an analysis, a function
# of the content -- read from where "{name}" stands in the definition,
# directly or by way of its `derive:`.  No template says a group of its own.

# The names a value of a definition reads: "{name}" (not "{{name}}", a token
# of the report's own), in its texts and its keys
.tpl_reads <- function(x) {
  if (is.list(x)) return(unique(c(.tpl_reads(names(x)), unlist(lapply(unname(x), .tpl_reads)))))
  x <- as.character(unlist(x))
  m <- regmatches(x, gregexpr("(?<![{])[{][A-Za-z][A-Za-z0-9_.]*[}](?![}])", x, perl = TRUE))
  unique(gsub("[{}]", "", as.character(unlist(m))))
}

# ... of a derived value: an `each:` entry's own names ({id}, {where}: the
# columns of the rows it goes through) are no arguments
.tpl_reads_derived <- function(d, cols) {
  out <- .tpl_reads(d)
  if (is.list(d) && !is.null(d$each)) {
    from <- .tpl_reads(d$each)
    out <- setdiff(out, setdiff(c("item", "index", unlist(cols[from])), from))
  }
  out
}

# The group of each argument of `def` (tflspec's record of a definition):
# a named character vector, "<step>:<id>" of the one object of its step it
# shapes, "common" when it shapes several of them, or none of its own step.
# One shared by just two, one always there and one made only when an argument
# asks for it (`when:`), stays with the one always there.
.tpl_arg_groups <- function(def) {
  prm <- def$params
  der <- def$derive
  cols <- lapply(prm, function(x) names(x$columns))
  full <- function(x, seen = character()) {
    r <- unique(x)
    more <- setdiff(intersect(r, names(der)), seen)
    unique(c(intersect(r, names(prm)), unlist(lapply(more, function(k) {
      full(.tpl_reads_derived(der[[k]], cols), c(seen, more))
    }))))
  }
  obj <- .tpl_objects(def)
  uses <- lapply(obj$entry, function(e) full(.tpl_reads(e)))
  vapply(names(prm), function(a) {
    k <- which(obj$step == as.character(prm[[a]]$step %||% "")[1L] & vapply(uses, function(u) a %in% u, NA))
    always <- unique(obj$key[k][!obj$when[k]])
    k <- unique(obj$key[k])
    if (length(k) == 2L && length(always) == 1L) k <- always
    if (length(k) == 1L) k else "common"
  }, "")
}

# The objects a definition makes, in its order: a data frame of `step`,
# `key` ("<step>:<id>"; a content item's "content:<function>"), `id`, `fn` (a
# content item's function), `label` (as the definition says it), `when` (made
# only when an argument asks) and `entry`
.tpl_objects <- function(def) {
  one <- function(step) {
    lapply(Filter(is.list, def[[step]] %||% list()), function(e) {
      fn <- if (identical(step, "content")) setdiff(names(e), c("id", "when"))[1L]
      id <- as.character(e[["id"]] %||% fn)[1L]
      list(step = step, id = id, fn = fn %||% NA_character_,
           label = as.character(unlist(e$label) %||% NA)[1L], when = !is.null(e$when), entry = e)
    })
  }
  x <- c(one("data"), one("analysis"), one("content"))
  get <- function(k, kind) vapply(x, function(o) o[[k]], kind)
  out <- data.frame(step = get("step", ""), id = get("id", ""), fn = get("fn", ""),
                    label = get("label", ""), when = get("when", NA))
  # (a function's items are one group: the cells of the counts and those of
  # the events)
  out$key <- sprintf("%s:%s", out$step, ifelse(is.na(out$fn), out$id, out$fn))
  out$entry <- lapply(x, function(o) o$entry)
  out
}

# The groups of the arguments `nm` drawn in one step, in order: the common
# ones first, then an object at a time as the definition has them.  A list of
# list(key, args, id, title): the words of the heading and the id after them.
# `groups`: .tpl_arg_groups(); `obj`: .tpl_objects()
.tpl_group_list <- function(groups, obj, nm, lang = "en") {
  t <- function(x) tr(x, lang)
  g <- stats::setNames(groups[nm], nm)
  g[is.na(g)] <- "common"
  keys <- c("common", unique(obj$key))
  lapply(keys[keys %in% g], function(k) {
    o <- obj[match(k, obj$key), ]
    fn <- !is.na(o$fn)
    title <- if (identical(k, "common")) t("Common") else if (fn) t(.tpl_fn_word(o$fn)) else
      if (!is.na(o$label)) t(o$label) else o$id
    list(key = k, args = names(g)[g == k], title = title, when = isTRUE(o$when),
         id = if (!identical(k, "common")) if (fn) o$fn else o$id)
  })
}

# ... of the template `name` as the study has it; NULL when its definition
# cannot be read, or when it makes nothing the arguments could be told apart
# by (the common ones only): the arguments are drawn without frames.  The
# groups are kept with the definition they came from
.tpl_groups_cache <- new.env(parent = emptyenv())
.tpl_groups_of <- function(name, study_dir, nm, lang = "en") {
  def <- tryCatch(.tflspec_fn(".tpl_def")(name, study_dir), error = function(e) NULL)
  if (is.null(def)) return(NULL)
  key <- paste(name, collapse = "+")
  hit <- .tpl_groups_cache[[key]]
  if (is.null(hit) || !identical(hit$def, def)) {
    hit <- list(def = def, groups = .tpl_arg_groups(def), objects = .tpl_objects(def))
    .tpl_groups_cache[[key]] <- hit
  }
  out <- .tpl_group_list(hit$groups, hit$objects, nm, lang)
  if (!identical(vapply(out, `[[`, "", "key"), "common")) out
}

# What a content function's arguments shape, in a word
.tpl_fn_words <- c(
  table_plan = "Rows and columns", plan_cells = "Cells", plan_sort = "Order of the rows",
  plan_labels = "Labels of the rows", plan_col_header = "Column header", plan_total = "Total column",
  plan_compare = "Comparison columns", plan_columns = "Columns", plan_nest = "Rows under each other",
  plan_paginate_rows = "Pages", plan_paginate_group = "Pages", plan_paginate_cols = "Pages across",
  plan_empty = "No record", normalize_ard = "Rows of the ARD", plan_append = "Summary rows",
  plan_levels = "Order of the values", plan_stub = "Row label column", plan_blanks = "Blank rows",
  plan_hide = "Columns not printed", plan_listing = "Columns of the listing",
  plan_row_group = "Groups of rows", plan_style = "Looks", rework = "Rework of the data")
# (a function with none -- a company's own, say -- is its name)
.tpl_fn_word <- function(fn) if (fn %in% names(.tpl_fn_words)) .tpl_fn_words[[fn]] else fn

# The arguments of a step, a frame a group: its heading, the arguments kept on
# top (`up`), the others folded in it (`low`).  `row(a, upper)` draws one.
.tpl_groups_ui <- function(groups, up, row, open = function(key) FALSE, lang = "en") {
  t <- function(x) tr(x, lang)
  lapply(groups, function(g) {
    top <- intersect(g$args, up)
    low <- setdiff(g$args, up)
    fold <- paste0("tpl_open_", gsub("[^A-Za-z0-9]", "_", g$key))
    head <- shiny::tagList(
      shiny::tags$span(class = "rp-card-title", g$title),
      if (length(g$id)) shiny::tags$span(class = "rp-group-id", paste0("(", g$id, ")")))
    fields <- function() shiny::div(class = "mt-2", lapply(low, row, upper = FALSE))
    # (nothing of it on top: the group is its heading, opened by a press)
    if (!length(top)) {
      return(shiny::tags$details(
        class = "rp-card rp-card-open rp-arg-group", `data-group` = g$key,
        open = if (isTRUE(open(fold))) NA,
        ontoggle = sprintf("Shiny.setInputValue('%s', this.open)", fold),
        shiny::tags$summary(class = "rp-arg-group-line", head,
                            shiny::tags$span(class = "small", sprintf("(%d)", length(low)))),
        shiny::div(class = "rp-card-body", fields())))
    }
    shiny::div(
      class = "rp-card rp-card-open rp-arg-group", `data-group` = g$key,
      shiny::div(class = "rp-card-head", head),
      shiny::div(
        class = "rp-card-body",
        lapply(top, row, upper = TRUE),
        if (length(low)) shiny::tags$details(
          class = "mt-1", open = if (isTRUE(open(fold))) NA,
          ontoggle = sprintf("Shiny.setInputValue('%s', this.open)", fold),
          shiny::tags$summary(class = "small", sprintf("%s (%d)", t("More settings"), length(low))),
          fields())))
  })
}
