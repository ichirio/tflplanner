# The template cards' "(none)" (`!unset`, tflspec::tfl_unset()): a template
# argument takes it as its default or as a report's value, and the field says
# so and sets it.  tpl_widget() (R/srv_add_report.R) draws the field as it
# always did, from a value that is NULL where the argument is unset; this
# puts "(none)" on it afterwards:
#   * a select / selectize: the same "(none)" button on its label's line as
#     every field; "(none)" shown as its value while unset (an item then
#     only: the button is the one way to choose it);
#   * a text / number / list field: the value reads "(none)" when unset, and
#     the small "(none)" button under it writes it;
#   * a flag: the switch off with a "(none)" note, and the same button (the
#     button hidden while the note is on);
#   * a table: drawn empty with the "(none)" note, and the same button, which
#     empties the table (its rows typed again are a value again).
# The words in the screen's language; a field gives back either word
# (.is_none_text()), an item of a select the value "(none)".
# Not where .tpl_none_ok() says no (a required argument, or one tflspec
# marks `unset: "stop"`), nor on the columns
# field (its own table).  What an input then gives is read by .tpl_value().

.tpl_none_selects <- c("levels", "vars", "var", "chips", "choice", "choices",
                       "pick", "picks")
.tpl_none_buttons <- c("text", "number", "flag", "list", "lines", "table")

# Whether an argument takes "(none)": not a required one (it cannot be left
# out), nor one tflspec says cannot be left unset (its `unset` "stop", which
# tflspec gives every required one too); NULL or NA, a template not yet
# marked, still takes it.  The field offers it and reads it back by this
# rule alone (.tpl_none_wrap(), .tpl_value(), .tpl_field_arg()).
.tpl_none_ok <- function(prm) {
  !isTRUE(prm$required) && !identical(as.character(prm$unset)[1L], "stop")
}

.tpl_none_wrap <- function(w, input_id, type, prm, none, t = identity) {
  if (!.tpl_none_ok(prm)) return(w)
  if (type %in% .tpl_none_selects) {
    w <- .tpl_none_class(w, "tpl-none-sel")
    if (none) {
      q <- htmltools::tagQuery(w)
      sel <- q$find("select")
      # (shiny writes a select's options as one piece of HTML: "(none)" put
      # in front of it, the selected mark moved to it)
      old <- paste(vapply(sel$selectedTags()[[1L]]$children, as.character, ""), collapse = "
")
      old <- gsub("(<option[^>]*?) selected(=\"[^\"]*\")?([ >])", "\\1\\3", old, perl = TRUE)
      item <- as.character(shiny::tags$option(value = .none_word, selected = NA, t(.none_word)))
      sel$empty()$append(shiny::HTML(paste(item, old, sep = "
")))
      w <- q$resetSelected()$allTags()
    }
    row <- shiny::div(
      class = "none-row",
      .none_btn(t, onclick = sprintf("event.preventDefault(); tplNone('%s', this)", input_id)))
    return(htmltools::tagList(w, row))
  }
  if (!type %in% .tpl_none_buttons) return(w)
  if (identical(type, "table")) {
    # (the note and the button inside the field: an edit of the table takes the note off)
    return(htmltools::tagAppendChild(.tpl_none_class(w, "tpl-tbl-field"), shiny::div(
      class = "none-row",
      .none_btn(t, onclick = sprintf("event.preventDefault(); tplNone('%s', this)", input_id)),
      shiny::span(class = paste("none-note", if (none) "none-on"), t(.none_word)))))
  }
  if (identical(type, "flag")) {
    w <- .tpl_none_class(w, "tpl-flag-field")
  } else if (none) {
    q <- htmltools::tagQuery(w)
    if (type %in% c("list", "lines")) {
      q$find("textarea")$empty()$append(t(.none_word))
    } else {
      inp <- q$find("input")$removeAttrs(c("value", if (identical(type, "number")) "type"))
      inp$addAttrs(value = t(.none_word), type = if (identical(type, "number")) "text")
    }
    w <- q$allTags()
  }
  row <- shiny::div(
    class = "none-row",
    .none_btn(t, onclick = sprintf("event.preventDefault(); tplNone('%s', this)", input_id)),
    if (identical(type, "flag")) shiny::span(class = paste("none-note", if (none) "none-on"), t(.none_word)))
  htmltools::tagList(w, row)
}
# (htmltools::tagQuery() walks the whole field, a third of the time of drawing
# it: only for what is inside it.  The class goes into the one there is: a second
# one would have the attributes written in another order)
.tpl_none_class <- function(w, class) {
  if (!inherits(w, "shiny.tag")) return(htmltools::tagQuery(w)$addClass(class)$allTags())
  all <- paste(c(htmltools::tagGetAttribute(w, "class"), class), collapse = " ")
  w$attribs <- w$attribs[!(names(w$attribs) %in% "class" & duplicated(names(w$attribs)))]
  w$attribs$class <- all
  w
}

# A switch drawn for a "(none)" is off, and says FALSE as it is drawn (and
# drawn again, after any other field's write): that is no edit.  Only a switch
# moved by hand says off -- its <id>__none input then FALSE (.none_js) -- and
# is written as FALSE.  `none_in` the <id>__none input (NULL: never moved).
.tpl_flag_off_drawn <- function(type, val, shown, none_in) {
  identical(type, "flag") && .is_unset(shown) && isFALSE(val) && !isFALSE(none_in)
}

# A switch moved by hand off its "(none)" -- its <id>__none input FALSE
# (.none_js), the report's value still the "(none)" -- is an edit, never a
# card's old value said back: .tpl_stale_say() does not hold it back, even
# when the value is the one the "(none)" replaced a moment ago.
.tpl_flag_moved_off_none <- function(type, shown, none_in) {
  identical(type, "flag") && .is_unset(shown) && isFALSE(none_in)
}

# A table drawn for a "(none)" is empty, and says so as it is drawn: no edit
# (rows typed into it are one)
.tpl_table_none_drawn <- function(type, val, shown) {
  identical(type, "table") && .is_unset(shown) && is.null(val)
}
