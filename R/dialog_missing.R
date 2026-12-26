# The deciding button of a dialog (OK, Create, Save ...) stays pressable
# (tfl_dev spec/tflplanner/03-define.md 3-2-10).  Pressed with a required
# field empty, it creates and saves nothing, keeps the dialog open, says which
# fields are missing (each by its label) and marks them (3-2-10-1); a mark goes
# away when the field is filled.  One way for every dialog: the server part is
# dlg_require() (app_server(), R/srv_study.R), the pure part is below.

# Is a field's value empty: NULL, NA, all-blank text, or no choice
.dlg_empty <- function(x) {
  if (is.null(x) || !length(x)) return(TRUE)
  if (is.character(x)) return(all(is.na(x) | !nzchar(trimws(x))))
  all(is.na(x))
}

# The required fields still empty, as their input ids named by label.
# `fields`: a named character vector, input id = label; `input`: a list (or
# `input`) holding the values.
.dlg_missing <- function(fields, input) {
  if (!length(fields)) return(character())
  keep <- vapply(names(fields), function(id) .dlg_empty(input[[id]]), NA)
  fields[keep]
}

# "Fill in the required fields: A, B." -- `t` is the translator
.dlg_message <- function(labels, t = identity) {
  sprintf(if (length(labels) > 1L) t("Fill in the required fields: %s.")
          else t("Fill in the required field: %s."),
          paste(labels, collapse = ", "))
}

# The marks and the message to the open dialog: the message inside it, above
# its buttons -- a toast lay over them (#1203 G8).  `mark`: the ids marked,
# `all`: the ids cleared first, `msg`: the text (NULL: none, the one shown
# taken away).
.dlg_say <- function(session, mark = character(), all = mark, msg = NULL) {
  session$sendCustomMessage("rp-dlg-mark", list(all = as.list(all), mark = as.list(mark), msg = msg))
}

# The marks (a red edge and the label's colour), the first one scrolled into
# sight, the message above the dialog's buttons, and their removal when the
# field changes; the server sends {mark: [ids], all: [ids], msg: text}
.dlg_mark_js <- "
$(document).on('shiny:connected', function() {
  var tie = function(id) {
    var el = $('#' + id);
    return el.closest('.form-group, .shiny-input-container');
  };
  Shiny.addCustomMessageHandler('rp-dlg-mark', function(x) {
    (x.all || []).forEach(function(id) {
      $('#' + id).removeClass('is-invalid');
      tie(id).removeClass('rp-missing');
    });
    (x.mark || []).forEach(function(id) {
      $('#' + id).addClass('is-invalid');
      tie(id).addClass('rp-missing');
    });
    // (the message: in the dialog, before its buttons, #1203 G8)
    var m = $('.modal.show').last();
    m.find('.rp-dlg-msg').remove();
    if (x.msg && m.length) {
      var say = $('<div>').addClass('rp-dlg-msg').attr('role', 'alert').text(x.msg);
      var foot = m.find('.modal-footer');
      if (foot.length) foot.prepend(say); else m.find('.modal-body').append(say);
    }
    // (the first one brought into sight: a long dialog scrolls, #1203 G8)
    var first = (x.mark || [])[0];
    var g = first ? tie(first) : $();
    if (g.length && g[0].scrollIntoView) g[0].scrollIntoView({block: 'nearest'});
  });
});
$(document).on('input change', '.modal-body .is-invalid, .modal-body .rp-missing', function() {
  var f = $(this).closest('.rp-missing');
  $(this).removeClass('is-invalid');
  f.removeClass('rp-missing').find('.is-invalid').removeClass('is-invalid');
  var m = $(this).closest('.modal');
  if (!m.find('.rp-missing, .is-invalid').length) m.find('.rp-dlg-msg').remove();
});
"

.dlg_mark_css <- "
.modal-body .rp-missing > label, .modal-body .rp-missing > .control-label { color: #dc3545; }
.modal-body .rp-missing .selectize-input, .modal-body .rp-missing .form-control { border-color: #dc3545; }
.rp-dlg-msg { color: #b02a37; font-size: .875rem; margin-right: auto; flex: 1 1 12rem; }
.modal-body > .rp-dlg-msg { margin-top: .5rem; }
"
