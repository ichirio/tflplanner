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

# The marks (a red edge and the label's colour), the first one scrolled into
# sight, and their removal when the field changes; the server sends
# {mark: [ids], all: [ids]}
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
});
"

.dlg_mark_css <- "
.modal-body .rp-missing > label, .modal-body .rp-missing > .control-label { color: #dc3545; }
.modal-body .rp-missing .selectize-input, .modal-body .rp-missing .form-control { border-color: #dc3545; }
"
