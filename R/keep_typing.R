# A template card drawn again while a field of it is typed in.  A value sent
# when its field is left can change the card around it (the field's badge, its
# Revert, its place among the folded ones), and the card then comes back whole
# -- a moment after the next field has the focus.  What is typed there and not
# sent yet stays, with the focus and the caret: the field that takes the old
# one's place (the same id) has them, before the next key.
#   - only text the page has not sent: a value sent (left, or Enter) is the
#     server's to show, as it took it
#   - the new field, bound, would say the text at once, half typed: that one is
#     held back; it is said when the field is left, as any other
#   - the field is the one that has the focus when the card is replaced, not
#     when its answer came (most answers leave the card on the page)
#   - not kept: a number no number yet ("-", its text cannot be read), and the
#     text of another report
# The page step's form (page_form) is such a card too: its fields (R/page_form.R)
# are known by their data-key, say what they hold by their own `change` (no
# shiny input), so the text typed and not left yet is put in again and said
# by a `change` when the field is left or Enter is pressed.
.keep_typing_js <- "
(function() {
  // (.text_unless_typed(): a text the app fills by itself)
  $(document).on('shiny:connected', function() {
    Shiny.addCustomMessageHandler('tfl-text-unless-typed', function(x) {
      var el = document.getElementById(x.id);
      if (!el || el.value !== x.was) return;
      // (as Shiny's own update of an input: said to be the server's, no one's
      // typing -- R/form_subject.R refused it, as typed too early)
      $(el).trigger($.Event('shiny:updateinput', {message: {value: x.value}}));
      el.value = x.value;
      $(el).trigger('change');
    });
  });
  var CARDS = /^(tpl_card|page_form$)/, sent = {}, held = null, at = null, seen = {};
  // (a template card, the page's form; the rows of a condition, R/condition_builder.R)
  function card(out) { return CARDS.test(out.id || '') || !!$(out).closest('.tfl-cond').length; }
  function report() { return document.body.getAttribute('data-rp-id'); }
  // (a page field, by its last `change`: left, or Enter.  Only what a person
  // typed is not said: a text the app put in it, a refused one shown again,
  // is the server's own)
  $(document).on('input', '.pg-in', function() { this.rpTyped = true; });
  $(document).on('change', '.pg-in', function() { this.rpTyped = false; this.rpSaid = this.value; });
  function said(el) {
    if (el.classList.contains('pg-in')) {
      return !el.rpTyped || el.value === (el.rpSaid === undefined ? el.defaultValue : el.rpSaid);
    }
    return el.value === (el.id in sent ? sent[el.id] : el.defaultValue);
  }
  // (a field is known by its id, a page field by its data-key)
  function ident(el) {
    return el.id || (el.classList.contains('pg-in') && el.getAttribute('data-key') ?
      'pg:' + el.getAttribute('data-key') : '');
  }
  function find(out, id) {
    if (id.indexOf('pg:') !== 0) return document.getElementById(id);
    var k = id.slice(3), all = out.querySelectorAll('.pg-in');
    for (var i = 0; i < all.length; i++) if (all[i].getAttribute('data-key') === k) return all[i];
    return null;
  }
  function typed(el) {
    return el && ident(el) && (el.tagName === 'TEXTAREA' ||
      (el.tagName === 'INPUT' && /^(text|number|search)$/.test(el.type)));
  }
  $(document).on('focusin', function(e) {
    at = typed(e.target) ? {el: e.target, report: report()} : null;
  });
  $(document).on('focusout', function(e) {
    // (left, or sent by Enter, before it was bound: said as usual)
    if (held && e.target.id === held.id) held = null;
    // (taken off the page is not left)
    var was = at;
    setTimeout(function() {
      if (was && at === was && was.el.isConnected && document.activeElement !== was.el) at = null;
    }, 0);
  });
  $(document).on('keydown', function(e) {
    if (held && e.target.id === held.id && e.key === 'Enter') held = null;
  });
  // (a field of the column header's grid as the server drew it, never said
  // before, says nothing back: no input, and no pass of the server for it.
  // The server takes a field not said as the report has it, header_inputs().
  // One said before -- the same id -- is said: the server holds that text)
  function drawn(el) {
    if (!el || !el.closest || !el.closest('.rp-hgrid-wrap')) return false;
    if (el.tagName === 'SELECT') return el.selectedIndex >= 0 && el.options[el.selectedIndex].defaultSelected;
    if (el.type === 'checkbox') return el.checked === el.defaultChecked;
    return el.value === el.defaultValue;
  }
  $(document).on('shiny:inputchanged', function(e) {
    if (e.binding && !(e.name in sent) && drawn(e.el)) {
      e.preventDefault();
      return;
    }
    if (held && e.name === held.id) {
      held = null;
      e.preventDefault();
      return;
    }
    sent[e.name] = e.value === null || e.value === undefined ? '' : String(e.value);
  });
  function keep(old, now) {
    var sel = null, mine;
    if (old.validity && old.validity.badInput) return;
    try { sel = [old.selectionStart, old.selectionEnd]; } catch (err) { sel = null; }
    if (!said(old)) {
      now.value = old.value;
      if (now.classList.contains('pg-in')) {
        // (a page field says its text by `change`: when left, or at Enter.
        // The browser does so itself where the user typed on, so it goes
        // first, and what it said is not said again.  Taken off the page, or
        // the window left, is not the field left)
        now.rpTyped = true;
        var send = function() {
          setTimeout(function() {
            if (now.isConnected && !said(now)) $(now).trigger('change');
          }, 0);
        };
        $(now).on('blur', function() { if (document.activeElement !== now) send(); })
          .on('keydown', function(e) { if (e.key === 'Enter') send(); });
      } else if (now.closest('.tfl-cond')) {
        // (one said while it is typed is said as it comes back)
        $(now).trigger('input');
      } else {
        mine = held = {id: now.id};
        setTimeout(function() { if (held === mine) held = null; }, 2000);
      }
    }
    now.focus({preventScroll: true});
    try { if (sel && sel[0] !== null) now.setSelectionRange(sel[0], sel[1]); } catch (err) {}
  }
  // (the browser says the `change` of a field that is taken off the page while
  // typed in, too: for a page field, held back until it is known whether it was
  // left or taken off -- its text then goes on in the new field)
  var going = null;
  document.addEventListener('change', function(e) {
    var el = e.target;
    if (!going || el !== going || !e.isTrusted) return;
    going = null;
    e.stopImmediatePropagation();
    setTimeout(function() { if (el.isConnected) $(el).trigger('change'); }, 0);
  }, true);
  $(document).on('shiny:value', function(e) {
    var out = e.target;
    if (card(out) && at && at.el.classList.contains('pg-in') && out.contains(at.el)) going = at.el;
    if (!card(out) || seen[out.id]) return;
    // (one for each card, for as long as the page is there)
    seen[out.id] = new MutationObserver(function() {
      if (!at || at.el.isConnected || at.report !== report()) return;
      if (document.activeElement && document.activeElement !== document.body) return;
      var now = find(out, ident(at.el));
      if (typed(now) && out.contains(now)) keep(at.el, now);
    });
    seen[out.id].observe(out, {childList: true, subtree: true});
  });
})();
"

# A text field filled by the app itself (a suggested name, a folder found, a
# reply that empties the question), no button pressed for it: only while it
# holds what the server knows of it.  The server may have been busy for
# seconds; what was typed meanwhile is the person's, and stays.
.text_unless_typed <- function(session, id, value) {
  was <- shiny::isolate(session$input[[id]])
  x <- list(id = session$ns(id), was = as.character(was %||% ""), value = as.character(value))
  # (after what this flush draws, as an update of an input)
  session$onFlushed(function() session$sendCustomMessage("tfl-text-unless-typed", x), once = TRUE)
  invisible()
}

# An edit (`h`, a grid's input) made on a drawing of the grid that is not the
# one shown now (its key `key`): TRUE, and it is not taken -- the rows may be
# others by now.  Said, where a person typed it: a value never goes silently.
.grid_old <- function(h, key, notify, t) {
  if (identical(h$params$planner_key, key)) return(FALSE)
  if (.grid_changed(h)) {
    notify(t("This table was drawn again just as you typed: your last change is not in it. Please put it in once more."), "warning")
  }
  TRUE
}

# A grid that is drawn again by its own edits: the next edit, made before the
# new drawing is on the page, comes from the grid of before with both edits in
# it.  `took(h, p, id)` after an edit is written (`p` the planner written, `id`
# the report); `next_of(h, p, id)`: TRUE for an edit of that same grid, with
# nothing else changed since -- its rows are taken.
.grid_own_edits <- function() {
  last <- NULL
  list(
    took = function(h, p, id) last <<- list(key = h$params$planner_key, p = p, id = id),
    next_of = function(h, p, id) {
      !is.null(last) && identical(h$params$planner_key, last$key) && identical(id, last$id) && identical(p, last$p)
    })
}

# A grid drawn again by what was done beside it, its rows the same: an edit of
# the drawing before is of these rows too.  `drew(key, id, d)` as it is drawn;
# `same(h, id, d)`: were the rows of the drawing `h` comes from these ones?
.grid_same_rows <- function() {
  shown <- list()
  list(
    drew = function(key, id, d) shown <<- utils::head(c(list(list(key = key, id = id, d = d)), shown), 5L),
    same = function(h, id, d) {
      any(vapply(shown, function(x) {
        identical(h$params$planner_key, x$key) && identical(x$id, id) && identical(x$d, d)
      }, NA))
    })
}

# An edit that says something: a grid drawn again says its spare row's cells
# too, each from nothing to nothing (a change is row, column, before, after)
.grid_changed <- function(h) {
  one <- function(x) if (is.null(x) || is.na(x)) "" else as.character(x)
  any(vapply(h$changes$changes, function(ch) {
    length(ch) < 4L || !identical(one(ch[[3L]]), one(ch[[4L]]))
  }, NA))
}
