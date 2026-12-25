# A form's value counts only for the subject the form was shown for (8-7-8).
#
# The server owns the subject: the report really open, the study open.  The
# page stamps each part of a covered area (an element with `data-rp-forms`,
# the kind of its subject) with the subject it was drawn for, and what the
# user types or presses there goes to the server with that stamp.
# .form_values(), Shiny's input handler for such values, compares the two
# before any observer runs: a stale one never becomes an input, so that
# nothing fires, and the screen says so (8-7-8-1).  From the choice of another
# report until the server has answered it, the page covers the form: it takes no
# key and no click (8-7-8-2); text typed just before the choice is sent first
# (8-7-8-3).
#
# A value without a stamp is taken: what the server sets, what a control says
# when it is drawn, a test's session$setInputs(); a tab, too (which view is
# shown is no edit).
#
# options(tflplanner.form_subject = FALSE) switches it off;
# options(tflplanner.form_refused_file = ), or the environment variable
# TFLPLANNER_FORM_REFUSED_FILE, names a file each refusal goes to.

# Marks a tag of the page as an area of forms of a kind of subject
.forms_of <- function(tag, kind) htmltools::tagAppendAttributes(tag, `data-rp-forms` = kind)

.form_subject_js <- "
(function() {
  var KINDS = {}, want = {}, wantAt = 0, dirty = null, last = null, stamps = {}, asks = 0, asked = {};
  var USER = /^(input|change|click|dblclick|key|mouse|pointer|touch|focusout|blur|drag|drop|paste|cut)/;
  var UNITS = '.shiny-html-output, .html-widget-output, .datatables, .shiny-input-container, .action-button';
  // the area an element is in, and the part of it that is drawn at once: the
  // nearest output, else the field itself
  function area(el) {
    for (var x = el; x && x.getAttribute; x = x.parentElement) if (x.hasAttribute('data-rp-forms')) return x;
    return null;
  }
  function drawn(el) { return /shiny-html-output|html-widget-output|datatables/.test(el.className || ''); }
  function unit(el) {
    var u = null;
    for (var x = el; x && x.getAttribute; x = x.parentElement) {
      if (drawn(x)) return x;
      if (!u && $(x).is('.shiny-input-container, .action-button')) u = x;
      if (x.hasAttribute('data-rp-forms')) break;
    }
    return u;
  }
  // (a part drawn for a report names its area once: kept for one that is
  // taken off the page)
  function kindOf(u) {
    if (!u.rpKind) { var a = area(u); if (a) u.rpKind = a.getAttribute('data-rp-forms'); }
    return u.rpKind;
  }
  function parts(fn) {
    $('[data-rp-forms]').each(function() {
      var k = this.getAttribute('data-rp-forms');
      var here = this;
      // (a form inside another has a subject of its own)
      $(here).find(UNITS).addBack(UNITS).each(function() {
        if (area(this) === here && unit(this) === this) fn(this, k);
      });
    });
  }
  // (what comes into a part without a word is for the part's subject: an
  // output drawn anew inside another is given the value the page has of it,
  // a field is put in by a script; in none, for the area's)
  function drawnFor(u) {
    for (var x = u; x && x.getAttribute; x = x.parentElement) {
      if (x.rpFor !== undefined && kindOf(x) === kindOf(u)) return x.rpFor;
      if (x.hasAttribute('data-rp-forms')) break;
    }
  }
  function stamp(u, k) {
    if (KINDS[k] === undefined) return;
    u.rpFor = KINDS[k];
    $(u).removeClass('rp-old');
  }
  // (an output that is to be drawn again is said so by the server, also when
  // it is out of sight: Shiny's class `recalculating`)
  function waits(u) { return $(u).is('.recalculating, .rp-due') || $(u).closest('.recalculating, .rp-due').length > 0; }

  // -- the cover ------------------------------------------------------------
  // One for the whole form (its look: .tpl_css, as the server's own while it
  // opens a report): put on by the page as the user chooses, so also when the
  // server is busy, or as the server says that the subject changed; taken off
  // at the server's answer to a question asked after that, whatever it did --
  // the report open, a question asked, nothing.  A part that waits to be drawn
  // again then and still is of the subject before stays out of sight.
  var covered = null, slow = null;
  function cover(kind) {
    covered = covered || {};
    covered[kind] = true;
    wantAt = asks;
    $('[data-rp-forms=' + kind + ']').prop('inert', true);
    if (kind === 'report') $('body').addClass('rp-choosing');
    if (!slow) slow = setInterval(late, 1000);
    late.since = late.since || Date.now();
    askSoon();
  }
  // (the list marks the report chosen at once, and at the end the one open)
  function mark(subject) {
    var id = subject.split('|').slice(1).join('|');
    $('.rp-picker .rp-item').each(function() { $(this).toggleClass('rp-now', this.getAttribute('data-id') === id); });
  }
  function uncover() {
    if (covered) for (var k in covered) $('[data-rp-forms=' + k + ']').prop('inert', false);
    covered = null;
    want = {};
    clearInterval(slow);
    slow = null;
    late.since = 0;
    $('body').removeClass('rp-choosing rp-choosing-long rp-choosing-lost');
    if (KINDS.report !== undefined) mark(KINDS.report);
    parts(function(u, k) {
      if (drawn(u)) $(u).toggleClass('rp-old', KINDS[k] !== undefined && drawnFor(u) !== KINDS[k] && waits(u));
    });
  }
  // (after 30 s: that the server is still at work, or, when it is not, a way out)
  function late() {
    if (Date.now() - late.since < (window.rpForm.patience || 30000)) return;
    var busy = document.documentElement.classList.contains('shiny-busy');
    $('body').toggleClass('rp-choosing-long', busy).toggleClass('rp-choosing-lost', !busy);
  }
  $(document).on('click', '#rp_choosing_show', uncover);
  $(document).on('shiny:disconnected', uncover);

  // -- a part drawn: for the subject the server has now -------------------
  $(document).on('shiny:value shiny:error', function(e) {
    var k = e.target && e.target.getAttribute && kindOf(e.target);
    if (!k) return;
    if (/rp-due/.test((e.value && e.value.html) || '')) return;
    e.target.rpDrawn = Date.now();
    stamp(e.target, k);
  });
  $(document).on('shiny:updateinput', function(e) {
    var el = e.target, u = unit(el);
    el.rpServer = true;
    setTimeout(function() { el.rpServer = false; }, 50);
    if (e.message && e.message.value !== undefined) el.rpWas = JSON.stringify(e.message.value);
    if (u && !drawn(u) && kindOf(u)) stamp(u, kindOf(u));
  });
  // the rest (fixed fields, a part that is the same for both), in sight or
  // not: once the server, asked after the change, has answered
  function ask() {
    if (!(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected())) return;
    var list = [];
    parts(function(u, k) { if (KINDS[k] !== undefined && drawnFor(u) !== KINDS[k] && !waits(u)) list.push([u, k]); });
    var areas = $('[data-rp-forms]').filter(function() {
      var k = this.getAttribute('data-rp-forms');
      return !drawn(this) && KINDS[k] !== undefined && this.rpFor !== KINDS[k];
    });
    if (!list.length && !areas.length && !covered) return;
    asked[++asks] = {list: list, areas: areas, subject: $.extend({}, KINDS)};
    Shiny.setInputValue('rp_form_ask', asks, {priority: 'event'});
  }
  var askT = null;
  function askSoon() {
    if (!Object.keys(KINDS).length || askT) return;
    askT = setTimeout(function() { askT = null; ask(); }, 60);
  }
  $(document).on('shiny:idle shown.bs.tab shown.bs.collapse shown', askSoon);
  // (a part that comes in sight without an event: a fold, a script)
  setInterval(function() {
    if (!Object.keys(KINDS).length || document.hidden || document.documentElement.classList.contains('shiny-busy')) return;
    ask();
  }, 700);
  $(document).on('shiny:connected', function() {
    Shiny.addCustomMessageHandler('rp-form-subject', function(m) {
      KINDS[m.kind] = m.subject;
      cover(m.kind);
      // (a form that names its report -- the page's -- may be drawn for the one
      // chosen while the app still asks about unsaved changes: it is that one's)
      if (m.kind === 'report') $('[data-pg-target]').each(function() {
        var u = unit(this);
        if (u && kindOf(u) === 'report' && m.subject === studyOf('report') + '|' + this.getAttribute('data-pg-target')) u.rpFor = m.subject;
      });
    });
    Shiny.addCustomMessageHandler('rp-form-answer', function(m) {
      var a = asked[m.n];
      delete asked[m.n];
      if (!a) return;
      a.list.forEach(function(x) {
        if (a.subject[x[1]] === KINDS[x[1]] && x[0].isConnected && !waits(x[0])) stamp(x[0], x[1]);
      });
      a.areas.each(function() {
        var k = this.getAttribute('data-rp-forms');
        if (a.subject[k] === KINDS[k]) this.rpFor = KINDS[k];
      });
      if (covered && m.n > wantAt) uncover();
    });
    Shiny.addCustomMessageHandler('rp-form-refused', function(m) {
      if (Shiny.forgetLastInputValue) Shiny.forgetLastInputValue(m.name);
    });
    // -- each value goes with its stamp: put on as it leaves ---------------
    var app = Shiny.shinyapp, send = app.sendInput;
    app.sendInput = function(values) {
      var mine = null, plain = this.$sendMsg, name;
      for (var key in values) {
        name = key.split(':')[0];
        if (!stamps[name]) continue;
        mine = mine || $.extend({}, values);
        delete mine[key];
        (mine['rp_form_in:rp.form'] = mine['rp_form_in:rp.form'] || []).push(
          $.extend({n: key, v: values[key]}, stamps[name]));
        delete stamps[name];
      }
      if (!mine || !plain) return send.call(this, values);
      this.$sendMsg = function() { return plain.call(this, JSON.stringify({method: 'update', data: mine})); };
      try { return send.call(this, values); } finally { delete this.$sendMsg; }
    };
  });

  // -- what the user does --------------------------------------------------
  function touched(e) {
    var el = e.target;
    if (!el || !el.getAttribute) return;
    var u = unit(el);
    if (u) u.rpUser = Date.now();
    if (e.type === 'input' && u && kindOf(u)) dirty = {el: el, u: u};
    last = {el: el, at: Date.now()};
  }
  // (`input` comes with every way of text: keys, a Japanese input method, drop,
  // undo, the browser's own corrections and filling in)
  ['pointerdown', 'keydown', 'beforeinput', 'input', 'change', 'click', 'compositionstart', 'drop', 'paste'].forEach(function(ev) {
    document.addEventListener(ev, touched, true);
  });
  // A stale value is said unless it is known that no user made it: what a
  // field says first, once it is bound, or says again; what a part sends when
  // nothing in it was touched since it was drawn (a grid that fills up its rows,
  // a table's state); the rows a grid says it has loaded (rhandsontable: no
  // changes; an edit names them), a table's view (DT: its rows shown, its search)
  $(document).on('shiny:bound', function(e) { if (e.bindingType === 'input') e.target.rpBound = Date.now(); });
  function byItself(el, u, value, name) {
    var v = JSON.stringify(value), at = u.rpUser || 0, same;
    if (el) {
      same = (el.rpBound && el.rpWas === undefined && at < el.rpBound) || el.rpWas === v;
      el.rpWas = v;
      return same;
    }
    return (!!u.rpDrawn && at < u.rpDrawn) || /_(rows_current|rows_all|state|search)$/.test(name) ||
      !!(value && value.params && value.changes && value.changes.event === 'afterChange' && !value.changes.changes);
  }
  // (the part a value sent by hand is of: a grid or a table by its name
  // -- what is clicked as its editor closes may be anywhere --, else what
  // the user's event was on)
  function origin(name) {
    var ev = window.event, x;
    for (var id = name; id; id = id.indexOf('_') < 0 ? '' : id.replace(/_[^_]*$/, '')) {
      x = document.getElementById(id);
      if (x && (id === name || /html-widget|datatables/.test(x.className || ''))) {
        if (area(x)) return x;
      }
    }
    if (ev && USER.test(ev.type) && ev.target && ev.target.getAttribute) return ev.target;
    return !ev && last && Date.now() - last.at < 1000 ? last.el : null;
  }

  function stampOf(u, el, user) {
    var k = kindOf(u);
    if (!k || KINDS[k] === undefined) return null;
    var x = el && /^(INPUT|TEXTAREA)$/.test(el.tagName) && !/^(checkbox|radio|button)$/.test(el.type) ? 1 : 0;
    // (what a part says by itself belongs to its own subject, whatever is
    // chosen meanwhile: the choice may not be followed)
    return {k: k, s: drawnFor(u) || '', w: user && want[k] || '', u: user ? 1 : 0, x: x};
  }
  function choose(kind, subject) {
    if (KINDS[kind] === undefined || !subject || (subject === KINDS[kind] && !covered)) return;
    want[kind] = subject;
    mark(subject);
    cover(kind);
  }
  function studyOf(k) { return String(KINDS[k] || '').split('|')[0]; }
  // (the open field, before the choice leaves: a click in the list leaves it
  // by itself, the arrow keys and a program's click may not)
  function flush() {
    if (dirty && dirty.el.isConnected) {
      var grid = $(dirty.el).hasClass('handsontableInput') && window.HTMLWidgets && HTMLWidgets.getInstance(dirty.u);
      if (grid && grid.hot && grid.hot.getActiveEditor()) grid.hot.getActiveEditor().finishEditing();
      else {
        // (left: a field that is sent on leaving it is sent by nothing else)
        if (document.activeElement === dirty.el) dirty.el.blur();
        if (dirty) $(dirty.el).trigger('change').trigger('blur');
      }
    }
    dirty = null;
  }
  $(document).on('shiny:inputchanged', function(e) {
    if (e.isDefaultPrevented()) return;
    if (e.name === 'target') {
      flush();
      // (a value and a choice never in one message)
      if (Object.keys(stamps).length) Shiny.setInputValue('rp_form_first', Date.now(), {priority: 'event'});
      if (e.value) choose('report', studyOf('report') + '|' + e.value);
      return;
    }
    // (nor Shiny's own words, .clientdata_...: which outputs are in sight)
    if (/^([.]|rp_form_|rp_kick$)/.test(e.name)) return;
    delete stamps[e.name];
    if (e.binding && /tabInput|Tab/i.test(e.binding.name || '')) return;
    var el = e.el && e.el.jquery ? e.el[0] : e.el;
    if (el && dirty && dirty.el === el) dirty = null;
    if (el && el.rpServer) return;
    var from = el || origin(e.name), u = from && unit(from);
    if (!u) return;
    var s = stampOf(u, el, !byItself(el, u, e.value, e.name));
    if (s) stamps[e.name] = s;
  });
  // (the user's choice in the list or in the folded chooser, before its own
  // handler sends it)
  function picked(id) {
    if (!id || KINDS.report === undefined) return;
    flush();
    choose('report', studyOf('report') + '|' + id);
  }
  document.addEventListener('click', function(e) {
    var it = e.target && e.target.closest && e.target.closest('.rp-picker .rp-item');
    if (it) picked(it.getAttribute('data-id'));
  }, true);
  $(document).on('change', '.rp-compact select', function() { if (!this.rpServer) picked($(this).val()); });
  window.rpForm = {
    parts: function() { var o = []; parts(function(u, k) { o.push([u.id || u.className, k, drawnFor(u), $(u).hasClass('rp-old')]); }); return o; },
    subject: function() { return KINDS; }
  };
})();
"

# The values of one message sent for parts of forms, each with its stamp:
# `n` the input (with its type), `v` the value, `k` the kind of subject, `s`
# the subject the part was drawn for, `w` the one chosen on the page
# meanwhile, `u` whether the user did it, `x` whether it is text.  Those of
# the subject open now are handed on, made by Shiny's own handler of their
# type; the others are no input at all (an input set again to the same value
# would fire its observers).
.form_values <- function(xs, session, name) {
  fine <- vapply(xs, .form_value_ok, NA, session$userData)
  ok <- xs[fine]
  if (length(ok)) {
    apply_types <- utils::getFromNamespace("applyInputHandlers", "shiny")
    session$manageInputs(apply_types(stats::setNames(lapply(ok, `[[`, "v"), vapply(ok, `[[`, "", "n")), session))
  }
  for (x in xs[!fine]) {
    input <- sub(":.*", "", x$n)
    session$sendCustomMessage("rp-form-refused", list(name = input))
    # (a control's own word when it is drawn is no change of the user's)
    session$userData$form_refused(input, x$k, x$s, .form_subject_now(x$k, session$userData), if (x$x) x$v, x$u)
  }
  NULL
}
.form_subject_now <- function(kind, ud) {
  now <- ud$form_subject[[kind]]
  if (is.function(now)) shiny::isolate(now())
}
.form_value_ok <- function(x, ud) {
  now <- .form_subject_now(x$k, ud)
  is.null(now) || (identical(x$s, now) && (!nzchar(x$w) || identical(x$w, now)))
}

.form_subject_on <- function() isTRUE(getOption("tflplanner.form_subject", TRUE))

# The server's part: the subjects told to the page, its questions answered, a
# refusal counted and said.  `subjects`: by kind, a function that gives the
# subject now, a string ("" for none).
.form_subject_server <- function(session, subjects, t) {
  if (!.form_subject_on()) return(invisible())
  # (what was refused, `said` to the user or not: for the tests, and a pass
  # through all screens)
  session$userData$form_refusals <- data.frame(input = character(), stamp = character(), subject = character(),
                                               said = logical())
  session$userData$form_refused <- function(name, kind, stamp, now, text = NULL, user = TRUE) {
    row <- data.frame(input = name, stamp = stamp, subject = now, said = as.logical(user))
    session$userData$form_refusals <- rbind(session$userData$form_refusals, row)
    f <- getOption("tflplanner.form_refused_file", Sys.getenv("TFLPLANNER_FORM_REFUSED_FILE"))
    if (nzchar(f)) cat(paste(c(format(Sys.time()), unlist(row)), collapse = "\t"), "\n", file = f, append = TRUE, sep = "")
    if (row$said) shiny::showNotification(.form_refused_text(kind, stamp, text, t), type = "warning",
                                          duration = 20, id = "form_refused", session = session)
  }
  lapply(names(subjects), function(k) .form_subject_tell(session, k, subjects[[k]]))
  shiny::observeEvent(session$input$rp_form_ask, {
    n <- session$input$rp_form_ask
    session$onFlushed(function() session$sendCustomMessage("rp-form-answer", list(n = n)), once = TRUE)
  }, priority = -1000)
}

# A kind of subject: its value now told to the page, at first and when it
# changes.  A form inside a report's or the study's (`.forms_of()`), whose own
# subject is chosen in a list, says its own here.  Its value stays the same
# while the form stays on the page: a change holds the form until it is drawn.
.form_subject_tell <- function(session, kind, subject) {
  root <- if (is.function(session$rootScope)) session$rootScope() else session
  if (!.form_subject_on()) return(invisible())
  root$userData$form_subject[[kind]] <- subject
  told <- new.env()
  shiny::observe({
    now <- subject()
    if (!identical(told$now, now)) root$sendCustomMessage("rp-form-subject", list(kind = kind, subject = now))
    told$now <- now
  }, priority = 90)
}

# What the user reads (the English is the key of inst/i18n/strings/common.csv)
.form_refused_text <- function(kind, stamp, text = NULL, t = identity) {
  # ("<study>|<report>", or the study; the two rows of the list that are no
  # report have no name to say)
  id <- sub("^[^|]*[|]", "", stamp)
  msg <- if (!nzchar(id) || id %in% c(.all_rows, .default_rows)) {
    t("This change was made before the form was ready, so it was not taken in. If you need it, make it again.")
  } else {
    sprintf(if (identical(kind, "study")) {
      t("This change was made on the screen of study %s, but another study is open now, so it was not taken in. If you need it, open %s and make it again.")
    } else {
      t("This change was made on the screen of report %s, but another report is open now, so it was not taken in. If you need it, open %s and make it again.")
    }, id, id)
  }
  text <- paste(as.character(unlist(text)), collapse = " ")
  if (!nzchar(trimws(text))) return(msg)
  if (nchar(text) > 200L) text <- paste0(substr(text, 1L, 200L), " ...")
  paste(msg, sprintf(t("What you typed: %s"), text))
}
