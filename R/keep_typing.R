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
.keep_typing_js <- "
(function() {
  var CARDS = /^tpl_card/, sent = {}, held = null;
  function typed(el) {
    return el && el.id && (el.tagName === 'TEXTAREA' ||
      (el.tagName === 'INPUT' && /^(text|number|search)$/.test(el.type)));
  }
  function said(el) {
    return el.value === (el.id in sent ? sent[el.id] : el.defaultValue);
  }
  $(document).on('shiny:inputchanged', function(e) {
    if (held && e.name === held.id) {
      held = null;
      e.preventDefault();
      return;
    }
    sent[e.name] = e.value === null || e.value === undefined ? '' : String(e.value);
  });
  $(document).on('shiny:value', function(e) {
    var out = e.target, old = document.activeElement;
    if (!CARDS.test(out.id || '') || !typed(old) || !out.contains(old)) return;
    var sel = null;
    var see = new MutationObserver(function() {
      if (out.contains(old)) return;
      see.disconnect();
      var now = document.getElementById(old.id);
      if (!typed(now) || (document.activeElement && document.activeElement !== document.body)) return;
      try { sel = [old.selectionStart, old.selectionEnd]; } catch (err) { sel = null; }
      if (!said(old)) {
        now.value = old.value;
        held = {id: now.id};
      }
      now.focus({preventScroll: true});
      try { if (sel && sel[0] !== null) now.setSelectionRange(sel[0], sel[1]); } catch (err) {}
    });
    see.observe(out, {childList: true, subtree: true});
    // (a card that stays as it is draws nothing)
    setTimeout(function() { see.disconnect(); }, 5000);
  });
  // (left, or sent by Enter, before it was bound: said as usual)
  $(document).on('focusout keydown', function(e) {
    if (held && e.target.id === held.id && (e.type === 'focusout' || e.key === 'Enter')) held = null;
  });
})();
"
