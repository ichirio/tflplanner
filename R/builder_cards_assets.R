# The style and script of the builder cards.
# Split from R/builder_cards.R by section; no code changed.

# ---- style and script -----------------------------------------------------------------------

.builder_cards_css <- "
.rp-card { border: 1px solid var(--bs-border-color, #dee2e6); border-radius: .5rem;
  margin-bottom: .6rem; background: #fff; }
.rp-card.rp-card-required { border-left: 4px solid var(--bs-primary, #0d6efd); }
.rp-card.rp-card-off { opacity: .6; }
.rp-card.rp-card-off .rp-card-body { display: none; }
.rp-card.rp-card-selected { box-shadow: 0 0 0 2px var(--bs-primary, #0d6efd); }
.rp-card.rp-card-error { border-color: #dc3545; }
.rp-card-head { display: flex; align-items: center; gap: .4rem; padding: .35rem .6rem;
  flex-wrap: wrap; }
.rp-card-bar { width: .25rem; align-self: stretch; margin-left: -.25rem; }
.rp-card-switch { margin: 0; padding: 0; min-height: 0; }
.rp-card-switch .form-check-input { margin: 0; cursor: pointer; }
.rp-card-toggle { border: 0; background: none; padding: 0 .2rem; color: #6b7280;
  font-size: 13px; width: 1.1em; }
.rp-card-toggle::before { content: '\\25b8'; }
.rp-card.rp-card-open > .rp-card-head .rp-card-toggle::before { content: '\\25be'; }
.rp-card-title { font-weight: 600; }
.rp-card[data-path] > .rp-card-head { cursor: pointer; }
.rp-group-id { font-family: Consolas, 'Courier New', monospace; font-size: 12px; color: #6b7280; }
.rp-arg-group { margin-bottom: .5rem; }
.rp-arg-group-line { padding: .3rem .5rem; }
.rp-arg-group-line > .rp-group-id { margin-left: .4rem; }
.rp-card-req { font-size: 11px; color: #9ca3af; font-weight: normal; }
.rp-card-sep { display: flex; align-items: center; gap: .5rem; margin: .7rem 0 .4rem;
  font-size: 11.5px; color: #6b7280; letter-spacing: .02em; }
.rp-card-sep::after { content: ''; flex: 1 1 auto; border-top: 1px solid #e5e7eb; }
.rp-cards-bar { display: flex; align-items: center; gap: .4rem; margin-bottom: .4rem; }
.rp-cards-bar .dropdown-menu { max-height: 60vh; overflow-y: auto; font-size: 13px; }
.rp-cards-bar .dropdown-item.rp-layer-rare { color: #6b7280; }
.rp-card.rp-card-rare > .rp-card-head { padding-top: .2rem; padding-bottom: .2rem; }
.rp-card-note { font-size: 12.5px; color: #4b5563; margin: .1rem 0 .35rem; }
.rp-card-summary { color: #6b7280; font-size: 12px; margin-left: .2rem; }
.rp-card.rp-card-open .rp-card-summary { display: none; }
.rp-card-err { color: #dc3545; font-size: 12px; }
.rp-card-menu { margin-left: auto; }
.rp-card-dots { color: #6b7280; text-decoration: none; padding: 0 .3rem; font-size: 16px; }
.rp-card-body { padding: .2rem .8rem .6rem; }
.rp-card:not(.rp-card-open) .rp-card-body { display: none; }
.rp-label .rp-name { font-family: Consolas, 'Courier New', monospace; font-size: .85em;
  color: #6b7280; font-weight: normal; background: none; padding: 0; }
.rp-label .rp-name-only { color: #374151; font-size: .95em; }
.rp-badge { display: inline-block; font-size: 11px; line-height: 1.3; padding: 0 .4rem;
  border-radius: .6rem; background: var(--bs-tertiary-bg, #f3f4f6); color: #4b5563;
  border: 1px solid #e5e7eb; white-space: nowrap; vertical-align: middle; }
.rp-badge-own { background: #ecfdf5; border-color: #a7f3d0; color: #047857; }
/* the badge of a value set here, pressed to take it out (.badge_press()) */
.rp-badge-press { font-family: inherit; cursor: pointer; flex-shrink: 0; }
.rp-badge-press:hover, .rp-badge-press:focus-visible { filter: brightness(.92); outline: 2px solid currentColor; outline-offset: 1px; }
.rp-badge-back { margin-left: .25rem; }
.rp-badge-absent { background: none; border-style: dashed; color: #6b7280; }
.rp-badge-when { background: none; border: 1px dotted #9ca3af; color: #6b7280; }
.rp-card.rp-card-absent { border-style: dashed; }
.rp-card.rp-card-absent > .rp-card-head .rp-card-title { color: #6b7280; }
.rp-badge-standards { background: #eef6ff; border-color: #cfe2ff; color: #1d4ed8; }
.rp-badge-template { background: #f5f3ff; border-color: #ddd6fe; color: #6d28d9; }
.rp-badge-ard { background: #fff7ed; border-color: #fed7aa; color: #9a3412; }
.rp-card-stage { font-size: 10.5px; color: #9ca3af; margin-left: auto; white-space: nowrap; }
.rp-card-stage + .rp-card-menu { margin-left: 0; }
.rp-card-sep-note { color: #9ca3af; letter-spacing: 0; }
.rp-revert { padding: 0 .3rem; font-size: 12px; text-decoration: none; white-space: nowrap; flex-shrink: 0; }
/* One rule for every field of a card, a template's argument's too (#1234):
   its label and its control on the card's left and right edges -- a select
   as wide as a text box, none indented, the folded ones neither; the
   switches on the label's line, the R one on the right edge and the
   (none) one just left of it, each in its column; the notes under a
   control at its left edge; the same space between any two fields */
.rp-field, .rp-tpl-arg-row { margin: 0 0 .5rem; padding: 0; min-width: 0; }
.rp-field-head { display: flex; align-items: center; gap: .3rem; min-height: 1.25rem; }
.rp-field-head > .rp-field-label { flex: 1 1 auto; min-width: 0; }
.rp-field-switches { display: grid; grid-template-columns: auto 1.6rem; column-gap: .2rem;
  align-items: center; justify-items: end; flex-shrink: 0; margin: 0 0 .1rem auto; }
.rp-field-switches > .rp-none-toggle { grid-column: 1; }
.rp-field-switches > .rp-r-toggle { grid-column: 2; }
.rp-field-label, .rp-tpl-arg-row .control-label, .rp-tpl-arg-row .form-label {
  font-size: 12.5px; margin-bottom: .1rem; display: flex; align-items: center;
  gap: .25rem; flex-wrap: wrap; }
.rp-field-row > .rp-form-input .shiny-input-container, .rp-field-row > .rp-form-input .selectize-control,
.rp-field-row > .rp-form-input .form-control, .rp-field-row > .rp-form-input .form-select,
.rp-tpl-arg-row .selectize-control, .rp-tpl-arg-row .form-control, .rp-tpl-arg-row .form-select {
  width: 100% !important; max-width: none; margin-left: 0; margin-right: 0; }
.rp-field-hint, .rp-r-note { margin-left: 0; padding-left: 0; }
/* (a row in a card body with its own gap: the gap is the space) */
.bslib-gap-spacing > .rp-tpl-arg-row { margin-bottom: 0; }
/* a required argument still empty: marked as the builder's head says (2-4-1) */
.rp-tpl-missing .control-label, .rp-tpl-missing .form-label { color: #b02a37; }
.rp-tpl-missing .selectize-input, .rp-tpl-missing .form-control, .rp-tpl-missing .form-select { border-color: #dc3545; }
.rp-tpl-arg-row .form-check-label { font-size: 12.5px; }
/* (a select's frame is a form-control too: no padding, border nor height
   of its own, or its box is set in from the text boxes; one line high as a
   text box) */
.rp-field .selectize-control.form-control, .rp-tpl-arg-row .selectize-control.form-control {
  padding: 0; border: 0; height: auto; min-height: 0; background: none; box-shadow: none; }
.rp-field .selectize-control.single .selectize-input, .rp-tpl-arg-row .selectize-control.single .selectize-input {
  height: 26px; min-height: 26px; line-height: 20px; }
.rp-field .selectize-control.multi .selectize-input, .rp-tpl-arg-row .selectize-control.multi .selectize-input {
  min-height: 26px; padding-top: 1px; padding-bottom: 1px; }
.rp-field-label .rp-req, .rp-tpl-arg-row .rp-req { color: #dc3545; font-weight: 600; }
/* a template argument's label line as a field's, whatever its kind
   (switch, select, text, lines): its label on the left on one line (cut,
   whole in its title), its marks and controls -- Main, where its value is
   from, (none) -- on one line at the right edge (.tpl_arg_marks_line());
   nothing under the label but the control */
.rp-tpl-arg-row .control-label, .rp-tpl-arg-row .form-check-label,
.rp-tpl-arg-row .checkbox > label { display: block; width: 100%; }
.rp-tpl-arg-row .form-check:has(.rp-tpl-arg-head), .rp-tpl-arg-row .checkbox:has(.rp-tpl-arg-head) {
  display: flex; align-items: center; gap: .4rem; }
.rp-tpl-arg-row .form-check:has(.rp-tpl-arg-head) > .form-check-label { flex: 1 1 auto; min-width: 0; }
.rp-tpl-arg-head { display: flex; align-items: center; gap: .3rem; min-height: 1.25rem; width: 100%; }
.rp-tpl-arg-head > :first-child { flex: 0 1 auto; min-width: 0; display: block; overflow: hidden;
  text-overflow: ellipsis; white-space: nowrap; }
.rp-tpl-arg-marks { margin-left: auto; display: inline-flex; align-items: center; gap: .3rem;
  flex: 0 0 auto; white-space: nowrap; }
.rp-tpl-arg-marks .none-row { display: inline-flex; margin: 0; min-height: 0; }
/* in a narrow window: a label that has no room beside its marks keeps its
   line, and they go to the next one */
@media (min-width: 992px) and (max-width: 1279.98px) {
  .rp-tpl-arg-head { flex-wrap: wrap; row-gap: .1rem; }
}
/* the template's arguments beside its data rows' cards: at the cards'
   fields' left edge and width (inside the card's border and padding) */
.card-body:has(.rp-card) .rp-tpl-arg-row { margin-left: calc(.8rem + 1px); margin-right: calc(.8rem + 1px); }
/* ... in a group's frame: the frame's own padding, small, so that the
   labels keep their room at 1100 */
.card-body .rp-arg-group .rp-tpl-arg-row { margin-left: 0; margin-right: 0; }
.rp-arg-group .rp-card-body { padding: .2rem .5rem .5rem; }
.rp-arg-group .rp-card-head { padding-left: .5rem; padding-right: .5rem; }
/* a field's own notes (its in-order mark, a template's value): small and
   grey, under its control, never read as the next field's heading */
.rp-field-hint { font-size: 11px; color: #6b7280; margin-top: .1rem; line-height: 1.3; }
.rp-field-label .rp-help-link { font-family: Consolas, 'Courier New', monospace; font-size: 11px;
  color: #6b7280; text-decoration: none; }
.rp-field-row { display: flex; align-items: center; gap: .3rem; }
.rp-field-row > .rp-form-input { flex: 1 1 auto; min-width: 0; }
.rp-field-row > .rp-r-input { flex: 1 1 auto; min-width: 0; display: none; }
.rp-field.rp-field-r > .rp-field-row > .rp-form-input { display: none; }
/* the R switch on: its R box tinted (the standards' blue), told from the
   field's own control -- a call's field is R text too -- and the note a
   switch gives when a value cannot move across (R/field_ui.R .r_carry()) */
.rp-field.rp-field-r > .rp-field-row > .rp-r-input { display: block; background: #eef6ff;
  border-color: #cfe2ff; }
.rp-r-note { font-size: 12px; color: #6b7280; margin-top: .1rem; }
.rp-r-toggle { margin: 0; cursor: pointer; font-size: 11px; font-family: Consolas, 'Courier New', monospace;
  color: #9ca3af; border: 1px solid #e5e7eb; border-radius: .25rem; padding: 0 .3rem; line-height: 1.5; }
.rp-r-toggle input { display: none; }
.rp-r-toggle.rp-r-fixed { cursor: default; }
.rp-field.rp-field-r .rp-r-toggle { color: #fff; background: var(--bs-primary, #0d6efd);
  border-color: var(--bs-primary, #0d6efd); }
.rp-field .shiny-input-container, .rp-tpl-arg-row .shiny-input-container { width: 100% !important; margin-bottom: 0; }
.rp-field .form-control, .rp-field .form-select, .rp-field .selectize-input,
.rp-tpl-arg-row .form-control, .rp-tpl-arg-row .form-select, .rp-tpl-arg-row .selectize-input {
  padding: 2px 6px; font-size: 13px; min-height: 0; }
/* (a selectize's typing box and its placeholder -- the value a field
   shows unset -- in the control's type, not the page's) */
.rp-field .selectize-input > input, .rp-tpl-arg-row .selectize-input > input { font-size: 13px; }
.rp-mono { font-family: Consolas, 'Courier New', monospace; }
.rp-check { margin: 0; padding: 0; min-height: 0; }
.rp-check .form-check-input { margin: 0; }
.rp-swatch { display: inline-block; width: .9em; height: .9em; border: 1px solid #9ca3af;
  border-radius: .15rem; margin-right: .35rem; vertical-align: -.1em; }
.rp-call { border-left: 2px solid #e5e7eb; padding-left: .5rem; }
.rp-map-row { display: grid; grid-template-columns: 4.5em minmax(0, 1fr) auto; gap: .3rem;
  align-items: center; margin-bottom: .2rem; }
.rp-map-key { font-family: Consolas, 'Courier New', monospace; font-size: 12px; color: #374151; }
.rp-map-row .rp-map-value { display: none; }
.rp-map-row.rp-map-val .rp-map-col { display: none; }
.rp-map-row.rp-map-val .rp-map-value { display: block; }
.rp-map-switch { margin: 0; cursor: pointer; font-size: 11px; color: #6b7280;
  border: 1px solid #e5e7eb; border-radius: .25rem; padding: 0 .3rem; white-space: nowrap; }
.rp-map-switch input { display: none; }
.rp-map-switch .rp-map-val-lab, .rp-map-row.rp-map-val .rp-map-switch .rp-map-col-lab { display: none; }
.rp-map-row.rp-map-val .rp-map-switch .rp-map-val-lab { display: inline; }
/* a table in a narrow card: its first column (a name, a column) keeps a
   width to read and type in, and the table scrolls rather than squeezing it */
.rp-tbl { overflow-x: auto; }
.rp-tbl-table { margin-bottom: .1rem; font-size: 13px; }
.rp-tbl-table td.rp-tbl-td { min-width: 3.6rem; }
.rp-tbl-table td.rp-tbl-td:first-child { min-width: 7rem; }
/* (an id is short: the label and the condition take the width) */
.rp-tbl-table td.rp-tbl-td.rp-tbl-c-id:first-child { min-width: 3.8rem; width: 14%; }
.rp-tbl-table td.rp-tbl-c-label { width: 30%; }
.rp-tbl-table td.rp-tbl-k-r { width: 44%; }
/* a table with a label and no R cell (a listing's columns): the label
   takes the room, the short values' columns are as narrow as their values
   (their headings wrap) */
.rp-tbl-table:has(td.rp-tbl-c-label):not(:has(td.rp-tbl-k-r)) td.rp-tbl-c-label { width: 100%; min-width: 7rem; }
.rp-tbl-table:has(td.rp-tbl-c-label):not(:has(td.rp-tbl-k-r)) th { white-space: normal; }
.rp-tbl-table:has(td.rp-tbl-c-label):not(:has(td.rp-tbl-k-r)) .selectize-control.rp-tbl-multi { min-width: 8.4rem; }
.rp-tbl-table:has(td.rp-tbl-c-label):not(:has(td.rp-tbl-k-r)) :is(td, th) { padding-left: .15rem; padding-right: .15rem; }
.rp-tbl-table th { font-size: 11.5px; font-weight: 600; color: #4b5563; padding: .1rem .25rem; white-space: nowrap; }
.rp-tbl-table td { padding: .1rem .25rem; vertical-align: top; }
/* a table with a label and an R cell (events: a condition): the condition is
   what tells the rows apart, so it stands on a second line of its row, with
   the row's buttons (its heading under the headings); the label takes the
   room of the first line */
.rp-tbl-table.rp-tbl-lined, .rp-tbl-table.rp-tbl-lined :is(thead, tbody) { display: block; }
.rp-tbl-table.rp-tbl-lined tr { display: flex; flex-wrap: wrap; align-items: flex-start; border-bottom: 1px solid var(--bs-border-color-translucent, #e5e7eb); padding: .1rem 0; }
.rp-tbl-table.rp-tbl-lined thead tr { border-bottom: 1px solid currentColor; }
.rp-tbl-table.rp-tbl-lined tr > :is(td, th) { flex: 0 0 3.8rem; min-width: 0; width: auto; border: 0; }
.rp-tbl-table.rp-tbl-lined tr > .rp-tbl-c-label { flex: 1 1 7rem; width: auto; }
.rp-tbl-table.rp-tbl-lined tr > .rp-tbl-tools { flex: 0 0 auto; width: auto; order: 3; margin-left: auto; }
.rp-tbl-table.rp-tbl-lined tr > .rp-tbl-k-r { flex: 1 1 calc(100% - 5.5rem); width: auto; order: 2; padding-left: 1.2rem; }
.rp-tbl-table.rp-tbl-lined tr > .rp-tbl-none { flex-basis: 100%; }
.rp-tbl-table td.rp-tbl-tools, .rp-tbl-table th.rp-tbl-tools { width: 1%; white-space: nowrap; }
.rp-tbl-tools .btn { padding: 0 .2rem; text-decoration: none; color: #6b7280; }
.rp-tbl-k-r .rp-tbl-cell { font-family: Consolas, 'Courier New', monospace; }
.rp-tbl-td .selectize-control.rp-tbl-multi { min-width: 9rem; }
textarea.rp-tbl-cell.rp-tbl-r { field-sizing: content; min-height: 0; resize: none; overflow-wrap: anywhere; }
.rp-tbl-ro td { color: #6b7280; background: var(--bs-tertiary-bg, #f6f7f9); }
.rp-tbl-table td.rp-tbl-none { color: #9ca3af; font-size: 12.5px; }
.rp-tbl-addrow { padding: 0; font-size: 12.5px; text-decoration: none; }
.rp-tbl-cand:has(td:nth-last-child(2) .rp-tbl-cell:placeholder-shown) td:first-child .rp-tbl-cell {
  color: var(--bs-secondary-color, #9ca3af); }
.rp-group { margin-bottom: .35rem; }
.rp-group-label { font-size: 12.5px; font-weight: 600; color: #4b5563; margin-bottom: .1rem; }
.rp-group-row { display: flex; gap: .6rem; flex-wrap: wrap; }
.rp-group-row > .rp-group-cell { flex: 1 1 8em; min-width: 0; }
/* a field of several values (its chips wrap: a box taller than a text's)
   on a row of its own, the others side by side under it */
.rp-group-row > .rp-group-cell:has(> .rp-field-list) { flex-basis: 100%; }
/* ... and a call typed as its R (rtf_border(...)): the whole row to read it */
.rp-group-row > .rp-group-cell:has(> .rp-field-call) { flex-basis: 100%; }
.rp-more { margin-top: .3rem; }
.rp-more-toggle { border: 0; background: none; padding: 0; font-size: 12.5px; color: #6b7280; }
.rp-more-arrow { display: inline-block; transition: transform .15s; }
.rp-more.rp-open .rp-more-arrow { transform: rotate(90deg); }
.rp-more-body { padding-left: 0; margin-top: .3rem; }
.rp-more:not(.rp-open) .rp-more-search { display: none; }
.rp-more:not(.rp-open) .rp-more-body > .rp-field:not(.rp-has-value) { display: none; }
.rp-more:not(.rp-open) .rp-more-group > .rp-field:not(.rp-has-value) { display: none; }
.rp-more:not(.rp-open) .rp-more-group:not(:has(.rp-field.rp-has-value)) { display: none; }
.rp-more-group:not(:has(.rp-field)), .rp-args-up > .rp-group[data-group]:not(:has(.rp-field)) { display: none; }
.rp-more-group > .rp-group-label { margin-top: .3rem; }
.rp-more-search { margin-bottom: .3rem; max-width: 18em; }
.rp-more .rp-field.rp-hidden { display: none !important; }
.rp-nav-hint { font-size: 12.5px; color: #4b5563; background: var(--bs-tertiary-bg, #f6f7f9);
  border-left: 3px solid #cbd5e1; padding: .3rem .6rem; margin: .2rem 0 .5rem; border-radius: 0 .3rem .3rem 0; }
.rp-nav-hint.rp-nav-field { font-size: 12px; padding: .15rem .5rem; margin: .1rem 0 .3rem; }
html:not(.rp-nav-on):not(.rp-nav) .rp-nav-hint { display: none; }
.rp-code-view pre .rp-ln.rp-ln-hl { background: #fff7cc; }
.rp-code-view pre .rp-ln[data-path] { cursor: pointer; }
.rp-add-item { display: flex; gap: .4rem; align-items: center; margin: .3rem 0 .6rem; }
.rp-add-item .shiny-input-container { flex: 1 1 auto; margin-bottom: 0; }
"

# The R switch's rule (R/field_ui.R .r_carry()), the page's half: a
# control's value as R text (toR) and R text back as the control's value
# (fromR: {ok, value}; ok false where the control cannot hold it).  Pure
# functions, window.rpCarry -- tests/testthat/test-r-switch.R runs them.
.r_carry_js <- r"---(
(function() {
  var numRe = /^[-+]?(\d+\.?\d*|\.\d+)([eE][-+]?\d+)?L?$/;
  // a string literal's text ("a", 'b'); null: not one
  function str(t) {
    t = String(t).trim();
    var m = /^("(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*')$/.exec(t);
    if (!m) return null;
    var s = m[1].slice(1, -1);
    if (m[1].charAt(0) === "'") s = s.replace(/\\'/g, "'").replace(/"/g, '\\"');
    try { return JSON.parse('"' + s + '"'); } catch (e) { return null; }
  }
  // one literal -- a string, TRUE / FALSE, a number -- as its text; null: not one
  function lit(t) {
    t = String(t).trim();
    if (t === 'TRUE' || t === 'FALSE') return t;
    if (numRe.test(t)) return t.replace(/L$/, '');
    return str(t);
  }
  // one literal or c() of them: their texts; null: not so
  function vec(t) {
    t = String(t).trim();
    var one = lit(t);
    if (one !== null) return [one];
    var m = /^c\(([\s\S]*)\)$/.exec(t);
    if (!m) return null;
    var body = m[1], parts = [], cur = '', q = null;
    for (var i = 0; i < body.length; i++) {
      var ch = body.charAt(i);
      if (q) {
        cur += ch;
        if (ch === '\\') cur += body.charAt(++i); else if (ch === q) q = null;
      } else if (ch === '"' || ch === "'") { q = ch; cur += ch; }
      else if (ch === ',') { parts.push(cur); cur = ''; }
      else cur += ch;
    }
    if (q) return null;
    if (cur.trim().length || parts.length) parts.push(cur);
    var out = [];
    for (var j = 0; j < parts.length; j++) {
      var v = lit(parts[j]);
      if (v === null) return null;
      out.push(v);
    }
    return out;
  }
  // a value as an R literal: TRUE / FALSE and (num) a number bare, else a string
  function quote(x, num) {
    x = String(x);
    if (x === 'TRUE' || x === 'FALSE') return x;
    if (num && numRe.test(x)) return x;
    return JSON.stringify(x);
  }
  // a call the field holds: fn(name = value, ...) with fn one of `fns`,
  // each value a literal (a string, a number, TRUE, FALSE, NA) or a call
  // of `inner` whose values are literals -- the grammar R's
  // .call_from_r() reads as the call (R/builder_cards.R)
  function callOk(t, fns, inner) {
    var p = 0;
    function ws() { while (p < t.length && /\s/.test(t.charAt(p))) p++; }
    function ident() {
      var m = /^[A-Za-z.][\w.]*/.exec(t.slice(p));
      if (!m) return null;
      p += m[0].length;
      return m[0];
    }
    function value(allowed) {
      ws();
      var at = p;
      if (call(allowed, [])) return true;
      p = at;
      var m = /^("(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*'|(?:TRUE|FALSE|NA)(?![\w.])|[-+]?(?:\d+\.?\d*|\.\d+)(?:[eE][-+]?\d+)?L?)/.exec(t.slice(p));
      if (!m) return false;
      p += m[0].length;
      return true;
    }
    function call(allowed, args) {
      ws();
      var id = ident();
      if (!id) return false;
      if (t.substr(p, 2) === '::') { p += 2; id = ident(); if (!id) return false; }
      if (allowed.indexOf(id) < 0) return false;
      ws();
      if (t.charAt(p) !== '(') return false;
      p++;
      ws();
      if (t.charAt(p) === ')') { p++; return true; }
      var seen = {};
      for (;;) {
        ws();
        var nm = ident();
        if (!nm || seen[nm]) return false;
        seen[nm] = true;
        ws();
        if (t.charAt(p) !== '=' || t.charAt(p + 1) === '=') return false;
        p++;
        if (!value(args)) return false;
        ws();
        if (t.charAt(p) === ',') { p++; continue; }
        if (t.charAt(p) === ')') { p++; return true; }
        return false;
      }
    }
    t = String(t).trim();
    var ok = call(fns, inner || []);
    ws();
    return ok && p === t.length;
  }
  // the control's value (a text; a select of several: its values; a
  // check: whether ticked) as R text; '' for none
  function toR(carry, v, num) {
    if (carry === 'check') return v === true ? 'TRUE' : '';
    if (Array.isArray(v)) v = v.filter(function(x) { return String(x).length > 0; });
    else v = (v === null || v === undefined) ? '' : String(v);
    if (carry === 'many') {
      if (!Array.isArray(v)) v = v.length ? [v] : [];
      if (!v.length) return '';
      if (v.length === 1) return quote(v[0], num);
      return 'c(' + v.map(function(x) { return quote(x, num); }).join(', ') + ')';
    }
    if (Array.isArray(v)) v = v.length ? String(v[0]) : '';
    if (!v.trim().length) return '';
    if (carry === 'rtext' || carry === 'number') return v.trim();
    if (carry === 'text') return JSON.stringify(v);
    if (carry === 'one') return quote(v, num);
    return '';
  }
  // R text back as the control's value: a text; a select's values (an
  // array); a check's true / false.  ok false: the control cannot hold it
  // (a call field: only a call callOk() reads, `fns` and `inner`)
  function fromR(carry, t, fns, inner) {
    t = String(t).trim();
    var no = {ok: false};
    if (carry === 'rtext') {
      if (fns && fns.length && !callOk(t, fns, inner)) return no;
      return {ok: true, value: t};
    }
    if (carry === 'check') {
      if (t === 'TRUE' || t === 'T') return {ok: true, value: true};
      if (t === 'FALSE' || t === 'F') return {ok: true, value: false};
      return no;
    }
    if (carry === 'number') return numRe.test(t) ? {ok: true, value: t.replace(/L$/, '')} : no;
    if (carry === 'text') {
      var s = str(t);
      return s === null ? no : {ok: true, value: s};
    }
    if (carry === 'one') {
      var o = lit(t);
      return o === null ? no : {ok: true, value: [o]};
    }
    if (carry === 'many') {
      var vs = vec(t);
      return vs === null ? no : {ok: true, value: vs};
    }
    return no;
  }
  // does the field hold this R?  The one test for the switch turned off
  // and for a text typed in the field
  function holds(carry, t, fns, inner) { return fromR(carry, t, fns, inner).ok; }
  window.rpCarry = {toR: toR, fromR: fromR, holds: holds};
})();
)---"

# the cards' behaviour: open / close remembered in this browser, the R
# and the column / value switches, the folded arguments' search and
# promotion, Code line <-> card, Enter adds an item
.builder_cards_js <- paste0(.r_carry_js, "
(function() {
  function store(k, v) { try { window.localStorage.setItem(k, v); } catch (e) {} }
  function read(k) { try { return window.localStorage.getItem(k); } catch (e) { return null; } }
  $(document).on('click', '.rp-card-toggle', function() {
    var card = $(this).closest('.rp-card');
    card.toggleClass('rp-card-open');
    store('rp-card-open:' + card.data('card'), card.hasClass('rp-card-open') ? '1' : '0');
  });
  $(document).on('shiny:value shiny:visualchange', function() {
    setTimeout(function() {
      $('.rp-card').each(function() {
        var v = read('rp-card-open:' + $(this).data('card'));
        if (v === '1') $(this).addClass('rp-card-open');
        if (v === '0') $(this).removeClass('rp-card-open');
      });
    }, 0);
  });
  // a number field with text the browser cannot read as a number (it hides
  // the text from scripts: the value is blank): said to the server, which
  // marks the field (`<id>__bad`, spec 3-2-1-1)
  $(document).on('input change blur', 'input.rp-number', function() {
    var bad = !!(this.validity && this.validity.badInput);
    if (this.rpBad !== bad) {
      this.rpBad = bad;
      if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(this.id + '__bad', bad);
    }
  });
  // a card's mark and Revert after a write, without drawing the form again
  $(document).on('shiny:connected', function() {
    // a field whose value the definition does not accept: red, the message
    // under it, the typed text kept (msg null: back to normal)
    Shiny.addCustomMessageHandler('rp-field-problem', function(x) {
      var el = document.getElementById(x.id);
      if (!el) return;
      var f = $(el);
      f.siblings('.rp-field-msg').remove();
      if (x.msg) {
        // (not over a text typed there and not said yet, R/keep_typing.R)
        if (typeof x.value === 'string' && el.type !== 'number' && !el.rpTyped) el.value = x.value;
        f.addClass('is-invalid');
        f.after($(document.createElement('div')).addClass('invalid-feedback d-block rp-field-msg').text(x.msg));
      } else {
        f.removeClass('is-invalid');
      }
    });
    Shiny.addCustomMessageHandler('rp-card-mark', function(x) {
      var head = $('#' + x.card + ' > .rp-card-head');
      if (!head.length) return;
      // (a card's when: badge stays: its condition is not the mark's)
      var old = head.children('.rp-badge:not(.rp-badge-when), .rp-revert');
      Shiny.unbindAll(old.get(0) ? old.parent().get(0) : head.get(0));
      old.remove();
      var at = head.children('.rp-card-req');
      if (!at.length) at = head.children('.rp-card-title');
      at.after(x.html);
      // a field's own mark, by argument (a card whose fields say where their
      // values come from)
      $.each(x.fields || {}, function(arg, html) {
        var lab = $('.rp-field[data-field=\\'' + x.card + '__' + arg + '\\'] .rp-field-label').first();
        lab.children('.rp-badge').remove();
        lab.children('.rp-label').first().after(html);
      });
      // the summary line (what the card says when closed)
      if (typeof x.summary === 'string') {
        var sm = head.children('.rp-card-summary');
        if (!sm.length && x.summary.length) {
          sm = $(document.createElement('span')).addClass('rp-card-summary');
          head.children('.rp-badge, .rp-revert').last().after(sm);
        }
        sm.text(x.summary);
      }
      Shiny.bindAll(head.get(0));
    });
  });
  // a field of a value the ARD decides: warned while it says another
  $(document).on('change', '.rp-field[data-ard] select', function() {
    var f = $(this).closest('.rp-field');
    var ard = String(f.attr('data-ard')).split('|');
    var v = this.selectize ? this.selectize.getValue() : $(this).val();
    if (!Array.isArray(v)) v = v ? [v] : [];
    var same = v.length === 0 || (v.length === ard.length &&
      v.every(function(x, i) { return x === ard[i]; }));
    f.find('.rp-ard-warn').toggle(!same);
  });
  $(document).on('change', '.rp-card-switch input', function() {
    $(this).closest('.rp-card').toggleClass('rp-card-off', !this.checked);
  });
  // the R switch turned: the value moves across (R/field_ui.R .r_carry(),
  // the field's data-carry) -- into the R box when it turns on, back into
  // the control when it turns off, the side it left emptied; a value that
  // cannot move stays where it is and the field says so (R the control
  // cannot show: the switch stays on)
  function ctlValue(el, carry) {
    if (carry === 'check') return el.checked;
    return el.selectize ? el.selectize.getValue() : $(el).val();
  }
  function ctlSet(el, carry, v) {
    if (carry === 'check') {
      el.checked = v === true;
    } else if (el.selectize) {
      var vs = Array.isArray(v) ? v : (v === '' ? [] : [v]);
      vs.forEach(function(x) { if (!el.selectize.options[x]) el.selectize.addOption({value: x, label: x}); });
      if (!vs.length) el.selectize.clear(); else el.selectize.setValue(el.multiple ? vs : vs[0]);
      return true;
    } else if (el.tagName === 'SELECT') {
      var x = Array.isArray(v) ? (v.length ? v[0] : '') : v;
      if (x !== '' && !$(el).find('option').filter(function() { return this.value === x; }).length) return false;
      $(el).val(x);
    } else {
      el.value = Array.isArray(v) ? (v.length ? v[0] : '') : v;
    }
    $(el).trigger('input').trigger('change');
    return true;
  }
  $(document).on('change', '.rp-isr', function() {
    var sw = $(this), f = sw.closest('.rp-field'), lab = sw.closest('.rp-r-toggle');
    if (sw.data('rpBack')) { sw.removeData('rpBack'); f.toggleClass('rp-field-r', this.checked); return; }
    var fid = f.attr('data-field'), carry = f.attr('data-carry') || '';
    var fns = (f.attr('data-r-fns') || '').split(' ').filter(Boolean);
    var inner = (f.attr('data-r-inner') || '').split(' ').filter(Boolean);
    var num = f.attr('data-r-num') === '1';
    var el = document.getElementById(fid), r = document.getElementById(fid + '__r');
    var note = '', kind = '';
    if (this.checked) {
      var txt = (el && carry) ? window.rpCarry.toR(carry, ctlValue(el, carry), num) : '';
      if (r && txt.length && !r.value.trim().length) {
        r.value = txt;
        $(r).trigger('input').trigger('change');
        ctlSet(el, carry, carry === 'check' ? false : '');
      } else if (!carry) {
        note = lab.attr('data-note-field') || '';
        kind = 'field';
      }
    } else if (r && r.value.trim().length) {
      var back = (el && carry) ? window.rpCarry.fromR(carry, r.value, fns, inner) : {ok: false};
      if (back.ok && ctlSet(el, carry, back.value)) {
        r.value = '';
        $(r).trigger('input').trigger('change');
      } else {
        this.checked = true;
        sw.data('rpBack', true).trigger('change');
        note = lab.attr('data-note-kept') || '';
        kind = 'kept';
      }
    }
    f.toggleClass('rp-field-r', this.checked);
    rNote(f, note, kind);
  });
  // a field's note on its R switch (kind: kept, moved, field); none: gone
  function rNote(f, note, kind) {
    f.children('.rp-r-note').remove();
    if (note) {
      f.children('.rp-field-row').after(
        $('<div class=\"rp-field-hint rp-r-note\"></div>').attr('data-kind', kind).text(note));
    }
  }
  function rAttrs(f) {
    var sp = function(k) { return (f.attr(k) || '').split(' ').filter(Boolean); };
    return {carry: f.attr('data-carry') || '', fns: sp('data-r-fns'), inner: sp('data-r-inner')};
  }
  // the R box typed in: its note said again -- R the field could not hold
  // and now can (or none), R typed where the field's value was kept
  $(document).on('input change', '.rp-r-input', function() {
    var f = $(this).closest('.rp-field'), n = f.children('.rp-r-note');
    if (!n.length) return;
    var a = rAttrs(f), v = String(this.value || '').trim();
    var kind = n.attr('data-kind');
    if ((kind === 'kept' || kind === 'moved') &&
        (!v.length || window.rpCarry.holds(a.carry, v, a.fns, a.inner))) n.remove();
    if (kind === 'field' && v.length) n.remove();
  });
  // a text typed in the field with its switch off: R the field cannot hold
  // (the same test as the switch's) goes to the R box, the switch on
  $(document).on('change', '.rp-field[data-carry=rtext] > .rp-field-row > .rp-form-input input[type=text]', function() {
    var f = $(this).closest('.rp-field'), a = rAttrs(f);
    var sw = f.find('.rp-isr').first(), r = document.getElementById(f.attr('data-field') + '__r');
    if (!sw.length || sw.prop('checked') || !r || this.id !== f.attr('data-field')) return;
    var v = String(this.value || '').trim();
    if (!v.length || window.rpCarry.holds(a.carry, v, a.fns, a.inner)) return;
    r.value = v;
    this.value = '';
    $(r).trigger('input').trigger('change');
    $(this).trigger('input');
    sw.prop('checked', true).data('rpBack', true).trigger('change');
    rNote(f, sw.closest('.rp-r-toggle').attr('data-note-moved') || '', 'moved');
  });
  $(document).on('change', '.rp-isval', function() {
    $(this).closest('.rp-map-row').toggleClass('rp-map-val', this.checked);
  });
  // a table field (R/arg_defs_table.R): the whole table one input, its
  // state as JSON -- the shape, the columns, their kinds and the rows'
  // cells (the fixed rows on top are not in it)
  // (a list cell, a select of several: its values one a line, in order;
  // the control selectize puts beside it has its class too, so only the
  // input, the select and the textarea are cells)
  function tblValue(el) {
    var rows = [];
    $(el).find('tbody.rp-tbl-body > tr.rp-tbl-row').each(function() {
      var r = [];
      $(this).find('input.rp-tbl-cell, select.rp-tbl-cell, textarea.rp-tbl-cell').each(function() {
        var v = this.selectize ? this.selectize.getValue() : $(this).val();
        if (Array.isArray(v)) v = v.join(String.fromCharCode(10));
        r.push(String(v || ''));
      });
      rows.push(r);
    });
    var parse = function(k) { try { return JSON.parse(el.getAttribute(k) || '[]'); } catch (e) { return []; } };
    var st = {shape: el.getAttribute('data-shape'), cols: parse('data-cols'),
              kinds: parse('data-kinds'), rows: rows};
    // (the keys a row with no key is for: .tbl_read())
    if (el.hasAttribute('data-rest')) st.rest = parse('data-rest');
    return JSON.stringify(st);
  }
  // a list cell made a selectize: several values in order, the choices
  // offered, another typed (a comma kept in it: group2, group3)
  function tblMulti(scope) {
    if (!$.fn.selectize) return;
    $(scope).find('select.rp-tbl-multi').not('.selectized').each(function() {
      var plugins = ['remove_button'];
      if ($.fn.sortable) plugins.push('drag_drop');
      $(this).selectize({create: true, persist: false, delimiter: String.fromCharCode(1),
                         plugins: plugins, placeholder: this.getAttribute('data-placeholder') || ''});
    });
  }
  if (window.Shiny && Shiny.InputBinding) {
    var tblBinding = new Shiny.InputBinding();
    $.extend(tblBinding, {
      find: function(scope) { var els = $(scope).find('.rp-tbl'); tblMulti(els); return els; },
      getValue: function(el) { return tblValue(el); },
      subscribe: function(el, cb) {
        // (while typing, a moment after the last key; a cell left, a row
        // added, moved or deleted: at once, as Shiny's own text fields do,
        // so that a report chosen right after does not overtake it)
        $(el).on('input.rpTbl', function() { cb(true); });
        $(el).on('change.rpTbl rp-tbl-change.rpTbl', function() { cb(false); });
      },
      unsubscribe: function(el) { $(el).off('.rpTbl'); },
      getRatePolicy: function() { return {policy: 'debounce', delay: 300}; }
    });
    Shiny.inputBindings.register(tblBinding, 'tflplanner.table');
  }
  // a text longer than its cell: the whole of it on hover
  $(document).on('mouseenter', 'input.rp-tbl-cell', function() {
    this.title = this.scrollWidth > this.clientWidth ? this.value : '';
  });
  $(document).on('click', '.rp-tbl-addrow', function() {
    var box = $(this).closest('.rp-tbl'), tpl = box.children('template.rp-tbl-tpl')[0];
    if (!tpl) return;
    var body = box.find('tbody.rp-tbl-body').first();
    body.children('tr.rp-tbl-empty').remove();
    body.append(document.importNode(tpl.content, true));
    tblMulti(body.children('tr').last());
    body.children('tr').last().find('input.rp-tbl-cell, select.rp-tbl-cell').first().trigger('focus');
    box.trigger('rp-tbl-change');
  });
  // an optional column's button (\"params, analysis_id?\"): its cell in every
  // row and in the new row's template, its heading, its name and kind in
  // the state; a fixed row gets a blank cell
  $(document).on('click', '.rp-tbl-addcol', function() {
    var btn = $(this), box = btn.closest('.rp-tbl'), col = String(btn.data('col'));
    var ctpl = box.children('template.rp-tbl-coltpl').filter(function() {
      return this.getAttribute('data-col') === col; })[0];
    if (!ctpl) return;
    var cell = function() { return document.importNode(ctpl.content, true); };
    box.find('thead tr').first().children('th.rp-tbl-tools').before($('<th class=\"rp-mono\"></th>').text(col));
    box.find('tbody.rp-tbl-body > tr.rp-tbl-row').each(function() {
      $(this).children('td.rp-tbl-tools').before(cell());
    });
    box.find('tbody.rp-tbl-fixed > tr').each(function() {
      $(this).children('td.rp-tbl-tools').before('<td class=\"rp-tbl-td\"></td>');
    });
    tblMulti(box.find('tbody.rp-tbl-body'));
    var rtpl = box.children('template.rp-tbl-tpl')[0];
    if (rtpl) $(rtpl.content).find('tr').children('td.rp-tbl-tools').before(cell());
    var add = function(k, v) {
      var a = []; try { a = JSON.parse(box.attr(k) || '[]'); } catch (e) { a = []; }
      a.push(v); box.attr(k, JSON.stringify(a));
    };
    add('data-cols', col);
    add('data-kinds', String(btn.data('kind')));
    box.find('tbody.rp-tbl-body > tr.rp-tbl-empty > td').each(function() {
      this.colSpan = this.colSpan + 1;
    });
    btn.remove();
    box.trigger('rp-tbl-change');
  });
  // the last row deleted: the empty table's light \"(none)\" line again (one
  // cell across the heading's columns; no .rp-tbl-row, so never read back)
  $(document).on('click', '.rp-tbl-del', function() {
    var box = $(this).closest('.rp-tbl'), body = $(this).closest('tbody.rp-tbl-body');
    $(this).closest('tr').remove();
    if (body.length && !body.children('tr.rp-tbl-row').length && !body.children('tr.rp-tbl-empty').length) {
      var td = $('<td class=\"rp-tbl-none\"></td>').text(box.attr('data-none') || '(none)');
      td.attr('colspan', box.find('thead tr').first().children('th').length);
      body.append($('<tr class=\"rp-tbl-empty\"></tr>').append(td));
    }
    box.trigger('rp-tbl-change');
  });
  $(document).on('click', '.rp-tbl-up, .rp-tbl-down', function() {
    var tr = $(this).closest('tr');
    if ($(this).hasClass('rp-tbl-up')) tr.prev('.rp-tbl-row').before(tr); else tr.next('.rp-tbl-row').after(tr);
    tr.closest('.rp-tbl').trigger('rp-tbl-change');
  });
  // a template card's table left: the focus out of it (and not back within
  // a moment, longer than the input's debounce) -- the card may be drawn
  // again now, never while someone types in it (R/srv_add_report.R)
  // The same for a change made with the focus outside it (a row deleted or
  // moved, a value picked from a list): there is no leaving to come
  $(document).on('focusout change rp-tbl-change', '.rp-tbl', function() {
    var box = this;
    if (!box.id || box.id.indexOf('tpl_') !== 0) return;
    setTimeout(function() {
      if (box.contains(document.activeElement)) return;
      if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('tpl_tbl_left', box.id, {priority: 'event'});
    }, 400);
  });
  // a fold's fields kept in <template>s (spec_card()): put on the page
  // and bound the first time the fold opens, or a field is moved into it
  function moreFill(more) {
    var tpl = more.find('template.rp-lazy');
    if (!tpl.length) return;
    tpl.each(function() {
      this.parentNode.insertBefore(document.importNode(this.content, true), this);
      this.parentNode.removeChild(this);
    });
    more.find('input[type=checkbox]:not([data-init])').each(function() {
      this.setAttribute('data-init', this.checked ? '1' : '0');
    });
    if (window.Shiny && Shiny.bindAll) {
      if (Shiny.initializeInputs) Shiny.initializeInputs(more[0]);
      Shiny.bindAll(more[0]);
    }
  }
  $(document).on('click', '.rp-more-toggle', function() {
    var more = $(this).closest('.rp-more');
    more.toggleClass('rp-open');
    if (more.hasClass('rp-open')) moreFill(more);
    // (a fold the server keeps: asked for once)
    if (more.hasClass('rp-open') && more.attr('data-lazy') === '1' && window.Shiny && Shiny.setInputValue) {
      more.attr('data-lazy', '2');
      Shiny.setInputValue('rp_more_fill', more.attr('data-card'), {priority: 'event'});
    }
  });
  $(document).on('input', '.rp-more-search', function() {
    var q = this.value.toLowerCase();
    $(this).closest('.rp-more-body').find('.rp-field').each(function() {
      var name = ($(this).data('arg') || '').toString().toLowerCase();
      $(this).toggleClass('rp-hidden', q.length > 0 && name.indexOf(q) < 0);
    });
  });
  // a value typed into a folded argument keeps its row shown when the fold closes
  $(document).on('change input', '.rp-more .rp-field input, .rp-more .rp-field select', function() {
    var f = $(this).closest('.rp-field');
    var has = $(this).is(':checkbox') ? this.checked : (this.value || '').length > 0;
    f.toggleClass('rp-has-value', has);
  });
  // a plan card's fields in two groups: those its code writes (above) and
  // those it does not (below, folded).  A value given below moves its
  // field up when the field is left; a field above emptied moves down --
  // each in the function's order (the upper group's data-formals), as the
  // next drawing puts them.  A field the server keeps above (data-keep-up:
  // required, key, the ARD's -- spec_card_fields()) stays there; a field
  // switched to R is being written, not emptied
  function fieldHas(f) {
    if (f.find('.rp-isr').is(':checked')) return true;
    var has = false;
    f.find('input, select, textarea').each(function() {
      if ($(this).hasClass('rp-isr') || this.type === 'search') return;
      if (this.type === 'checkbox' || this.type === 'radio') {
        if (this.checked !== (this.getAttribute('data-init') === '1')) has = true;
      } else if (($(this).val() || '').toString().length > 0) has = true;
    });
    return has;
  }
  function placeField(f, box, wrap, order) {
    var rank = order.indexOf(String(f.data('arg')));
    var el = wrap ? $('<div class=\"rp-group-cell\"></div>').append(f) : f;
    var after = null;
    box.children().each(function() {
      var g = $(this).is('.rp-field') ? $(this) : $(this).find('.rp-field').first();
      var r = order.indexOf(String(g.data('arg')));
      if (r >= 0 && r < rank) after = $(this);
    });
    var head = box.children('.rp-more-search, .rp-group-label').last();
    if (after) after.after(el); else if (wrap) box.prepend(el); else head.length ? head.after(el) : box.prepend(el);
  }
  // (a press on the field's own R or (none) switch -- a label, it takes no
  // focus -- blurs the field before the switch turns: that is not leaving it)
  var downIn = null;
  $(document).on('mousedown', function(e) { downIn = e.target; });
  $(document).on('mouseup', function() { setTimeout(function() { downIn = null; }, 0); });
  $(document).on('focusout', '.rp-plan-args .rp-field', function() {
    var f = $(this);
    setTimeout(function() {
      if (f[0].contains(document.activeElement)) return;
      if (downIn && f[0].contains(downIn)) return;
      var card = f.closest('.rp-plan-args');
      // (a card with groups: the field stays in its own group, above or in the fold)
      var grp = f.closest('[data-group]').attr('data-group');
      var up = grp ? card.find('.rp-args-up .rp-group').filter(function() { return this.getAttribute('data-group') === grp; }).find('.rp-group-row').first()
                   : card.find('.rp-args-up .rp-group-row').first();
      var low = grp ? card.find('.rp-more-body .rp-more-group').filter(function() { return this.getAttribute('data-group') === grp; }).first()
                    : card.find('.rp-more-body').first();
      if (!up.length || !low.length) return;
      var order = (card.find('[data-formals]').first().attr('data-formals') || '').split(',');
      var below = f.closest('.rp-more-body').length > 0;
      var has = fieldHas(f);
      if (below && has) {
        placeField(f, up, true, order);
      } else if (!below && !has && f.attr('data-keep-up') !== '1') {
        var cell = f.parent('.rp-group-cell');
        moreFill(low.closest('.rp-more'));
        placeField(f, low, false, order);
        if (cell.length && !cell.children().length) cell.remove();
      }
    }, 0);
  });
  $(document).on('shiny:value', function() {
    setTimeout(function() {
      $('.rp-plan-args input[type=checkbox]:not([data-init])').each(function() {
        this.setAttribute('data-init', this.checked ? '1' : '0');
      });
    }, 0);
  });
  // Code line <-> card
  function jumpMap(pre) {
    var s = document.querySelector('.rp-code-jump[data-for=\"' + pre.id + '\"]');
    if (!s) return null;
    try { return JSON.parse(s.textContent); } catch (e) { return null; }
  }
  // (again whenever an output comes: the code and its map arrive apart)
  function applyJumps() {
    $('.rp-code-view pre').each(function() {
      var pre = this, m = jumpMap(pre);
      if (!m) return;
      $(pre).find('.rp-ln').each(function(i) {
        var p = m[String(i + 1)];
        if (p) this.setAttribute('data-path', p); else this.removeAttribute('data-path');
      });
    });
  }
  $(document).on('shiny:value', function() { setTimeout(applyJumps, 20); });
  // a line's card: selected, opened and scrolled into view in the cards'
  // column only -- the code beside it stays where it is (its column is
  // sticky, its own scroll); narrow, where the code is below the cards, the
  // card offers the way back to the line
  $(document).on('click', '.rp-code-view .rp-ln[data-path]', function() {
    var p = this.getAttribute('data-path'), line = this;
    $('.rp-card').removeClass('rp-card-selected');
    $('.rp-back-code').remove();
    var card = $('.rp-card[data-path=\"' + p + '\"]');
    card.addClass('rp-card-selected rp-card-open');
    if (card.length) {
      var right = $(line).closest('.rp-b-right')[0];
      var keep = right ? right.scrollTop : null;
      card[0].scrollIntoView({block: 'nearest'});
      if (right) right.scrollTop = keep;
      if (window.innerWidth < 992) {
        var txt = card.closest('.rp-builder-cards').data('back') || 'Back to the code';
        var b = $('<button type=\"button\" class=\"btn btn-link btn-sm rp-back-code\"></button>')
          .text('\\u2193 ' + txt);
        b.on('click', function(e) {
          e.stopPropagation();
          line.scrollIntoView({block: 'center', behavior: 'smooth'});
          b.remove();
        });
        card.find('> .rp-card-head .rp-card-title').after(b);
      }
    }
    if (window.Shiny) Shiny.setInputValue('rp_card_selected', p, {priority: 'event'});
  });
  // a card's field in focus lights its lines (and those of the items it
  // names in data-also: the decimals light plan_cells()'s formats)
  function lightLines(card) {
    var ps = [card.getAttribute('data-path')]
      .concat((card.getAttribute('data-also') || '').split(' ').filter(Boolean));
    $('.rp-ln').removeClass('rp-ln-hl');
    ps.forEach(function(p) { $('.rp-ln[data-path=\"' + p + '\"]').addClass('rp-ln-hl'); });
  }
  $(document).on('focusin', '.rp-card', function() { lightLines(this); });
  // a card's heading (not a button or switch on it): the card marked, its
  // lines lit, and the first of them brought into view in the code's own box
  // only -- the cards and the page stay where they are
  $(document).on('click', '.rp-card-head', function(e) {
    if ($(e.target).closest('button, input, a, label, .dropdown-menu').length) return;
    var card = $(this).closest('.rp-card')[0];
    if (!card || !card.getAttribute('data-path')) return;
    $('.rp-card').removeClass('rp-card-selected');
    $(card).addClass('rp-card-selected');
    lightLines(card);
    var line = $('.rp-ln-hl:visible')[0];
    var box = line && $(line).parents('.rp-preview-col *').filter(function() {
      return this.scrollHeight > this.clientHeight + 1 && /auto|scroll/.test($(this).css('overflow-y'));
    })[0];
    if (!box) return;
    var l = line.getBoundingClientRect(), r = box.getBoundingClientRect();
    if (l.top < r.top || l.bottom > r.bottom) box.scrollTop += l.top - r.top - r.height / 3;
  });
  // the Layers menu: a card chosen is opened, selected and brought into view
  $(document).on('click', '.rp-layer-go', function(e) {
    e.preventDefault();
    var card = $('#' + $(this).data('target'));
    if (!card.length) return;
    $('.rp-card').removeClass('rp-card-selected');
    card.addClass('rp-card-selected rp-card-open');
    card[0].scrollIntoView({block: 'start', behavior: 'smooth'});
  });
  // a card asked for from elsewhere (the AI tab's \"to confirm\": its item,
  // the verb): opened, selected and brought into view once the builder has
  // drawn it -- tried for a few seconds, the report's form drawn in between
  Shiny.addCustomMessageHandler('rp-card-go', function(x) {
    var tries = 0;
    (function look() {
      var card = $('.rp-card[data-path=\"' + x.path + '\"]').first();
      if (!card.length) { if (++tries < 30) setTimeout(look, 200); return; }
      $('.rp-card').removeClass('rp-card-selected');
      card.addClass('rp-card-selected rp-card-open');
      card[0].scrollIntoView({block: 'start', behavior: 'smooth'});
    })();
  });
  // Enter in the add field adds; the new card's first field takes the focus
  var wantFocus = false;
  $(document).on('keydown', '.rp-add-item .selectize-input input', function(e) {
    if (e.key === 'Enter') {
      var box = $(this).closest('.rp-add-item');
      setTimeout(function() { box.find('.rp-add-btn').trigger('click'); }, 50);
    }
  });
  $(document).on('click', '.rp-add-btn', function() { wantFocus = true; });
  $(document).on('shiny:value', function() {
    if (!wantFocus) return;
    setTimeout(function() {
      // the card just added (marked new), else the last
      var card = $('.rp-card.rp-card-new').first();
      if (!card.length) card = $('.rp-card').last();
      if (!card.length) return;
      card[0].scrollIntoView({block: 'nearest'});
      var f = card.find('input:visible, select:visible').first();
      if (f.length) { f.trigger('focus'); wantFocus = false; }
    }, 50);
  });
})();
")
