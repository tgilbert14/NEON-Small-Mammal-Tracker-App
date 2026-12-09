/* Dialogs: focus return and scroll release. Shared NEON-suite block: keep it
   identical in every app.
   Focus. Shiny opens a dialog from the server, so Bootstrap never learns which
   control opened it, and keyboard focus falls to <body> when the dialog closes.
   This remembers the control that had focus when a dialog opened and gives
   focus back to it on close. If a second dialog replaces the first, the first
   dialog's opener is kept until no dialog is left.
   Pointer. A click or tap on something that does not take focus (a chart bar)
   can open a dialog while some other control still holds focus. That control
   is not the opener, and giving it focus would scroll the page away. So the
   focused control counts as the opener only when the last press was a key or
   landed on that control.
   Scroll. When a dialog is replaced while it is open, Bootstrap records the
   page's locked state as the state to restore, and the page stops scrolling
   for good once the last dialog closes. So the page's own scroll styles are
   noted before the first dialog opens and, if the page is still locked after
   the last one closes, put back.
   Only Bootstrap dialogs count: jQuery also runs these handlers for the bare
   "show" and "hidden" events Shiny fires on a conditional panel, so an event
   whose target is not a .modal element is ignored. */
(function () {
  if (window.neonDialogFocus || !window.jQuery) return;
  window.neonDialogFocus = true;
  var opener = null, openerId = '', current = null, before = null, pressed = null;
  var PROPS = ['overflow', 'padding-right', 'margin-right'];
  function press(e) { pressed = e.target; }
  document.addEventListener('pointerdown', press, true);
  document.addEventListener('click', press, true);
  document.addEventListener('keydown', function () { pressed = null; }, true);
  function usable(el) {
    return !!el && el !== document.body && document.contains(el) && !el.disabled &&
      el.getClientRects().length > 0 && !el.closest('.modal');
  }
  function dialog(e) {
    return !!(e.target && e.target.classList && e.target.classList.contains('modal'));
  }
  function note() {
    var els = [document.body].concat(Array.prototype.slice.call(
      document.querySelectorAll('.fixed-top, .fixed-bottom, .is-fixed, .sticky-top')));
    return els.map(function (el) {
      return { el: el, was: PROPS.map(function (p) { return el.style.getPropertyValue(p); }) };
    });
  }
  function putBack(list) {
    if (document.body.style.overflow !== 'hidden' || list[0].was[0] === 'hidden') return;
    list.forEach(function (r) {
      if (!document.contains(r.el)) return;
      PROPS.forEach(function (p, i) {
        if (r.was[i]) r.el.style.setProperty(p, r.was[i]); else r.el.style.removeProperty(p);
        r.el.removeAttribute('data-bs-' + p);
      });
    });
    document.body.classList.remove('modal-open');
  }
  window.jQuery(document).on('show.bs.modal', function (e) {
    if (!dialog(e)) return;
    var a = document.activeElement;
    if (usable(a) && (!pressed || a.contains(pressed))) { opener = a; openerId = a.id || ''; }
    if (!before) before = note();
    current = e.target;
  });
  window.jQuery(document).on('hidden.bs.modal', function (e) {
    if (!dialog(e)) return;
    if (e.target === current) {
      var other = document.querySelector('.modal.show');
      if (other) current = other;
      else { current = null; if (before) putBack(before); before = null; }
    }
    setTimeout(function () {
      if (document.querySelector('.modal.show')) return;
      var target = usable(opener) ? opener : (openerId ? document.getElementById(openerId) : null);
      opener = null; openerId = '';
      var a = document.activeElement;
      if (a && a !== document.body && document.contains(a)) return;
      if (usable(target)) target.focus();
    }, 0);
  });
})();
