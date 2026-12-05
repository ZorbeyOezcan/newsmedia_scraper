// Small client-side helpers for the dashboard (loaded by app_dependencies() in
// app/components.R). Display only: every decision is made in R on the server.
(function () {
  'use strict';

  // Enable or disable a button: {id, disabled}.
  Shiny.addCustomMessageHandler('nm-set-disabled', function (msg) {
    var el = document.getElementById(msg.id);
    if (!el) return;
    el.disabled = !!msg.disabled;
    el.setAttribute('aria-disabled', msg.disabled ? 'true' : 'false');
  });

  // An empty date field opens its calendar at its earliest allowed day (so "To" opens
  // at the month of "From") instead of at today.
  $(document).on('show', '.nm-date-field input', function () {
    var dp = $(this).data('datepicker');
    if (!dp || this.value) return;
    var start = dp.o.startDate;
    if (start instanceof Date && isFinite(start)) {
      dp.viewDate = new Date(start);
      dp.fill();
    }
  });

  // Coverage markers in a domain checklist: {group, marks: {domain: state}, titles: {state: text}}.
  // state is "full", "partial" or "none"; CSS shows the matching icon.
  Shiny.addCustomMessageHandler('nm-coverage-marks', function (msg) {
    var group = document.getElementById(msg.group);
    if (!group) return;
    var marks = msg.marks || {};
    var titles = msg.titles || {};
    group.querySelectorAll('.nm-cov[data-outlet]').forEach(function (el) {
      var state = marks[el.getAttribute('data-outlet')] || 'none';
      el.setAttribute('data-state', state);
      if (titles[state]) {
        el.setAttribute('title', titles[state]);
        el.setAttribute('aria-label', titles[state]);
      } else {
        el.removeAttribute('title');
        el.removeAttribute('aria-label');
      }
    });
  });
})();
