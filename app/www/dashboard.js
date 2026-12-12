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

  // Markers in a domain checklist: {group, selector, marks: {domain: state}, titles: {state: text}}.
  // selector .nm-cov (default): coverage, state "full", "partial" or "none"; selector .nm-wbmark:
  // the Wayback mark (WB-5), state "due", "open", "done" or "none". CSS shows the matching icon.
  Shiny.addCustomMessageHandler('nm-coverage-marks', function (msg) {
    var group = document.getElementById(msg.group);
    if (!group) return;
    var marks = msg.marks || {};
    var titles = msg.titles || {};
    group.querySelectorAll((msg.selector || '.nm-cov') + '[data-outlet]').forEach(function (el) {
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

  // A running-job chip in the status strip, or a run in the database box, opens the live
  // progress of its run (APP-8): the server (app/run_progress.R) gets the run id as input$open_run.
  $(document).on('click', '.nm-run-chip[data-run-id], .nm-dbbox-run[data-run-id]', function () {
    Shiny.setInputValue('open_run', Number(this.getAttribute('data-run-id')), { priority: 'event' });
  });

  // ---- Database box in the bottom-left corner (APP-13) ------------------------------
  // app_query() (app/data_access.R) sends {state: "start", text} before every read and
  // {state: "end", text, ok, ms} after it. The newspaper spins only for a query that takes
  // longer than DB_SHOW_AFTER ms (most take a few ms: no flicker), then for at least
  // DB_MIN_SPIN ms, and it waits DB_GRACE ms after a query before saying "idle", so the
  // queries of one view (links, then articles of the coverage chart) spin as one; every
  // query ends up in the "Last" line.
  var DB_SHOW_AFTER = 150;
  var DB_MIN_SPIN = 500;
  var DB_GRACE = 400;
  var DB_FOLD_KEY = 'nm-dbbox-folded';
  var db = { text: '', since: 0, shownAt: 0, showTimer: null, hideTimer: null, tick: null };

  function dbBox() { return document.getElementById('nm-dbbox'); }
  function dbSet(selector, text) {
    var box = dbBox();
    var el = box && box.querySelector(selector);
    if (el) el.textContent = text;
  }
  function dbFmtMs(ms) { return ms < 1000 ? ms + ' ms' : (ms / 1000).toFixed(1) + ' s'; }
  function dbClock() { return new Date().toTimeString().slice(0, 8); }

  function dbShowBusy() {
    var box = dbBox();
    if (!box) return;
    db.shownAt = Date.now();
    box.classList.add('is-busy');
    dbSet('.nm-dbbox-now-text', db.text + '…');
    dbSet('.nm-dbbox-elapsed', '');
    clearInterval(db.tick);
    db.tick = setInterval(function () {             // a slow query shows how long it has been running
      var s = Math.floor((Date.now() - db.since) / 1000);
      dbSet('.nm-dbbox-elapsed', s >= 1 ? s + ' s' : '');
    }, 500);
  }

  function dbShowIdle() {
    var box = dbBox();
    clearInterval(db.tick);
    db.tick = null;
    if (!box) return;
    box.classList.remove('is-busy');
    dbSet('.nm-dbbox-now-text', 'Database idle');
    dbSet('.nm-dbbox-elapsed', '');
  }

  Shiny.addCustomMessageHandler('nm-db-activity', function (msg) {
    var box = dbBox();
    if (msg.state === 'start') {
      clearTimeout(db.hideTimer);
      db.hideTimer = null;
      db.text = msg.text;
      db.since = Date.now();
      if (box && box.classList.contains('is-busy')) {   // the next query of a series: keep spinning
        dbSet('.nm-dbbox-now-text', db.text + '…');
        dbSet('.nm-dbbox-elapsed', '');
      } else if (!db.showTimer) {
        db.showTimer = setTimeout(function () { db.showTimer = null; dbShowBusy(); }, DB_SHOW_AFTER);
      }
      return;
    }
    dbSet('.nm-dbbox-last', msg.ok
      ? 'Last: ' + msg.text + ' (' + dbFmtMs(msg.ms) + ', ' + dbClock() + ')'
      : 'Failed: ' + msg.text + ' (' + dbClock() + '). Is PostgreSQL running?');
    if (box) box.classList.toggle('is-failed', !msg.ok);
    if (db.showTimer) {                               // a quick query: it never started spinning
      clearTimeout(db.showTimer);
      db.showTimer = null;
      return;
    }
    clearTimeout(db.hideTimer);
    db.hideTimer = setTimeout(function () { db.hideTimer = null; dbShowIdle(); },
                              Math.max(DB_GRACE, DB_MIN_SPIN - (Date.now() - db.shownAt)));
  });

  // The logo folds the box to the logo alone (it still spins), remembered in this browser.
  function dbFold(folded) {
    var box = dbBox();
    if (!box) return;
    box.classList.toggle('is-folded', folded);
    var btn = box.querySelector('.nm-dbbox-logo');
    if (btn) btn.setAttribute('aria-expanded', folded ? 'false' : 'true');
  }
  $(document).on('click', '.nm-dbbox-logo', function () {
    var folded = !dbBox().classList.contains('is-folded');
    dbFold(folded);
    try { window.localStorage.setItem(DB_FOLD_KEY, folded ? '1' : '0'); } catch (e) { /* storage off: not remembered */ }
  });
  $(function () {
    var folded = false;
    try { folded = window.localStorage.getItem(DB_FOLD_KEY) === '1'; } catch (e) { /* storage off: unfolded */ }
    dbFold(folded);
  });
})();
