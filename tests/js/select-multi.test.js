/* Blockr.Select's multi: All, None, `min`, a burst of picks in place, what a
 * push from R does to picks the caller has not heard yet, the field's text,
 * the groups, the fold and the drag.
 *
 * Runs blockr-select.js on blockr-ui.js in happy-dom, with a fake clock
 * owning setTimeout so a test says `tick(1000)` instead of waiting out the
 * report delay.
 */
'use strict';

const test = require('node:test');
const assert = require('node:assert');
const fs = require('node:fs');
const path = require('node:path');
const { Window } = require('happy-dom');

const JS_DIR = path.join(__dirname, '..', '..', 'inst', 'assets', 'js');

const json = (x) => JSON.parse(JSON.stringify(x));

/** A multi of `form` ('multi' or 'list') on `options`, and a way to drive it. */
function mount(form, config) {
  const win = new Window({ url: 'http://localhost/' });
  // The fake clock, installed before the scripts read setTimeout.
  win.eval(`
    window.__now = 0;
    window.__timers = [];
    window.__seq = 0;
    window.setTimeout = function (fn, ms) {
      var id = ++window.__seq;
      window.__timers.push({ id: id, at: window.__now + (ms || 0), fn: fn });
      return id;
    };
    window.clearTimeout = function (id) {
      window.__timers = window.__timers.filter(function (t) { return t.id !== id; });
    };
    window.Blockr = { icons: { chevron: '', confirm: '<svg></svg>', grip: '<svg></svg>' } };
  `);
  win.eval(fs.readFileSync(path.join(JS_DIR, 'blockr-ui.js'), 'utf8'));
  win.eval(fs.readFileSync(path.join(JS_DIR, 'blockr-select.js'), 'utf8'));
  const doc = win.document;
  doc.body.innerHTML = '<div id="host"></div>';
  const changes = [];
  const handle = win.Blockr.Select[form](doc.getElementById('host'), Object.assign({
    onChange: (v) => changes.push(json(v))
  }, config));
  const panel = () => doc.querySelector('.blockr-select__panel');
  const btn = (text) => Array.from(panel().querySelectorAll('.blockr-select__bulk-btn'))
    .find((b) => b.textContent.startsWith(text));
  const api = {
    win, doc, handle, changes,
    value: () => json(handle.getValue()),
    tick(ms) {
      const until = win.__now + ms;
      for (;;) {
        const due = win.__timers.filter((t) => t.at <= until).sort((a, b) => a.at - b.at)[0];
        if (!due) break;
        win.__timers = win.__timers.filter((t) => t !== due);
        win.__now = due.at;
        due.fn();
      }
      win.__now = until;
    },
    open() { doc.querySelector('.blockr-select__control').click(); },
    close() { doc.querySelector('.blockr-select__control').click(); },
    row: (v) => panel().querySelector(`.blockr-select__option[data-value="${v}"]`),
    tickRow(v) { api.row(v).click(); },
    all() { btn('All').click(); },
    none() { btn('None').click(); },
    noneBtn: () => btn('None'),
    filter(q) {
      const input = panel().querySelector('.blockr-select__search');
      input.value = q;
      input.dispatchEvent(new win.Event('input'));
    },
    count: () => panel().querySelector('.blockr-select__count').textContent
  };
  return api;
}

const OPTS = ['CR', 'NE', 'PD', 'PR', 'SD'];

test('All ticks every option and a dropdown reports it once, on close', () => {
  const p = mount('multi', { options: OPTS, selected: ['PD'] });
  p.open();
  p.all();
  assert.deepStrictEqual(p.value(), ['PD', 'CR', 'NE', 'PR', 'SD']);
  assert.deepStrictEqual(p.changes, []);
  p.close();
  assert.deepStrictEqual(p.changes, [['PD', 'CR', 'NE', 'PR', 'SD']]);
});

test('ruled-out options (count 0) are listed but not counted, and All skips them', () => {
  const opts = [
    { value: 'Week 1', count: 12 },
    { value: 'Week 2', count: 9 },
    { value: 'Unscheduled 1', count: 0 },
    { value: 'Unscheduled 2', count: 0 }
  ];
  const p = mount('multi', { options: opts, selected: [] });
  p.open();
  assert.ok(p.row('Unscheduled 1'), 'a ruled-out option stays listed');
  assert.match(p.count(), /^0 of 2 /);
  p.all();
  assert.deepStrictEqual(p.value(), ['Week 1', 'Week 2']);
  assert.match(p.count(), /^2 of 2 /);
});

test('a ruled-out pick still counts, so the head never reads more picks than total', () => {
  const opts = [
    { value: 'Week 1', count: 12 },
    { value: 'Unscheduled 1', count: 0 }
  ];
  const p = mount('multi', { options: opts, selected: ['Unscheduled 1'] });
  p.open();
  assert.match(p.count(), /^1 of 2 /);
});

test('None in place empties the list and reports [] after the pause', () => {
  const p = mount('list', { options: OPTS, selected: OPTS.slice() });
  p.none();
  assert.deepStrictEqual(p.value(), []);
  assert.match(p.count(), /^0 of 5/);
  p.tick(999);
  assert.deepStrictEqual(p.changes, []);
  p.tick(1);
  assert.deepStrictEqual(p.changes, [[]]);
  p.tick(5000);
  assert.deepStrictEqual(p.value(), []);
});

test('with a filter typed, All and None act on the matching rows only', () => {
  const p = mount('multi', { options: OPTS, selected: ['CR', 'SD'] });
  p.open();
  p.filter('P');
  p.all();
  assert.deepStrictEqual(p.value(), ['CR', 'SD', 'PD', 'PR']);
  p.none();
  assert.deepStrictEqual(p.value(), ['CR', 'SD']);
});

test('min: None is held back where it would leave too few, and says why', () => {
  const p = mount('list', { options: OPTS, selected: ['CR', 'PD'], min: 1, minHint: 'Keep one' });
  assert.strictEqual(p.noneBtn().getAttribute('aria-disabled'), 'true');
  p.none();
  p.tick(2000);
  assert.deepStrictEqual(p.value(), ['CR', 'PD']);
  assert.deepStrictEqual(p.changes, []);
  // Filtered to PD alone, None would leave CR: allowed.
  p.filter('PD');
  assert.strictEqual(p.noneBtn().getAttribute('aria-disabled'), 'false');
  p.none();
  assert.deepStrictEqual(p.value(), ['CR']);
});

test('min: the last pick does not untick, and its row says it is locked', () => {
  const p = mount('list', { options: OPTS, selected: ['CR', 'PD'], min: 1 });
  p.tickRow('PD');
  assert.deepStrictEqual(p.value(), ['CR']);
  assert.strictEqual(p.row('CR').getAttribute('aria-disabled'), 'true');
  p.tickRow('CR');
  assert.deepStrictEqual(p.value(), ['CR']);
  p.tick(1000);
  assert.deepStrictEqual(p.changes, [['CR']]);
  // Ticking another unlocks both.
  p.tickRow('SD');
  assert.strictEqual(p.row('CR').getAttribute('aria-disabled'), null);
});

test('a burst of picks in place is one report, of where the burst ended', () => {
  const p = mount('list', { options: OPTS, selected: ['CR'] });
  p.tickRow('PD');
  p.tick(300);
  p.tickRow('SD');
  p.tick(300);
  p.tickRow('PD');
  p.tick(300);
  assert.deepStrictEqual(p.changes, []);
  p.tick(1000);
  assert.deepStrictEqual(p.changes, [['CR', 'SD']]);
});

test('in place, a push of the old picks during the pause does not undo new ones', () => {
  const p = mount('list', { options: OPTS, selected: ['CR', 'PD'] });
  p.tickRow('SD');
  // R echoes what it had before it heard of SD.
  p.handle.setOptions(OPTS, ['CR', 'PD']);
  assert.deepStrictEqual(p.value(), ['CR', 'PD', 'SD']);
  p.tick(1000);
  assert.deepStrictEqual(p.changes, [['CR', 'PD', 'SD']]);
});

test('in place, a push that matches the report is quiet', () => {
  const p = mount('list', { options: OPTS, selected: ['CR'] });
  p.tickRow('PD');
  p.tick(1000);
  p.handle.setOptions(OPTS, ['CR', 'PD']);
  p.tick(5000);
  assert.deepStrictEqual(p.value(), ['CR', 'PD']);
  assert.deepStrictEqual(p.changes, [['CR', 'PD']]);
});

test('in place, a push that differs after the report is taken, and not sent back', () => {
  const p = mount('list', { options: OPTS, selected: ['CR'] });
  p.tickRow('PD');
  p.tick(1000);
  // R refused PD and says CR alone.
  p.handle.setOptions(OPTS, ['CR']);
  p.tick(5000);
  assert.deepStrictEqual(p.value(), ['CR']);
  assert.deepStrictEqual(p.changes, [['CR', 'PD']]);
});

test('a pending pick no longer offered is dropped from the report', () => {
  const p = mount('list', { options: OPTS, selected: ['CR'] });
  p.tickRow('SD');
  p.handle.setOptions(['CR', 'PD'], ['CR']);
  p.tick(1000);
  assert.deepStrictEqual(p.value(), ['CR']);
  assert.deepStrictEqual(p.changes, []);
});

test('an open dropdown keeps its changes against a push of the old picks', () => {
  const p = mount('multi', { options: OPTS, selected: ['CR'] });
  p.open();
  p.tickRow('PR');
  p.handle.setOptions(OPTS, ['CR']);
  assert.deepStrictEqual(p.value(), ['CR', 'PR']);
  p.close();
  assert.deepStrictEqual(p.changes, [['CR', 'PR']]);
});

test('an open dropdown with no changes takes a push, and does not send it back', () => {
  const p = mount('multi', { options: OPTS, selected: ['CR'] });
  p.open();
  p.handle.setOptions(OPTS, ['NE']);
  assert.deepStrictEqual(p.value(), ['NE']);
  p.close();
  assert.deepStrictEqual(p.changes, []);
});

test('a closed dropdown takes a push of new choices and picks', () => {
  const p = mount('multi', { options: OPTS, selected: ['CR'] });
  p.handle.setOptions(['A', 'B'], ['B']);
  assert.deepStrictEqual(p.value(), ['B']);
  p.handle.setValue(null);
  assert.deepStrictEqual(p.value(), ['B']);
  p.handle.setValue([]);
  assert.deepStrictEqual(p.value(), []);
});

test('a dropdown destroyed while open reports the picks made since it opened', () => {
  const p = mount('multi', { options: OPTS, selected: ['CR'] });
  p.open();
  p.tickRow('SD');
  p.handle.destroy();
  assert.deepStrictEqual(p.changes, [['CR', 'SD']]);
  const q = mount('multi', { options: OPTS, selected: ['CR'] });
  q.open();
  q.handle.destroy();
  assert.deepStrictEqual(q.changes, []);
});

test('the count holds picks the options do not, so it never reads 2 of 1', () => {
  const p = mount('multi', { options: ['A'], selected: ['A', 'B'] });
  p.open();
  assert.match(p.count(), /^2 of 2 /);
  p.handle.updateOptions([]);
  assert.match(p.count(), /^2 of 2 /);
});

test('All picks every option, past the rows the list shows', () => {
  const many = Array.from({ length: 230 }, (_, i) => `v${i}`);
  const p = mount('multi', { options: many, selected: [] });
  p.open();
  p.all();
  assert.strictEqual(p.value().length, 230);
  assert.match(p.count(), /^230 of 230 /);
  p.filter('v1');
  p.none();
  // v1, v10..v19, v100..v199: 111 rows match.
  assert.strictEqual(p.value().length, 230 - 111);
  p.all();
  assert.strictEqual(p.value().length, 230);
});

/** A key on the filter box. */
const key = (p, k) => {
  const input = p.doc.querySelector('.blockr-select__panel .blockr-select__search');
  input.dispatchEvent(new p.win.KeyboardEvent('keydown', { key: k, bubbles: true, cancelable: true }));
};

test('Space ticks the highlighted row while the filter is empty', () => {
  const p = mount('multi', { options: OPTS, selected: [] });
  p.open();
  key(p, 'ArrowDown');
  key(p, ' ');
  assert.deepStrictEqual(p.value(), ['CR']);
  p.filter('P');
  key(p, ' ');
  assert.deepStrictEqual(p.value(), ['CR']);
});

test('Tab closes a dropdown, reports, and puts the focus back on the field', () => {
  const p = mount('multi', { options: OPTS, selected: [] });
  p.open();
  key(p, 'ArrowDown');
  key(p, 'Enter');
  key(p, 'Tab');
  assert.deepStrictEqual(p.changes, [['CR']]);
  assert.strictEqual(p.doc.activeElement, p.doc.querySelector('.blockr-select__control'));
});

test('an open menu takes new choices, keeping the picks made in it', () => {
  const win = mount('multi', { options: [] }).win;
  const anchor = win.document.createElement('span');
  win.document.body.appendChild(anchor);
  const changes = [];
  const menu = win.Blockr.Select.menu(anchor, {
    mode: 'multi', options: OPTS, selected: ['CR', 'PD'], onChange: (v) => changes.push(json(v))
  });
  const row = (v) => win.document.querySelector(`.blockr-select__panel .blockr-select__option[data-value="${v}"]`);
  row('SD').click();
  // R redrew the word: PD is gone from the data.
  menu.setOptions(['CR', 'NE', 'SD'], ['CR']);
  assert.strictEqual(row('PD'), null);
  menu.close();
  win.__timers.forEach((t) => t.fn());
  assert.deepStrictEqual(changes, [['CR', 'SD']]);
});


/** A drag the way a browser delivers it, from one row to the top or the
 *  bottom half of another. */
const drag = (p, from, to, half) => {
  const { win } = p;
  const dt = { setData() {}, effectAllowed: '', dropEffect: '' };
  const fire = (el, type, y) => {
    const e = new win.MouseEvent(type, { bubbles: true, cancelable: true, clientY: y });
    Object.defineProperty(e, 'dataTransfer', { value: dt });
    el.dispatchEvent(e);
  };
  // happy-dom lays nothing out: every row is at 0 with no height, so the
  // pointer is above the middle for 'before' and below it for 'after'.
  const y = half === 'before' ? -1 : 1;
  fire(p.row(from), 'dragstart', 0);
  fire(p.row(to), 'dragover', y);
  fire(p.row(to), 'drop', y);
  fire(p.row(from), 'dragend', 0);
};

test('the picks drag into order by default, and report the order on close', () => {
  const p = mount('multi', { options: OPTS, selected: ['CR', 'PD', 'SD'] });
  p.open();
  assert.strictEqual(p.row('CR').getAttribute('draggable'), 'true');
  assert.ok(p.row('CR').querySelector('.blockr-select__grip'), 'a pick shows its grip');
  assert.strictEqual(p.row('NE').getAttribute('draggable'), null, 'a row not picked does not drag');
  drag(p, 'SD', 'CR', 'before');
  assert.deepStrictEqual(p.value(), ['SD', 'CR', 'PD']);
  p.close();
  assert.deepStrictEqual(p.changes, [['SD', 'CR', 'PD']]);
});

test('reorderable: false leaves the picks in place', () => {
  const p = mount('multi', { options: OPTS, selected: ['CR', 'PD'], reorderable: false });
  p.open();
  assert.strictEqual(p.row('CR').getAttribute('draggable'), null);
  assert.strictEqual(p.row('CR').querySelector('.blockr-select__grip'), null);
});

test('with a filter typed the picks do not drag', () => {
  const p = mount('multi', { options: OPTS, selected: ['CR', 'PD'] });
  p.open();
  p.filter('C');
  assert.strictEqual(p.row('CR').getAttribute('draggable'), null);
});

test('the field shows up to two picks by name, then a count and the names muted, never All', () => {
  const face = (p) => [p.doc.querySelector('.blockr-select__lead').textContent,
    p.doc.querySelector('.blockr-select__rest').textContent];
  assert.deepStrictEqual(face(mount('multi', { options: OPTS })), ['None', '']);
  assert.deepStrictEqual(face(mount('multi', { options: OPTS, placeholder: 'Pick columns' })),
    ['Pick columns', '']);
  assert.deepStrictEqual(face(mount('multi', { options: OPTS, selected: ['PD', 'CR'] })), ['PD, CR', '']);
  assert.deepStrictEqual(face(mount('multi', { options: OPTS, selected: ['PD', 'CR', 'SD'] })),
    ['3 of 5', 'PD, CR, SD']);
  assert.deepStrictEqual(face(mount('multi', { options: OPTS, selected: OPTS.slice() })),
    ['5 of 5', 'CR, NE, PD, PR, SD'], 'never "All": the picks are a list of values');
});

test('Escape closes a dropdown and reports, like any other close', () => {
  const p = mount('multi', { options: OPTS, selected: [] });
  p.open();
  p.tickRow('NE');
  // Escape reaches the dismiss stack on the document.
  p.doc.dispatchEvent(new p.win.KeyboardEvent('keydown', { key: 'Escape', bubbles: true }));
  assert.ok(!p.doc.querySelector('.blockr-select--multi').classList.contains('blockr-select--open'));
  assert.deepStrictEqual(p.changes, [['NE']]);
});

test('typing on the closed field opens it with the letter as the filter', () => {
  const p = mount('multi', { options: OPTS });
  const control = p.doc.querySelector('.blockr-select__control');
  control.dispatchEvent(new p.win.KeyboardEvent('keydown', { key: 'p', bubbles: true, cancelable: true }));
  const rows = Array.from(p.doc.querySelectorAll('.blockr-select__panel .blockr-select__option'))
    .map((r) => r.getAttribute('data-value'));
  assert.deepStrictEqual(rows, ['PD', 'PR']);
});

test('options with a group show under its name, and the filter matches groups and keywords', () => {
  const opts = [
    { value: 'ALB', group: 'Chemistry', keywords: 'liver' },
    { value: 'ALT', group: 'Chemistry' },
    { value: 'HGB', group: 'Hematology' }
  ];
  const p = mount('multi', { options: opts, selected: ['HGB'] });
  p.open();
  const heads = () => Array.from(p.doc.querySelectorAll('.blockr-select__group, .blockr-select__subgroup'))
    .map((h) => h.textContent);
  assert.deepStrictEqual(heads(), ['Selected', 'Chemistry']);
  p.filter('liver');
  assert.ok(p.row('ALB'));
  assert.strictEqual(p.row('ALT'), null);
  p.filter('hema');
  assert.ok(p.row('HGB'));
});

test('a long list in place folds what is not picked until it is opened', () => {
  const many = Array.from({ length: 20 }, (_, i) => `v${i}`);
  const p = mount('list', { options: many, selected: ['v3'], addLabel: 'Add columns' });
  const unfold = () => p.doc.querySelector('.blockr-select__unfold');
  assert.strictEqual(unfold().textContent, '+ Add columns (19)');
  assert.strictEqual(p.row('v0'), null);
  unfold().click();
  assert.ok(p.row('v0'));
  assert.strictEqual(unfold().textContent, 'Show only the picks');
});

test('before its options load, the field names the picks and shows no count', () => {
  // A filter that fetches its values on the first open starts with the
  // picks alone, which would otherwise read as every value.
  const lead = (p) => p.doc.querySelector('.blockr-select__lead').textContent;
  assert.strictEqual(lead(mount('multi', { options: [], selected: ['hurricane', 'tropical storm'] })),
    'hurricane, tropical storm');
  const p = mount('multi', { options: [], selected: ['a', 'b', 'c'] });
  assert.strictEqual(lead(p), 'a, b, c');
  p.handle.updateOptions(['a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i']);
  assert.strictEqual(lead(p), '3 of 9');
});

test('the field\'s tooltip names every pick with its label', () => {
  const p = mount('multi', {
    options: [{ value: 'AGE', label: 'Age' }, { value: 'SEX', label: 'Sex' }],
    selected: ['AGE', 'SEX']
  });
  const tip = p.win.Blockr.tooltip.text(p.doc.querySelector('.blockr-select__control'));
  assert.match(tip, /AGE/);
  assert.match(tip, /Age/);
  assert.match(tip, /SEX/);
  assert.match(tip, /Sex/);
});

test('a single pick shows its label in the tooltip while the field fits', () => {
  // Nothing is cut off in happy-dom, so keyboard focus shows a tooltip at
  // once, unless it waits for the field to be cut off.
  const card = (p) => {
    p.doc.querySelector('.blockr-select__control').focus();
    return p.doc.querySelector('.blockr-tooltip');
  };
  const labelled = mount('multi', {
    options: [{ value: 'ARM', label: 'Description of Planned Arm' }], selected: ['ARM']
  });
  const tip = card(labelled);
  assert.ok(tip, 'shown while the field fits');
  assert.strictEqual(tip.querySelector('.blockr-tooltip__meta').textContent, 'Description of Planned Arm');
  // A pick without a label would only repeat the field.
  assert.strictEqual(card(mount('multi', { options: ['CR', 'PD'], selected: ['CR'] })), null);
});
