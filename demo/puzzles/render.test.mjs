import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { initSync } from '../pkg/sheetlang.js';
import { examples, buildSheet } from '../render/examples.mjs';
import { Book, shift } from './book.mjs';
import { sheets } from './live.mjs';

initSync({ module: readFileSync(new URL('../pkg/sheetlang_bg.wasm', import.meta.url)) });

for (const [kind, demo] of Object.entries(examples)) {
  test(`${kind}: the demo passes literal source through WASM while references see a number`, (t) => {
    const cells = Object.fromEntries(Object.entries(demo.cells).map(([id, [, text]]) => [id, text]));
    const sheet = buildSheet(demo.value, cells);
    t.after(() => sheet.free());
    const spec = [kind, cells.B1 + (cells.B3 ?? ''), (cells.B2 ?? '') + (cells.B4 ?? '')];
    assert.deepEqual(sheet.cell_renderer('D1'), spec);
    sheet.set_formula('A1', '31');
    assert.equal(sheet.get_value('E1'), '62');
    assert.equal(sheet.cell_renderer('E1'), undefined);
    assert.deepEqual(sheet.cell_renderer('D1'), spec);
    sheet.set_formula('B1', '"changed"');
    assert.equal(sheet.cell_renderer('D1')[1], 'changed' + (cells.B3 ?? ''));
  });
}

test('fill translates the input reference, not the HTML, selectors or CSS percentages', (t) => {
  const b = new Book(sheets.kinetic);
  t.after(() => b.sheet.free());
  const markup = '<b class="A1">{{value}}</b>';
  const css = '.A1 { width: 50%; color: #fff }';
  const draw = (cell) => `=html(${cell},${JSON.stringify(markup)},${JSON.stringify(css)})`;
  const translated = shift(draw('A10'), 1, 0);
  assert.equal(translated, draw('B10'));
  b.edit([['E12', translated]]);
  b.advance();
  assert.deepEqual(b.sheet.cell_renderer('E12'), ['html', markup, css]);
  assert.equal(b.state.values.E12, String(sheets.kinetic.values.B10));
});
