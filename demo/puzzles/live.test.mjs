import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { initSync } from '../pkg/sheetlang.js';
import { Book } from './book.mjs';
import { sheets, phrase, rate } from './live.mjs';

initSync({ module: readFileSync(new URL('../pkg/sheetlang_bg.wasm', import.meta.url)) });

for (const [id, mission] of Object.entries(sheets)) {
  test(`${mission.title}: warm up the actual worksheet and edit without losing its clock`, (t) => {
    const book = new Book(mission);
    t.after(() => book.sheet.free());
    const sheet = book.sheet;
    let previous;
    for (let i = 0; i < 9; i++) {
      previous = book.state.values;
      if (id === 'signal') sheet.audio_block(phrase(i), rate);
      if (id === 'light') sheet.video_frame(1, new Uint8Array([10 * i, 0, 0, 255]));
      book.advance();
      for (const [cell, value] of Object.entries(book.state.values))
        assert.doesNotMatch(value, /#ERR/, `Beat ${i + 1}, ${cell}: ${value}`);
    }
    if (id === 'signal') {
      assert.deepEqual(sheet.cell_audio('A1'), phrase(8));
      assert.ok(sheet.cell_audio('C1').some((v) => v !== 0));
      assert.equal(JSON.parse(book.state.values.C2).length, 64);
    } else if (id === 'light') {
      assert.deepEqual([...sheet.cell_pixels('C1')], [30, 0, 0, 255]);
    } else if (id === 'studio') {
      assert.deepEqual(
        ['A1', 'B1', 'C1'].map((cell) => sheet.cell_renderer(cell)[0]),
        ['html', 'react', 'shader'],
      );
      assert.equal(
        book.state.values.D2,
        ['A1', 'B1', 'C1'].reduce((sum, cell) => sum + Number(previous[cell]), 0).toString(),
      );
    } else if (mission.surface) {
      const grid = JSON.parse(book.state.values.A1);
      assert.equal(grid.length, 10);
      assert.equal(book.state.values.A2, String(grid.flat().reduce((sum, x) => sum + x, 0)));
      const points = sheet.surface_vertices('A1', 10, 10);
      assert.equal(points.length, 11 * 11 * 3);
      assert.deepEqual(points.slice(0, 3), points.slice(30, 33));
      assert.equal(points[1], id === 'globe' ? -1 : 0);
      if (id === 'ring') assert.deepEqual(points.slice(0, 33), points.slice(-33));
      else for (let x = 0; x < 11; x++) assert.deepEqual([...points.slice(3 * x, 3 * x + 3)], [0, -1, 0]);
      // A custom plane replaces the geometry but not the upstream cell across the seam.
      book.edit([['B1', '=(u,v) => [u,v,0]']]);
      book.advance(4);
      assert.deepEqual(
        [...sheet.surface_vertices('A1', 10, 10).slice(0, 3)],
        [...new Float32Array([-0.18, -0.18, 0])],
      );
      assert.equal(book.state.values.B4, String(mission.values[id === 'ring' ? 'K4' : 'G4']));
    } else {
      assert.equal(book.state.values.E5, String(8 * mission.values.B10));
      assert.equal(sheet.cell_style('A1')[0], 4);
    }
    const original = book.raw(mission.start),
      tick = book.state.tick;
    assert.throws(
      () =>
        book.edit([
          [mission.start, '5'],
          ['B8', '=)'],
        ]),
      /B8/,
    );
    assert.equal(book.raw(mission.start), original);
    book.edit([[mission.start, '=gauge(7,10,90)']]);
    assert.equal(book.sheet, sheet);
    assert.equal(book.state.tick, tick);
    book.advance();
    assert.deepEqual([...sheet.cell_style(mission.start)], [1, 10, 90]);
    book.restore(JSON.parse(JSON.stringify(book.record)));
    assert.equal(book.state.tick, 0);
    assert.equal(book.raw(mission.start), '=gauge(7,10,90)');
    assert.equal(book.sheet.cell_audio('A1'), undefined);
    assert.equal(book.sheet.cell_pixels('A1'), undefined);
  });
}
