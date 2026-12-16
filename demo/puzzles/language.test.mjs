import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { initSync, Sheet } from '../pkg/sheetlang.js';
import { library, tokenize, context, complete } from './language.mjs';
import { Book, expression } from './book.mjs';
import { missions } from './missions.mjs';

initSync({ module: readFileSync(new URL('../pkg/sheetlang_bg.wasm', import.meta.url)) });

test('the catalog and examples are the computed std cells, not a JS function list', (t) => {
  const sheet = new Sheet();
  t.after(() => sheet.free());
  sheet.execute_command('use std');
  const rows = sheet.ui_snapshot().tensors.find((t) => t.is_active).shape[1];
  assert.equal(rows, library().size + 1);
  assert.equal(library().has('tick'), false);
  for (const entry of library().values()) {
    assert.equal(sheet.get_value('A' + entry.row), JSON.stringify(entry.name));
    assert.equal(sheet.get_value('C' + entry.row), entry.result);
    assert.doesNotMatch(entry.result, /^(empty|#ERR)/, entry.name);
    assert.doesNotThrow(() => expression(entry.example, 40));
    assert.doesNotThrow(() => expression(entry.definition, 40));
  }
  assert.equal(library().get('map').result, '[2, 3, 5]');
  assert.equal(library().get('fold').result, '24');
  assert.equal(library().get('filter').result, '[4, 8]');
  assert.equal(library().get('flat').result, '[1, 2, 3, 4]');
  assert.equal(library().get('sum').result, '7');
});

test('sealed originals and immediate fork examples', (t) => {
  const sheet = new Sheet();
  t.after(() => sheet.free());
  sheet.execute_command('use std');
  const { row } = library().get('abs');
  assert.throws(() => sheet.set_formula('B' + row, '(x)=>x*x'), /immutable/);
  for (const line of ['fork std squares', 'import squares', 'use squares']) sheet.execute_command(line);
  sheet.set_formula('B' + row, '(x) => x*x');
  assert.equal(sheet.get_value('C' + row), '49');
  assert.equal(library().get('abs').result, '7');
});

test('puzzle functions work at the caller, survive replay and remain first class', (t) => {
  const b = new Book(missions[0]);
  t.after(() => b.sheet.free());
  b.edit([
    ['D3', '=left()'],
    ['A15', '=map(abs)'],
    ['A16', '=A15([-7,2])'],
    ['A17', '=sum([true,false,[3,4]])'],
    ['B15', '=map((v) => v+2, [1,2])'],
  ]);
  b.advance(12);
  b.restore(b.record);
  b.advance(9);
  assert.ok(b.won);
  assert.equal(b.state.values.A16, '[7, 2]');
  assert.equal(b.state.values.A17, '8');
  assert.equal(b.state.values.B15, '[3, 4]');
  for (const name of ['tick', '__tick', 'mystery'])
    assert.throws(() => b.edit([['A1', `=${name}()`]]), /Unknown name/);
});

test('assist distinguishes local parameters, unknown names and nested calls', () => {
  const words = tokenize('=(f,x) => f(abs(x)) + nope(C3)');
  assert.deepEqual(
    words.filter((t) => t.kind === 'unknown').map((t) => t.text),
    ['nope'],
  );
  assert.equal(words.find((t) => t.text === 'f').kind, 'local');
  assert.equal(words.find((t) => t.text === 'abs').kind, 'fn');
  const source = '=fold((a,x) => a+x, sum([1,2]), ';
  const { call } = context(source, source.length);
  assert.equal(call.fn.name, 'fold');
  assert.equal(call.arg, 2);
  assert.equal(context('=m', 2).matches.length, 0);
  assert.equal(context('=ma', 3).matches[1].name, 'map');
  assert.deepEqual(complete('=ma', 1, 3, library().get('map')), { value: '=map()', caret: 5 });
  assert.deepEqual(complete('=map(ab)', 5, 7, library().get('abs'), true), {
    value: '=map(abs)',
    caret: 8,
  });
});
