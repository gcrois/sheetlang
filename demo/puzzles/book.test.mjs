import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { initSync } from '../pkg/sheetlang.js';
import { Book, shift } from './book.mjs';
import { missions } from './missions.mjs';
initSync({ module: readFileSync(new URL('../pkg/sheetlang_bg.wasm', import.meta.url)) });

// Spoilers: these are examples, not formulas consulted by the checker.
const answers = [
  '=C3',
  '=if A3 != B3 then 1-C3 else C3',
  '=(x) => if x < 5 then 5-x else x-5',
  '=(x) => x-@[-1,0]',
  '=(a) => (b) => 10*a+b',
  '=if A3 then C6 else B6',
  '=(f,g,x) => f(g(f(x)))',
  '=[A3,B3[0],B3[1],B3[2],B3[3],B3[4]]',
  '=() => if @[0,0] then 2 else if @[-1,0] == 1 || @[1,0] == 1 || @[0,-1] == 1 || @[0,1] == 1 then 1 else 0',
  '=if A1/2*2 == A1 then (() => if (@[-1,0] || 0) != (@[1,0] || 0) then 1 else 0) else (() => if (@[0,-1] || 0) != (@[0,1] || 0) then 1 else 0)',
];
function play(t, i) {
  const b = new Book(missions[i]);
  t.after(() => b.sheet.free());
  return b;
}
missions.forEach((m, i) =>
  test(m.title, (t) => {
    const b = play(t, i);
    b.advance(m.ticks);
    assert.equal(b.won, false, 'cannot win without a program');
    b.rewind();
    if (m.module) {
      assert.throws(() => b.edit([[m.start, '=42']]), /protected/);
      b.rebind('dsp', { name: 'sideband', cells: { B1: '(l,r) => (l-r)/2' } });
    } else b.edit([[m.start, answers[i]]]);
    b.advance(5);
    const before = b.state;
    b.edit([['L40', '42']]);
    assert.equal(b.state.values[m.start], before.values[m.start]);
    b.restore(JSON.parse(JSON.stringify(b.record)));
    b.advance(m.ticks);
    assert.equal(b.won, true, JSON.stringify(b.state.beats.find((x) => x.miss)));
    b.rewind();
    b.advance(m.ticks);
    assert.ok(b.won);
  }),
);
test('protect state and rules, rejecting entire batch and invalid saved writes', (t) => {
  const b = play(t, 0);
  const s = b.state;
  for (const text of ['12', ':=0', '', '=A1']) {
    const entries = [
      ['D3', '3'],
      ['C3', text],
    ];
    assert.throws(() => b.edit(entries), /protected/);
    assert.throws(() => b.restore({ tick: 0, edits: [{ at: 0, entries }] }), /protected/);
    assert.equal(b.state, s);
  }
  for (const bad of ['=1+', '=1%5', '=9999999999999999999999', '3.4', 'abc', '=effect { A3 := 0 }']) {
    assert.throws(() =>
      b.edit([
        ['D3', '12'],
        ['B1', bad],
      ]),
    );
    assert.equal(b.state, s);
  }
});
test('branching recreates the captured function and drops later edits', (t) => {
  const b = play(t, 4);
  b.edit([['B3', answers[4]]]);
  b.advance(5);
  const before = b.state.values.D3;
  b.advance(2);
  b.edit([['B3', '0']]);
  b.advance(4);
  const after = b.record;
  b.seek(5);
  assert.equal(b.state.values.D3, before);
  assert.equal(b.raw('B3'), answers[4]);
  b.advance(19);
  assert.ok(b.won);
  b.restore(after);
  assert.equal(b.raw('B3'), '0');
  assert.equal(b.state.tick, 11);
});
test('old misses cannot be undone by patching only the final state', (t) => {
  const b = play(t, 0);
  b.advance(10);
  b.edit([['D3', answers[0]]]);
  b.advance(11);
  assert.ok(!b.won);
  b.rewind();
  b.advance(21);
  assert.ok(b.won);
});
test('seed, replace, delete, undo; captured partial arguments survive an edit', (t) => {
  const b = play(t, 0);
  b.edit([
    ['A1', '=(x,y) => x+y'],
    ['B1', '=A1(7)'],
    ['C1', '=B1(2)'],
    ['D1', '=D1+1'],
  ]);
  b.advance(2);
  const snap = b.record;
  b.edit([
    ['A1', '0'],
    ['B1', '=0'],
    ['D1', ':=-4'],
  ]);
  b.advance();
  assert.equal(b.state.values.C1, '9');
  assert.equal(b.state.values.D1, '-3');
  b.edit([['D1', '']]);
  b.advance();
  assert.equal(b.raw('D1'), '');
  b.restore(snap);
  b.advance();
  assert.equal(b.state.values.D1, '3');
  assert.equal(shift('=$a1+b$2+$C$3+@[-1,0]', 1, 2), '=$A3+C$2+$C$3+@[-1,0]');
});
