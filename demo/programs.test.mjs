import {test} from 'node:test';
import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {Sheet, initSync} from './pkg/sheetlang.js';

const read = path => readFileSync(new URL(path,import.meta.url));
initSync({module:read('./pkg/sheetlang_bg.wasm')});

function start(t,name) {
  const sheet = new Sheet();
  t.after(() => sheet.free());
  for (const line of read(`./programs/${name}.sheet`).toString().split('\n')) {
    if (!line || line.startsWith('//')) continue;
    const result = sheet.execute_command(line);
    assert.equal(result.type,'output',line);
    assert.doesNotMatch(result.text,/^Error:/);
  }
  const step = n => {
    for (let i = 0; i < n; i++) sheet.execute_command('tick');
  };
  return {sheet, step};
}

test('one seed installs 1,024 printers, repairs a rectangular cut and changes modulus', t => {
  const {sheet,step} = start(t,'loom');
  const cells = () => sheet.ui_cells(0,0,32,32);
  assert.equal(cells().filter(c => c.has_formula).length,1);
  step(150);
  const fabric = cells();
  assert.ok(fabric.every(c => c.formula === '#[0,33]()'));
  assert.deepEqual(new Set(fabric.map(c=>c.value)),new Set(['1','2']));
  sheet.execute_command('#[4:20,5:24] = 0');
  sheet.execute_command('#[4:20,5:24] := 0');
  assert.equal(cells().filter(c=>c.value==='0').length,340);
  step(120);
  assert.deepEqual(cells(),fabric);
  sheet.execute_command('#[0,35] := 3');
  step(70);
  assert.deepEqual(new Set(cells().map(c=>c.value)),new Set(['1','2','3']));
});

test('72 ticks restore the entire tensor unless a bit is disturbed', t => {
  const {sheet,step} = start(t,'echo');
  const initial = sheet.ui_active_state();
  step(36);
  assert.equal(sheet.ui_cells(53,1,1,1)[0].value,'1');
  assert.ok(sheet.ui_cells(0,0,52,30).filter(c=>c.value==='1').length > 500);
  step(36);
  assert.deepEqual(sheet.ui_active_state(),initial);
  step(36);
  const bit = Number(sheet.get_value('Q17'));
  sheet.execute_command(`#[16,16,0] := ${1-bit}`);
  step(36);
  const disturbed = sheet.ui_active_state();
  assert.ok(disturbed.filter((c,i)=>c.value !== initial[i].value).length > 500);
});
