import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { Sheet, initSync } from '../pkg/sheetlang.js';
import { Book, command, expression, link } from './book.mjs';
import { library, modules } from './language.mjs';
import { missions } from './missions.mjs';
import { unpack, convolve } from '../media/display.mjs';
import { synthetic, width, height } from '../media/devices.mjs';
initSync({ module: readFileSync(new URL('../pkg/sheetlang_bg.wasm', import.meta.url)) });
function sheet(t) {
  const s = new Sheet();
  t.after(() => s.free());
  return s;
}

test('real imports resolve transitively, all examples run and originals reject writes', (t) => {
  const s = sheet(t);
  command(s, 'import audio');
  command(s, 'mode immediate');
  s.set_formula('A1', 'matmul([[2,1]],[[3],[4]])');
  assert.equal(s.get_value('A1'), '[[10]]');
  command(s, 'import image');
  command(s, 'import render');
  for (const base of modules) {
    command(s, 'use ' + base);
    const old = s.get_value('B1');
    for (const cmd of ['B1 := 8', 'B1 = 43', 'mode temporal'])
      assert.throws(() => command(s, cmd), /immutable/);
    assert.throws(() => s.clear_cell('B1'), /immutable/);
    assert.equal(s.get_value('B1'), old);
    const entries = library(base);
    for (const row of entries.values()) {
      assert.doesNotMatch(row.result, /empty|#ERR/, row.name);
      assert.equal(s.get_value('C' + row.row), row.result);
      expression(row.definition, entries.size);
      expression(row.example, entries.size);
    }
  }
});

test('a dependency fork feeds downstream modules; temporal callers still sample the last beat', (t) => {
  const s = sheet(t);
  link(s, { dsp: { name: 'meter', cells: { B4: '(xs) => 88' } } });
  command(s, 'mode immediate');
  s.set_formula('A1', 'level([-2,4])');
  assert.equal(s.get_value('A1'), '88');
  command(s, 'import dsp');
  assert.equal(s.get_value('A1'), '3');
  s.set_formula('A1', 'here()');
  assert.match(s.get_value('A1'), /cycle/i);
  command(s, 'mode temporal');
  command(s, 'A1 := 6');
  s.set_formula('A1', 'here()+1');
  assert.equal(s.get_value('A1'), '6');
  s.tick();
  assert.equal(s.get_value('A1'), '7');
});

test('pinned imports survive branching and later changes; malformed imports fail atomically', (t) => {
  const b = new Book(missions.at(-1));
  t.after(() => b.sheet.free());
  const original = b.record,
    copy = { base: 'dsp', name: 'ghost', cells: { B1: '(l,r)=>(l-r)/2' } };
  b.rebind('dsp', copy);
  copy.cells.B1 = '(x,y)=>0';
  b.advance(9);
  b.seek(3);
  b.advance(30);
  assert.ok(b.won);
  assert.throws(() => b.rebind('dsp', { name: 'bad', cells: { A1: '7' } }), /Protected/);
  assert.throws(() => b.rebind('dsp', { name: 'bad', cells: { B1: 'tick()' } }), /Unknown/);
  assert.ok(b.won);
  b.restore(original);
  b.advance(30);
  assert.equal(b.won, false);
});

test('render metadata stays at the source while references retain numeric semantics', t=>{
  const s=sheet(t);link(s);command(s,'mode immediate');
  s.set_formula('A1','gauge(42,100,180)');s.set_formula('B1','A1+1');
  assert.deepEqual([...s.cell_style('A1')],[1,100,180]);
  assert.equal(s.get_value('B1'),'43');assert.equal(s.cell_style('B1'),undefined);
  s.set_formula('A1','7');assert.equal(s.cell_style('A1'),undefined);
});

test('PCM blocks retain every sample and support temporal filtering and FFT',t=>{
  const s=sheet(t);link(s);
  const wave=Float32Array.from({length:4096},(_,i)=>0.5*Math.sin(i*Math.PI/4));
  s.audio_block(wave,48000);
  for (const [id,source] of Object.entries({A1:'scope(rawmic(),190)',B1:'scope(lowpass(A1,400,5),30)',C1:'rms(B1)',D1:'bars(spectrum(A1),100,0)',E1:'blocksize(A1)'}))s.set_formula(id,source);
  for(let i=0;i<5;i++)s.tick();
  assert.deepEqual(s.cell_audio('A1'),wave);assert.equal(s.get_value('E1'),'[4096, 48000]');
  assert.ok(Number(s.get_value('C1'))<10);
  const bands=JSON.parse(s.get_value('D1'));assert.equal(bands.length,64);assert.ok(Math.max(...bands)>85);
});

test('full RGBA frames survive time delays, previews and per-pixel reads',t=>{
  const s=sheet(t);link(s);
  const rgba=new Uint8Array(1920*1080*4);rgba.set([7,9,13,255],rgba.length-4);
  s.video_frame(1920,rgba);s.set_formula('A1','photo(rawcam())');s.set_formula('B1','A1');s.set_formula('C1','pixel(A1,1919,1079)');s.tick();
  s.video_frame(1,new Uint8Array(4));s.tick();
  assert.equal(s.get_value('C1'),'[7, 9, 13, 255]');assert.deepEqual(s.cell_pixels('B1'),rgba);
});

test('host samples cross the WASM boundary in one frame and the CPU display clamps edges', (t) => {
  const s = sheet(t);
  link(s);
  command(s, 'mode immediate');
  s.set_formula('A1', 'display(negative(camera()),[0,0,0,1,0,0,0,0,0],1,10)');
  s.set_formula('B1', 'chime(200,mic())');
  s.media_frame(3, new Uint8Array([0, 100, 200, 20, 40, 60]), new Int32Array([-5, 15]));
  assert.deepEqual([...convolve(unpack(JSON.parse(s.get_value('A1'))))], [255, 255, 165, 245, 245, 225]);
  assert.equal(s.get_value('B1'), '[245, 10]');
  const { luma, samples } = synthetic(2);
  assert.equal(luma.length, width * height);
  assert.equal(samples.length, 64);
  assert.throws(() => unpack([[[1]], [], 0, 0]));
});
