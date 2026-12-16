import { Sheet } from '../pkg/sheetlang.js';
import { tokenize, modules, library } from './language.mjs';

export const cols = 'ABCDEFGHIJKL';
export const addr = (x, y) => cols[x] + (y + 1);
export function point(text) {
  const match = /^([A-L])([1-9]\d*)$/.exec(text.toUpperCase());
  if (!match) throw Error('Use an address like B2 or a range like B2:B16.');
  return [cols.indexOf(match[1]), Number(match[2]) - 1];
}
export const integer = /^-?\d+$/;
const ref = /(?<![\w$])(\$?)([a-z])(\$?)(\d+)\b/gi;
const literal = /"(?:[^"\\]|\\["\\nrt])*"/g;

// A1, %, braces and keywords inside a renderer belong to its language, not the sheet.
function editCode(text, transform) {
  const strings = [];
  const masked = text.replace(literal, (s) => {
    strings.push(s);
    return '""';
  });
  if (masked.replaceAll('""', '').includes('"')) throw Error('Check string quotes and escapes.');
  let i = 0;
  return transform(masked).replaceAll('""', () => strings[i++]);
}

// A1 translation is an editor feature. Native SheetLang @ offsets don't move.
export function shift(text, dx, dy) {
  if (!text.startsWith('=')) return text;
  return editCode(text, (code) =>
    code.replace(ref, (_, cx, c, ry, r) => {
      const x = cols.indexOf(c.toUpperCase()) + (cx ? 0 : dx);
      const y = Number(r) + (ry ? 0 : dy);
      if (!cols.includes(c.toUpperCase()) || !cols[x] || y < 1)
        throw Error('Reference outside the worksheet. Use $A$1 to pin a cell.');
      return cx + cols[x] + ry + y;
    }),
  );
}
function checkNumbers(s) {
  for (const n of s.match(/\d+/g) || []) {
    if (n.length > 19 || BigInt(n) > 9223372036854775807n) throw Error('Integer too large for SheetLang.');
  }
}
export function expression(source, rows) {
  if (!source) throw Error('Type an expression after =. For example, =A1*2.');
  if (source.length > 32768) throw Error('Use at most 32 KiB of source per cell.');
  return editCode(source, (code) => checkExpression(code, rows));
}
function checkExpression(source, rows) {
  if (source.length > 600)
    throw Error('Split long calculations into helper cells (600 characters per formula).');
  checkNumbers(source);
  if (source.includes('%')) throw Error('For a remainder use mod(n,m) instead of %.');
  if (/[<>]=/.test(source)) throw Error('Use < or > with ==, or negate a comparison with !().');
  const s = source
    .replace(ref, (_, cx, c, ry, r) => {
      if (!cols.includes(c.toUpperCase()) || +r < 1 || +r > rows)
        throw Error(`Reference ${c}${r} outside A1:L${rows}.`);
      return c.toUpperCase() + r;
    })
    .replace(/\b(if|then|else)\b/gi, (w) => w.toLowerCase());
  // Leave binding, calls, arrays and indexing to SheetLang. Programs may read
  // the circuit, but effect blocks must not bypass the edit boundary.
  if (/\beffect\b|[^\w\s"@+*/(),:\[\]!<>=&|\-]/.test(s))
    throw Error('Use a SheetLang expression without effects or commands.');
  for (const [, offsets] of s.matchAll(/@\s*\[([^\]]+)\]/g)) {
    if (offsets.split(',').length > 2 || offsets.match(/\d+/g)?.some((n) => +n > rows))
      throw Error('Use a two-dimensional offset within the worksheet.');
  }
  const tokens = tokenize(s);
  const unknown = tokens.find((t) => t.kind === 'unknown');
  if (unknown) throw Error(`Unknown name “${unknown.text}”. Open ƒx Library or declare a lambda parameter.`);
  return tokens.map((t) => (t.kind === 'fn' ? t.text.toLowerCase() : t.text)).join('');
}

export function command(sheet, line) {
  const result = sheet.execute_command(line);
  if (result.type !== 'output' || result.text.startsWith('Error:'))
    throw Error(result.message || result.text);
}

// A worksheet pins the imported source, not a pointer to mutable browser storage.
export function link(sheet, imports = {}) {
  for (const base of modules) {
    command(sheet, 'import ' + base);
    const fork = imports[base];
    if (!fork) continue;
    const { name, cells } = fork;
    if (!/^[a-z][a-z0-9_]{0,39}$/.test(name) || typeof name !== 'string') throw Error('Invalid fork name.');
    command(sheet, `fork ${base} ${name}`);
    command(sheet, 'import ' + name);
    command(sheet, 'use ' + name);
    for (const [id, source] of Object.entries(cells)) {
      if (!/^[BC][1-9]\d*$/.test(id) || +id.slice(1) > library(base).size)
        throw Error('Protected library cell.');
      sheet.set_formula(id, expression(source, library(base).size));
    }
  }
  command(sheet, 'use sheet');
}

// A printed closure isn't a snapshot: its captured environment, bound arguments
// and call site all matter. Persist player inputs and their timing instead, and
// replay the short run in WASM for undo, reload and atomic multi-cell edits.
export function initial() {
  return { tick: 0, edits: [] };
}
export class Book {
  constructor(mission, state = initial()) {
    this.mission = mission;
    this.rows = 40;
    this.locked = new Set(
      mission.live
        ? []
        : [...Object.keys(mission.rules), ...Object.keys(mission.values), ...(mission.border ?? [])],
    );
    this.restore(state);
  }
  raw(id) {
    return this.state.formulas[id] ?? this.state.values[id] ?? '';
  }
  get complete() {
    return this.state.tick === this.mission.ticks;
  }
  get won() {
    return this.complete && !this.state.beats.some((beat) => beat.miss);
  }
  get record() {
    const { tick, edits, imports } = this.state;
    return { tick: this.mission.live ? 0 : tick, edits, imports };
  }
  rebind(base, fork) {
    const imports = { ...this.state.imports };
    if (fork) imports[base] = structuredClone(fork);
    else delete imports[base];
    this.restore({
      ...this.record,
      imports,
      tick: 0,
      edits: this.state.edits.map(({ entries }) => ({ at: 0, entries })),
    });
  }
  restore({ tick, edits, imports = {} }) {
    if (!Number.isInteger(tick) || tick < 0 || tick > (this.mission.live ? 0 : this.mission.ticks))
      throw Error('Invalid clock.');
    const next = new Sheet();
    const state = { tick: 0, edits, imports, values: {}, formulas: {}, beats: [] };
    try {
      link(next, imports);
      next.execute_command(`alloc work [${cols.length},${this.rows}]`);
      for (const [id, v] of Object.entries(this.mission.values)) this.write(next, state, id, String(v));
      for (const [id, rule] of Object.entries(this.mission.rules)) this.write(next, state, id, '=' + rule);
      for (const { at, entries } of edits) {
        if (!Number.isInteger(at) || at < state.tick || at > tick) throw Error('Invalid edit time.');
        while (state.tick < at) this.beat(next, state);
        for (const [id, text] of entries) {
          if (this.locked.has(id)) throw Error(`${id} is protected. No cells changed.`);
          this.write(next, state, id, text);
        }
      }
      while (state.tick < tick) this.beat(next, state);
    } catch (e) {
      next.free();
      throw e;
    }
    this.sheet?.free();
    this.sheet = next;
    this.state = state;
  }
  write(sheet, state, id, input) {
    const [x, y] = point(id);
    if (id !== addr(x, y) || y >= this.rows) throw Error('Invalid cell address.');
    const text = input.trim();
    if (text.startsWith('=')) {
      const formula = shift('=' + text.slice(1).trim(), 0, 0);
      try {
        sheet.set_formula(id, expression(formula.slice(1), this.rows));
      } catch (e) {
        const msg = String(e).startsWith('Parse error')
          ? 'Check parentheses, parameters, => and operators.'
          : e.message || String(e);
        throw Error(`${id}: ${msg}`);
      }
      state.formulas[id] = formula;
      return;
    }
    const seed = text.startsWith(':=');
    const n = (seed ? text.slice(2) : text).trim().replace(/^\+(?=\d)/, '');
    if (text && !integer.test(n)) throw Error(`${id}: enter a whole number or start a formula with =.`);
    if (!seed) {
      sheet.clear_cell(id);
      delete state.formulas[id];
      delete state.values[id];
    }
    if (n) {
      checkNumbers(n);
      const res = sheet.execute_command(`${id} := ${n}`);
      if (res.type !== 'output' || res.text.startsWith('Error:')) throw Error(res.message || res.text);
      state.values[id] = String(BigInt(n));
    }
  }
  edit(entries) {
    const { tick, edits } = this.record;
    if (this.mission.live) {
      // Check the entire paste first. Apply it without resetting filter memory
      // or needing to replay any of the microphone/camera stream.
      const scratch = new Sheet();
      try {
        command(scratch, `alloc work [${cols.length},${this.rows}]`);
        const check = { values: {}, formulas: {} };
        for (const [id, text] of entries) this.write(scratch, check, id, text);
      } finally {
        scratch.free();
      }
      for (const [id, text] of entries) this.write(this.sheet, this.state, id, text);
      this.state.edits = [...edits, { at: 0, entries }];
      return;
    }
    this.restore({ ...this.record, edits: [...edits, { at: tick, entries }] });
  }
  seek(tick) {
    // Branch from a recorded beat, retaining only edits made by that point.
    if (tick > this.state.tick) throw Error('Beat not recorded yet.');
    this.restore({ ...this.record, tick, edits: this.state.edits.filter((e) => e.at <= tick) });
  }
  rewind() {
    // Reinstall the player's current program and explicit seeds before beat 1.
    this.restore({
      ...this.record,
      tick: 0,
      edits: this.state.edits.map(({ entries }) => ({ at: 0, entries })),
    });
  }
  beat(sheet, state) {
    sheet.tick();
    for (const id of Object.keys(state.formulas)) state.values[id] = sheet.get_value(id);
    state.tick++;
    if (this.mission.live) return;
    const expected = this.mission.trace[state.tick - 1];
    const ids = Object.keys(expected);
    const miss = ids.find((id) => state.values[id] !== String(expected[id]));
    const id = miss || ids[0];
    state.beats.push({ miss, id, actual: state.values[id], expected: expected[id] });
  }
  advance(n = 1) {
    const s = this.state;
    this.state = { ...s, values: { ...s.values }, beats: [...s.beats] };
    for (let i = 0; i < n && !this.complete; i++) this.beat(this.sheet, this.state);
  }
}
