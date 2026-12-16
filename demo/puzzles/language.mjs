import { Sheet } from '../pkg/sheetlang.js';

// Display the original text, not the pretty-printed closure (which may have
// captured values). Results come from the actual computed example column.
export const modules = ['std', 'matrix', 'dsp', 'image', 'audio', 'render'];
const catalogs = new Map();
export function library(base = 'std') {
  if (catalogs.has(base)) return catalogs.get(base);
  const sheet = new Sheet();
  try {
    sheet.execute_command('import ' + base);
    sheet.execute_command('use ' + base);
    const source = new Map(
      [...Sheet.library_source(base).matchAll(/^([A-D]\d+) = (.+)$/gm)].map(([, id, s]) => [id, s]),
    );
    const rows = sheet.ui_snapshot().tensors.find((t) => t.is_active).shape[1];
    const entries = [];
    for (let row = 1; row <= rows; row++) {
      const name = JSON.parse(sheet.get_value('A' + row)),
        definition = source.get('B' + row),
        example = source.get('C' + row);
      if (name === 'tick') continue; // Puzzles intentionally exclude effects.
      const args = definition
        .slice(1, definition.indexOf(')'))
        .split(',')
        .map((a) => a.trim())
        .filter(Boolean);
      entries.push({
        base,
        row,
        name,
        args,
        definition,
        example,
        signature: `${name}(${args.join(', ')})`,
        description: JSON.parse(sheet.get_value('D' + row)),
        result: sheet.get_value('C' + row),
      });
    }
    const catalog = new Map(entries.map((e) => [e.name, e]));
    catalogs.set(base, catalog);
    return catalog;
  } finally {
    sheet.free();
  }
}

let symbols;
export function environment(imports = {}) {
  symbols = new Map();
  for (const base of modules)
    for (const [name, entry] of library(base)) {
      const definition = imports[base]?.cells['B' + entry.row] ?? entry.definition;
      const params = definition.match(/^\(([^()]*)\)\s*=>/);
      const args = params
        ? params[1]
            .split(',')
            .map((x) => x.trim())
            .filter(Boolean)
        : entry.args;
      symbols.set(name, { ...entry, definition, args, signature: `${name}(${args.join(', ')})` });
    }
  return symbols;
}
export const functions = () => symbols ?? environment();

const keywords = new Set(['if', 'then', 'else', 'true', 'false', 'in']);
const atoms = new Set([
  '__fold',
  '__int',
  '__push',
  '__indices',
  '__port',
  '__paint',
  '__sin',
  '__shape',
  '__sample',
  '__pixel',
  '__rms',
  '__fft',
  '__svf',
  '__mix',
  '__composite',
]);
const lex =
  /"(?:[^"\\]|\\.)*"?|\/\/.*|\/\*.*?\*\/|\$?[A-Za-z]\$?\d+\b|[A-Za-z_]\w*|\d+|=>|:=|==|!=|\|\||&&|\s+|./g;
const tones = ['blue', 'orange', 'teal', 'pink'];
export function tokenize(s) {
  const params = new Set();
  const code = s.replace(/"(?:[^"\\]|\\.)*"?/g, '""');
  for (const [, list] of code.matchAll(/\(([\w,\s]*)\)\s*=>/g)) {
    for (const p of list.split(',')) params.add(p.trim());
  }
  const refs = new Map();
  return [...s.matchAll(lex)].map(({ 0: text, index: start }) => {
    let kind = '';
    if (text.startsWith('"')) kind = 'string';
    else if (text.startsWith('//') || text.startsWith('/*')) kind = 'comment';
    else if (/^\$?[a-z]\$?\d+$/i.test(text)) {
      const id = text.replaceAll('$', '').toUpperCase();
      if (!refs.has(id)) refs.set(id, tones[refs.size % tones.length]);
      kind = 'ref-' + refs.get(id);
    } else if (/^\d/.test(text)) kind = 'number';
    else if (keywords.has(text) || text === '=>') kind = 'key';
    else if (params.has(text)) kind = 'local';
    else if (functions().has(text.toLowerCase()) || atoms.has(text)) kind = 'fn';
    else if (/^[a-z_]/i.test(text)) kind = 'unknown';
    else if (text === '@' || text === ':=') kind = 'offset';
    return { text, start, end: start + text.length, kind };
  });
}

// Stack only the unfinished calls. Commas in nested lambdas and arrays are not
// separators in the outer call. This also works on incomplete editor input.
export function context(s, caret, manual = false, cellFunction = () => null) {
  const tokens = tokenize(s);
  const stack = [];
  let prev, word;
  for (const t of tokens) {
    if (t.start >= caret) break;
    if (t.end >= caret && /^[a-z_]\w*$/i.test(t.text)) word = t;
    if (!t.text.trim()) continue;
    if (t.text === '(' || t.text === '[') {
      let fn;
      if (t.text === '(' && prev?.kind === 'fn') fn = functions().get(prev.text.toLowerCase());
      if (t.text === '(' && prev?.kind.startsWith('ref-'))
        fn = cellFunction(prev.text.replaceAll('$', '').toUpperCase());
      stack.push({ fn, arg: 0 });
    }
    if (t.text === ')' || t.text === ']') stack.pop();
    if (t.text === ',' && stack.length) stack.at(-1).arg++;
    prev = t;
  }
  const prefix = word ? s.slice(word.start, caret) : '';
  const offer = manual || (prefix.length >= 2 && word.kind === 'unknown' && caret === word.end);
  const matches = offer
    ? [...functions().values()].filter((f) => f.name.startsWith(prefix.toLowerCase()))
    : [];
  return { matches, word, call: stack.reverse().find((c) => c.fn), tokens };
}

export function complete(s, start, end, fn, asValue = false) {
  const before = s.slice(0, start),
    after = s.slice(end);
  // As an argument, a function may itself be the value (map(abs, xs)).
  const hasCall = /^\s*\(/.test(after);
  const prefix = (before || '=') + fn.name;
  const suffix = hasCall || asValue ? '' : '()';
  return { value: prefix + suffix + after, caret: prefix.length + (!suffix ? 0 : fn.args.length ? 1 : 2) };
}
