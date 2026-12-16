import { Sheet } from '../pkg/sheetlang.js';
import { library, modules, functions, environment, tokenize, context, complete } from './language.mjs';
import { expression, link, command } from './book.mjs';
import { copies, duplicate, saveCopy } from './forks.mjs';

const $ = (id) => document.getElementById(id);
function span(text, kind = '') {
  const node = document.createElement('span');
  node.textContent = text;
  if (kind) node.className = 'tok-' + kind;
  return node;
}
function paint(element, tokens) {
  element.replaceChildren(...tokens.map((t) => span(t.text, t.kind)));
}

function markPair(tokens, caret) {
  const pairs = { '(': ')', '[': ']' };
  const stack = [];
  for (const t of tokens) {
    if (t.text === '(' || t.text === '[') stack.push(t);
    if (t.text === ')' || t.text === ']') {
      const open = stack.pop();
      if (!open || pairs[open.text] !== t.text) t.kind = 'unknown';
      else if ([open.start, open.end, t.start, t.end].includes(caret)) open.kind = t.kind = 'pair';
    }
  }
}

// Keep the native single-line input for selection, accessibility, clipboard,
// caret scrolling and IME. Only its painted text is mirrored.
export function setupEditor({ bar, grid, focusGrid, stop, state, rebind }) {
  const syntax = $('syntax'),
    assist = $('assist'),
    dialog = $('stdlib');
  let marker = '',
    choice = 0,
    manual = false,
    dismissed = false,
    active = null;
  let linked = [];
  function cellFunction(name) {
    const { values, formulas } = state();
    const value = values[name] ?? formulas[name]?.slice(1);
    const params = value?.match(/^\(([^()]*)\)\s*=>/);
    if (!params) return;
    return {
      name,
      args: params[1]
        .split(',')
        .map((p) => p.trim())
        .filter(Boolean),
      description: value,
    };
  }
  function syncScroll() {
    syntax.scrollLeft = bar.scrollLeft;
  }
  function draw() {
    const s = bar.value,
      caret = bar.selectionStart;
    const editing = document.activeElement === bar && !bar.readOnly;
    if (marker !== s + '|' + caret) {
      manual = dismissed = false;
      choice = 0;
      marker = s + '|' + caret;
    }
    const info = context(s, caret, manual, cellFunction);
    if (editing && info.matches.length && info.word?.kind === 'unknown') info.word.kind = 'prefix';
    if (editing) markPair(info.tokens, caret);
    paint(syntax, info.tokens);
    syncScroll();
    for (const td of linked) td.removeAttribute('data-link');
    linked = [];
    active = null;
    assist.hidden = true;
    if (!s.startsWith('=') && !manual) return;
    for (const t of info.tokens)
      if (t.kind.startsWith('ref-')) {
        const id = t.text.toUpperCase().replaceAll('$', '');
        const td = grid.querySelector(`[data-id="${id}"]`);
        if (td) {
          td.dataset.link = t.kind.slice(4);
          linked.push(td);
        }
      }
    if (!editing || dismissed || bar.selectionEnd !== caret) return;
    const { matches, word, call } = info;
    const suggestion = matches[choice];
    const exact = word?.kind === 'fn' ? functions().get(word.text.toLowerCase()) : null;
    const entry = suggestion || exact || call?.fn;
    let unknown = info.tokens.find((t) => t.kind === 'unknown' && (t !== word || t.text.length > 1));
    const potentialParam = /\([\w,\s]*$/.test(s.slice(0, caret)) && !call;
    if (potentialParam && unknown === word) unknown = null;
    assist.replaceChildren();
    if (!suggestion && unknown) {
      assist.append(
        span(`Unknown: ${unknown.text}`, 'unknown'),
        span('Check ƒx Library or bind a parameter.'),
      );
    } else if (entry) {
      const sig = span(entry.name + '(', 'fn');
      entry.args.forEach((arg, i) => {
        if (i) sig.append(', ');
        sig.append(span(arg, entry === call?.fn && call.arg === i ? 'current' : ''));
      });
      sig.append(')');
      if (suggestion) {
        active = { matches, word, suggestion, call };
        assist.append(span('Tab ↹', 'tab'));
        if (matches.length > 1) assist.append(span(`↕ ${choice + 1}/${matches.length}`));
      }
      assist.append(sig, span(entry.description));
    } else if (s === '=' || manual) {
      assist.append(span('Ctrl Space · functions     (x) => … · lambda     @[x,y] · relative cell'));
    } else return;
    assist.hidden = false;
  }
  function insert(fn, range) {
    const { start, end, asValue } = range;
    const { value, caret } = complete(bar.value, start, end, fn, asValue);
    bar.focus();
    bar.value = value;
    bar.setSelectionRange(caret, caret);
    bar.dispatchEvent(new Event('input', { bubbles: true }));
    draw();
  }
  function range(info) {
    const caret = bar.selectionStart;
    const word = info.word;
    const replace = word && ['prefix', 'unknown', 'fn'].includes(word.kind) && caret === bar.selectionEnd;
    const arg = info.call?.fn.args[info.call.arg];
    return {
      start: replace ? word.start : caret,
      end: replace ? word.end : bar.selectionEnd,
      asValue: arg === 'f' || arg === 'g',
    };
  }
  function accept() {
    if (active) insert(active.suggestion, range(active));
  }
  function keydown(e) {
    if (e.isComposing || bar.readOnly) return false;
    if (e.ctrlKey && e.code === 'Space') {
      if (!bar.value) {
        bar.value = '=';
        bar.dispatchEvent(new Event('input'));
      }
      manual = true;
      dismissed = false;
      choice = 0;
      draw();
    } else if (active && ['ArrowDown', 'ArrowUp'].includes(e.key)) {
      choice = (choice + (e.key === 'ArrowDown' ? 1 : -1) + active.matches.length) % active.matches.length;
      draw();
    } else if (active && e.key === 'Tab' && !e.shiftKey) accept();
    else if (active && e.key === 'Escape') {
      dismissed = true;
      draw();
    } else if (
      e.key === ')' &&
      bar.selectionEnd === bar.selectionStart &&
      bar.value[bar.selectionStart] === ')'
    ) {
      const pos = bar.selectionStart + 1;
      bar.setSelectionRange(pos, pos);
      draw();
    } else return false;
    e.preventDefault();
    return true;
  }
  bar.addEventListener('input', draw);
  bar.addEventListener('scroll', syncScroll);
  bar.addEventListener('focus', draw);
  bar.addEventListener('blur', () => {
    manual = false;
    dismissed = false;
    draw();
  });
  document.addEventListener('selectionchange', () => {
    if (document.activeElement === bar) draw();
  });
  // Firefox dispatches selectionchange directly on text controls.
  bar.addEventListener('selectionchange', draw);
  assist.onpointerdown = (e) => {
    e.preventDefault();
    accept();
  };
  let draft, wasEditing;
  $('library').onpointerdown = (e) => e.preventDefault();
  $('library').onclick = () => browse();
  function browse(base) {
    stop();
    wasEditing = document.activeElement === bar;
    draft = wasEditing
      ? range(context(bar.value, bar.selectionStart))
      : { start: 0, end: bar.value.length };
    const here = context(bar.value, bar.selectionStart);
    const selected = here.call?.fn || functions().get(here.word?.text.toLowerCase());
    base ??= selected?.base ?? 'std';
    bindings = state().imports;
    showLibrary(base, base === selected?.base ? selected : null);
  }
  $('bind').onclick = () => {
    try {
      rebind(current, copy);
      wasEditing = false;
      dialog.close();
    } catch (e) {
      $('sampleValue').textContent = e.message || String(e);
    }
  };
  let last;
  function header() {
    if (last === state().imports) return;
    last = state().imports;
    environment(last);
    $('imports').replaceChildren(
      ...modules.map((base) => {
        const button = document.createElement('button');
        button.textContent = last[base]?.name ?? base;
        button.dataset.base = base;
        button.classList.toggle('custom', !!last[base]);
        button.title = `Inspect or replace ${base}`;
        button.onclick = () => browse(base);
        return button;
      }),
    );
  }
  dialog.onclose = () => {
    scratch.free();
    scratch = null;
    if (dialog.returnValue === 'insert') {
      if (column === 'B') {
        const source = definitions.get(selectedRow.row);
        const name = draft.start > 1 || bar.value.slice(draft.end).trim() ? `(${source})` : source;
        insert({ name }, { ...draft, asValue: true });
      } else insert(selectedRow, draft);
    } else if (wasEditing) bar.focus();
    else focusGrid();
  };
  return { draw, keydown, header, browse };
}

// The preview is an independent engine. Only Import changes the machine.
let scratch, selectedRow, examples, definitions, column, bindings, current, copy;
const primitives = {
  __int: 'Convert an integer or boolean to an integer; otherwise zero.',
  __push: 'Append one element to an array.',
  __fold: 'Visit values left to right. The last flag selects nested traversal.',
};
function preview(base, fork, selected, col = 'C', save = false) {
  const next = new Sheet();
  try {
    link(next, { ...bindings, [base]: fork });
    command(next, 'use ' + (fork?.name ?? base));
    if (save) saveCopy(fork);
  } catch (e) {
    next.free();
    throw e;
  }
  scratch?.free();
  scratch = next;
  current = base;
  copy = fork;
  const entries = [...library(base).values()];
  examples = new Map(entries.map((r) => [r.row, fork?.cells['C' + r.row] ?? r.example]));
  definitions = new Map(entries.map((r) => [r.row, fork?.cells['B' + r.row] ?? r.definition]));
  const menu = $('module');
  const list = copies();
  menu.replaceChildren(
    ...modules.flatMap((m) => [
      new Option(m + ' · built-in', m),
      ...list.filter((f) => f.base === m).map((f) => new Option(f.name, f.name)),
    ]),
  );
  const pinned = fork && !list.some((f) => JSON.stringify(f) === JSON.stringify(fork));
  if (pinned) menu.add(new Option(fork.name + ' · pinned', 'pinned'));
  menu.value = pinned ? 'pinned' : (fork?.name ?? base);
  $('test').title = pinned ? 'Duplicate this pinned version before editing.' : '';
  $('tabName').textContent = base;
  const deps = [...Sheet.library_source(base).matchAll(/^import (\w+)/gm)].map(
    ([, dep]) => bindings[dep]?.name ?? dep,
  );
  $('libMode').textContent =
    `Immediate · ${fork ? 'editable copy' : 'read-only'}${deps.length ? ' · import ' + deps.join(', ') : ''}`;
  $('search').value = '';
  render(
    entries.find((r) => r.name === selected?.name),
    col,
  );
}
$('module').onchange = () => {
  const name = $('module').value,
    fork = copies().find((x) => x.name === name);
  preview(fork?.base ?? name, fork);
};
$('duplicate').onclick = () => {
  try {
    preview(current, duplicate(current, copy), selectedRow, 'B');
    $('sample').select();
  } catch (e) {
    $('sampleValue').textContent = e.message || String(e);
  }
};
function choose(row, col = 'C') {
  selectedRow = row;
  column = col;
  for (const tr of $('functions').rows) {
    tr.classList.toggle('chosen', +tr.dataset.row === row?.row);
    tr.dataset.selected = column;
  }
  $('sample').disabled = !row;
  const pinned = $('module').value === 'pinned';
  $('sample').readOnly = !copy || pinned;
  $('test').disabled = !row || !copy || pinned;
  $('bind').disabled = JSON.stringify(bindings[current] ?? null) === JSON.stringify(copy ?? null);
  $('bind').textContent = 'Import ' + (copy?.name ?? current);
  $('insert').disabled = !row || $('formula').readOnly;
  $('insert').textContent = col === 'B' ? 'Insert definition' : row ? `Insert ${row.name}` : 'Insert';
  $('libInfo').textContent = pinned
    ? 'Older import. Select the saved version above or duplicate to edit.'
    : !copy
      ? 'Duplicate to edit B or C.'
      : col === 'B'
        ? 'Save updates examples. Import rewinds the machine.'
        : (row?.description ?? 'No matching function');
  $('sampleId').textContent = row ? col + row.row : '—';
  $('sample').value = row ? '=' + (col === 'B' ? definitions : examples).get(row.row) : '';
  $('sampleValue').textContent = row ? '→ ' + scratch.get_value(col + row.row) : 'No matching function';
}
function render(selected, col = 'C') {
  const q = $('search').value.trim().toLowerCase();
  const rows = [...library(current).values()].filter((r) =>
    (r.name + ' ' + r.description).toLowerCase().includes(q),
  );
  const body = $('functions');
  body.replaceChildren();
  for (const row of rows) {
    const tr = body.insertRow();
    tr.dataset.row = row.row;
    const th = document.createElement('th');
    th.textContent = row.row;
    tr.append(th);
    const btn = document.createElement('button');
    btn.textContent = row.signature;
    tr.insertCell().append(btn);
    const def = tr.insertCell();
    paint(def, tokenize(definitions.get(row.row)));
    for (const link of def.querySelectorAll('.tok-fn')) {
      const name = link.textContent,
        target = functions().get(name.toLowerCase());
      if (!target) {
        link.title = primitives[name] || '';
        continue;
      }
      link.title = `View ${name} · ${target.base}.B${target.row}`;
      link.classList.add('jump');
      link.onclick = (e) => {
        e.stopPropagation();
        $('search').value = '';
        preview(target.base, target.base === current ? copy : bindings[target.base], target, 'B');
        body.querySelector('.chosen').scrollIntoView({ block: 'center' });
      };
    }
    const sample = tr.insertCell();
    paint(sample, tokenize(examples.get(row.row)));
    sample.append(span(' → ' + scratch.get_value('C' + row.row), 'result'));
    tr.insertCell().textContent = row.description;
    tr.onclick = (e) => choose(row, def.contains(e.target) ? 'B' : 'C');
  }
  choose(rows.includes(selected) ? selected : rows[0], col);
}
function showLibrary(base, selected) {
  preview(base, bindings[base], selected);
  const dialog = $('stdlib');
  dialog.returnValue = '';
  dialog.showModal();
  $('search').focus();
  $('functions').querySelector('.chosen')?.scrollIntoView({ block: 'center' });
}
$('search').oninput = () => render();
$('search').onkeydown = (e) => {
  if (e.key === 'Enter' && selectedRow) $('sample').select();
};
$('test').onclick = () => {
  const s = $('sample').value.trim().replace(/^=/, '');
  try {
    const id = column + selectedRow.row;
    const fork = { ...copy, cells: { ...copy.cells, [id]: expression(s, library(current).size) } };
    preview(current, fork, selectedRow, column, true);
  } catch (e) {
    $('sampleValue').textContent = e.message || String(e);
  }
};
$('sample').onkeydown = (e) => {
  if (e.key === 'Enter') $('test').click();
};
$('sample').oninput = () => {
  $('bind').disabled = true;
  $('sampleValue').textContent = 'Unsaved · Enter to save this cell';
};
$('insert').onclick = () => $('stdlib').close('insert');
$('closeLib').onclick = () => $('stdlib').close();
