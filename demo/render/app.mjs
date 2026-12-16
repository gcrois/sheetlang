import init from '../pkg/sheetlang.js';
import { program } from './program.mjs';
import { examples, buildSheet } from './examples.mjs';

const $ = (id) => document.getElementById(id);
const page = new URLSearchParams(location.search).get('demo');
const demo = Object.hasOwn(examples, page) ? examples[page] : examples.html;
const buttons = new Map();
let sheet, selected, drafts;

for (const [id, example] of Object.entries(examples)) {
  const a = document.createElement('a');
  a.href = '?demo=' + id;
  a.textContent = example.label;
  if (example === demo) a.setAttribute('aria-current', 'page');
  document.querySelector('nav').append(a);
}
document.title = `${demo.label} · SheetLang render`;
$('title').textContent = demo.title;
$('description').textContent = demo.description;

function select(id) {
  selected = id;
  $('source').value = drafts[id];
  $('label').textContent = `${id} · ${demo.cells[id][0]} · ${id.startsWith('B') ? 'string' : 'formula'}`;
  for (const [key, button] of buttons) button.setAttribute('aria-pressed', key === id);
}
for (const [id, [name]] of Object.entries(demo.cells)) {
  const button = document.createElement('button');
  button.textContent = `${id} ${name}`;
  button.onclick = () => select(id);
  $('tabs').append(button);
  buttons.set(id, button);
}

function draw() {
  const value = sheet.get_value('D1');
  $('reading').textContent = $('input').value;
  $('result').textContent = sheet.get_value('E1');
  const spec = sheet.cell_renderer('D1');
  program($('preview'), spec, value);
  $('status').textContent = spec ? '' : `D1 has no custom renderer: ${value}`;
}
function apply() {
  let next;
  try {
    next = buildSheet($('input').value, drafts);
  } catch (e) {
    $('status').textContent = e.message;
    return;
  }
  sheet?.free();
  sheet = next;
  $('formula').textContent = '=' + drafts.D1.replace(/^=/, '');
  draw();
}
function reset() {
  drafts = Object.fromEntries(Object.entries(demo.cells).map(([id, [, text]]) => [id, text]));
  $('input').value = demo.value;
  select(demo.focus);
  apply();
}
try {
  await init();
  reset();
  $('input').oninput = () => {
    sheet.set_formula('A1', $('input').value);
    draw();
  };
  $('source').oninput = () => {
    drafts[selected] = $('source').value;
  };
  $('source').onkeydown = (e) => {
    if ((e.ctrlKey || e.metaKey) && e.key === 'Enter') {
      e.preventDefault();
      apply();
    }
  };
  $('apply').onclick = apply;
  $('reset').onclick = reset;
} catch (e) {
  $('status').textContent = String(e);
}
