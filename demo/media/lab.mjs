import init, { Sheet } from '../pkg/sheetlang.js';
import { command, expression, link } from '../puzzles/book.mjs';
import { modules } from '../puzzles/language.mjs';
import { copies } from '../puzzles/forks.mjs';
import { devices, width } from './devices.mjs';
import { unpack, display } from './display.mjs';

const $ = (id) => document.getElementById(id);
const presets = [
  [
    'camera()',
    'mic()',
    'level(A2)',
    'A1[12][16]',
    'display(A1,[-2,-1,0,-1,1,1,0,1,2],2,A3)',
    'chime(120+A4,A2)',
  ],
  [
    'camera()',
    'gate(24,mic())',
    'peak(A2)',
    '64+A3',
    'display(threshold(A4,A1),[0,0,0,0,1,0,0,0,0],1,0)',
    'speaker(110+A4*2,A3)',
  ],
  ['camera()', 'mic()', 'level(A2)', 'mean(A1[8])', 'glow(negative(A1))', 'speaker(220+A4,A3)'],
  [
    'camera()',
    'mic()',
    '(A3*3+level(A2))/4',
    'A1[12][16]',
    'display(A1,[0,-1,0,-1,4,-1,0,-1,0],1,A3*3)',
    'speaker(110+A3*4,A4/3)',
  ],
  [
    'camera()',
    'mic()',
    'mod(A3+1,24)',
    'level(A2)',
    'display(scanline(A1,A3),[0,0,0,0,1,0,0,0,0],1,0)',
    'speaker(pentatonic(mean(A1[A3])),20+A4)',
  ],
];
const ids = ['A1', 'A2', 'A3', 'A4', 'B1', 'B2'];
const draw = display($('screen')),
  io = devices((text) => ($('permission').textContent = text));
let sheet,
  t = 0,
  playing = true,
  patch,
  mode;
const forks = copies();
for (const base of modules) {
  const select = document.createElement('select');
  select.id = base;
  select.setAttribute('aria-label', 'Import ' + base);
  select.add(new Option(base, base));
  for (const f of forks.filter((x) => x.base === base)) select.add(new Option(f.name, f.name));
  select.onchange = () => mount(patch);
  $('imports').append(select);
}
function mount(formulas) {
  const next = new Sheet();
  try {
    link(
      next,
      Object.fromEntries(modules.map((base) => [base, forks.find((f) => f.name === $(base).value)])),
    );
    command(next, 'A3 := 0');
    ids.forEach((id, i) => next.set_formula(id, expression(formulas[i], 40)));
    command(next, 'mode ' + $('mode').value);
  } catch (e) {
    next.free();
    $('status').textContent = String(e);
    return;
  }
  sheet?.free();
  sheet = next;
  patch = [...formulas];
  mode = $('mode').value;
  ids.forEach((id, i) => ($(id).value = '=' + patch[i]));
  t = 0;
  frame();
}
function reset() {
  const i = $('preset').selectedIndex;
  $('mode').value = i >= 3 ? 'temporal' : 'immediate';
  mount(presets[i]);
}
function waveform(samples) {
  const ctx = $('wave').getContext('2d');
  ctx.clearRect(0, 0, 480, 65);
  ctx.strokeStyle = '#87f4cf';
  ctx.lineWidth = 2;
  ctx.beginPath();
  samples.forEach((v, i) => ctx.lineTo((i * 480) / 63, 32 - v / 4));
  ctx.stroke();
}
function frame() {
  if (!sheet) return;
  try {
    const { luma, samples } = io.read(t / 10);
    waveform(samples);
    sheet.media_frame(width, luma, samples);
    if (mode === 'temporal') sheet.tick();
    $('time').textContent = 't=' + ++t;
    const errors = [];
    for (const id of ids) {
      const v = sheet.get_value(id),
        out = $('v' + id);
      out.title = v.slice(0, 400);
      out.textContent = v.slice(0, 45);
      if (v.startsWith('#ERR')) errors.push(`${id}: ${v}`);
    }
    if (errors.length) throw Error(errors.join(' · '));
    const image = unpack(JSON.parse(sheet.get_value('B1')));
    $('engine').textContent = `${image.w} × ${image.h} · ${draw(image)}`;
    $('vB1').textContent = '→ display';
    const sound = JSON.parse(sheet.get_value('B2'));
    if (!Array.isArray(sound) || sound.length !== 2 || !sound.every(Number.isInteger))
      throw Error('B2 needs speaker(hz,gain).');
    const [hz, gain] = sound;
    $('tone').textContent = `${hz} Hz · ${gain}%`;
    io.play(hz, gain);
    $('status').textContent = '';
  } catch (e) {
    io.play(440, 0);
    $('tone').textContent = 'Muted';
    $('status').textContent =
      mode === 'temporal' && t < 5
        ? 'Filling delay lines…'
        : e instanceof SyntaxError
          ? 'Waiting for B1 and B2. Use a display and speaker formula.'
          : String(e);
  }
}
for (const [i, id] of ids.entries()) {
  const label = document.createElement('label'),
    input = document.createElement('input'),
    output = document.createElement('output');
  input.id = id;
  input.spellcheck = false;
  input.autocomplete = 'off';
  input.setAttribute('aria-label', id + ' formula');
  output.id = 'v' + id;
  input.onkeydown = (e) => {
    if (e.key === 'Escape') {
      input.value = '=' + patch[i];
      input.setCustomValidity('');
    }
    if (e.key === 'Enter') input.blur();
  };
  input.oninput = () => input.setCustomValidity('');
  input.onchange = () => {
    const source = input.value.trim().replace(/^=/, '');
    try {
      sheet.set_formula(id, expression(source, 40));
      patch[i] = source;
      input.value = '=' + source;
      if (!playing && mode === 'immediate') frame();
    } catch (e) {
      input.setCustomValidity(String(e).slice(0, 130));
      input.reportValidity();
    }
  };
  label.append(id, input, output);
  $('cells').append(label);
}
function pause(value) {
  playing = !value;
  $('run').textContent = playing ? 'Pause' : 'Run';
  if (!playing) io.play(440, 0);
}
$('run').onclick = () => pause(playing);
$('stop').onclick = () => {
  pause(true);
  io.shutdown();
};
$('step').onclick = () => {
  pause(true);
  frame();
};
$('preset').onchange = $('reset').onclick = reset;
$('mode').onchange = () => mount(patch);
await init();
reset();
setInterval(() => {
  if (playing && !document.hidden) frame();
}, 100);
