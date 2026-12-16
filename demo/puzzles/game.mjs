import init from '../pkg/sheetlang.js';
import { clipboard } from './controls.mjs';
import { setupEditor } from './editor.mjs';
import { missions } from './missions.mjs';
import { lesson } from './lesson.mjs';
import { sheets } from './live.mjs';
import { ports } from './ports.mjs';
import { paint, frame, expandMesh } from './render.mjs';
import { Book, addr, cols, initial, integer, point, shift } from './book.mjs';

const $ = (id) => document.getElementById(id);
const grid = $('grid'),
  bar = $('formula'),
  box = $('address'),
  nav = document.querySelector('nav');
const editor = setupEditor({
  bar,
  grid,
  focusGrid,
  stop,
  state: () => book.state,
  rebind(base, copy) {
    if (!commit()) throw Error('Finish your worksheet edit first.');
    const previous = book.record;
    book.rebind(base, copy);
    remember(previous);
    refresh();
    say(`Imported ${copy?.name ?? base} · back at beat zero.`);
  },
});
const handle = document.createElement('b');
handle.id = 'handle';
handle.title = 'Drag to fill · double-click to fill down';
const requested = new URLSearchParams(location.search).get('sheet');
const live = Object.hasOwn(sheets, requested) ? requested : null;
const key = live ? 'night-shift:live:1:' : 'night-shift:machines:1:';
let devices;
let index,
  mission,
  book,
  cells,
  history,
  anchor,
  end,
  drag,
  timer,
  dirty = false;
let solved = new Set();
const say = (msg) => ($('status').textContent = msg);
function load(id, fallback) {
  try {
    return JSON.parse(localStorage.getItem(key + id)) ?? fallback;
  } catch {
    return fallback;
  }
}
function save() {
  try {
    localStorage.setItem(key + index, JSON.stringify(book.record));
    if (live) return;
    localStorage.setItem(key + 'current', index);
    localStorage.setItem(key + 'solved', JSON.stringify([...solved]));
  } catch {
    $('save').textContent = 'Not saved';
  }
}
function progress() {
  [...nav.children].forEach((btn, i) => {
    btn.classList.toggle('done', solved.has(i));
    btn.setAttribute('aria-current', i === index);
    btn.textContent = solved.has(i) ? '✓' : i + 1;
  });
  $('score').textContent = `${solved.size} / ${missions.length} solved`;
  $('next').hidden = !solved.has(index) || solved.size === missions.length;
  $('next').textContent = 'Next puzzle →';
}
function coach() {
  document.querySelector('.tools .cue')?.classList.remove('cue');
  const tip = mission.success ? lesson(book) : null;
  $('practice').hidden = !tip?.action || !!timer;
  if (!tip) return;
  if ($('guide').textContent !== tip.text) $('guide').textContent = tip.text;
  if (tip.action) $('practice').textContent = tip.action;
  if (!timer && tip.cue) $(tip.cue).classList.add('cue');
}
function monitor() {
  const { beats, tick } = book.state;
  $('step').disabled = book.complete;
  $('rewind').disabled = tick === 0;
  $('run').textContent = timer ? 'Ⅱ Pause' : book.complete ? '▶ Retry' : '▶ Run';
  if (live) return;
  coach();
  const last = beats.at(-1);
  const miss = beats.findIndex((b) => b.miss);
  const describe = (b) => `${b.id}: ${b.actual} · target ${b.expected}`;
  if (book.won && !solved.has(index)) {
    solved.add(index);
    progress();
  }
  [...$('beats').children].forEach((dot, i) => {
    const beat = beats[i];
    dot.className = !beat ? '' : beat.miss ? 'wrong' : beat.id ? 'match' : 'warm';
    dot.disabled = !beat;
    dot.title =
      `Beat ${i + 1}` +
      (beat ? ': ' + (beat.id ? describe(beat) : 'Warm-up') + ' · Click to return to this beat' : '');
    dot.setAttribute('aria-label', dot.title);
  });
  $('scoreline').textContent = `${tick} / ${mission.ticks} beats`;
  $('probe').textContent = last ? (last.id ? describe(last) : 'Warming up…') : 'Run to test every beat.';
  $('result').className = miss < 0 ? 'ok' : '';
  $('result').textContent =
    miss >= 0
      ? `First miss · t=${miss + 1} · ${describe(beats[miss])}`
      : book.won
        ? solved.size === missions.length
          ? 'All repaired. Sunrise!'
          : 'Signal locked ✓'
        : solved.has(index)
          ? 'Previously solved ✓'
          : '';
}
function open(i) {
  stop();
  if (book && !commit()) return;
  book?.sheet.free();
  index = i;
  mission = live ? sheets[i] : missions[i];
  if (location.hash === '#ghost' && !mission.module)
    window.history.replaceState(null, '', location.pathname + location.search);
  history = [];
  drag = null;
  try {
    book = new Book(mission, load(i, initial(mission)));
  } catch {
    book = new Book(mission);
  }
  for (const k of ['title', 'task', 'guide', 'hint']) $(k).textContent = mission[k];
  $('number').textContent = mission.number ?? `PUZZLE ${String(i + 1).padStart(2, '0')} / ${missions.length}`;
  if (!live) {
    $('moon').setAttribute('cx', 65 + 13 * i);
    $('moon').setAttribute('cy', 40 - 20 * Math.sin(i / 3));
    progress();
  }
  say('');
  $('port').textContent = mission.module
    ? '↗ Open ' + mission.module + ' · mono'
    : `${mission.start} · ${mission.ports[mission.start]}`;
  $('beats').replaceChildren(
    ...mission.trace.map((_, i) => {
      const btn = document.createElement('button');
      btn.onclick = () => {
        stop();
        remember();
        book.seek(i + 1);
        refresh();
        focusGrid();
        say('Returned to beat ' + (i + 1) + '. Undo restores the previous run.');
      };
      return btn;
    }),
  );
  document.querySelector('details').open = false;
  document.querySelector('aside').scrollTop = 0;
  const table = grid.querySelector('table');
  table.innerHTML =
    '<thead><tr><th></th>' + [...cols].map((c) => `<th>${c}</th>`).join('') + '</tr></thead><tbody></tbody>';
  cells = {};
  for (let y = 0; y < book.rows; y++) {
    const row = table.tBodies[0].insertRow();
    row.insertAdjacentHTML('afterbegin', `<th>${y + 1}</th>`);
    for (let x = 0; x < cols.length; x++) {
      const id = addr(x, y),
        td = (cells[id] = row.insertCell());
      td.dataset.id = id;
      td.append(document.createElement('span'));
      const label = mission.labels?.[y]?.[x];
      if (label) td.dataset.label = label;
      if (book.locked.has(id)) {
        td.classList.add('locked');
        td.setAttribute('aria-readonly', 'true');
      }
      if (mission.ports[id]) td.classList.add('socket');
    }
  }
  grid.scrollTo(0, 0);
  anchor = end = point(mission.start);
  refresh();
  focusGrid();
}
function rect(a = anchor, b = end) {
  return [Math.min(a[0], b[0]), Math.min(a[1], b[1]), Math.max(a[0], b[0]), Math.max(a[1], b[1])];
}
function each([x, y, r, b], fn) {
  for (let j = y; j <= b; j++) for (let i = x; i <= r; i++) fn(addr(i, j), i, j);
}
function name([x, y, r, b]) {
  return addr(x, y) + (r === x && y === b ? '' : ':' + addr(r, b));
}
function clamp([x, y]) {
  return [Math.max(0, Math.min(x, cols.length - 1)), Math.max(0, Math.min(y, book.rows - 1))];
}
const active = () => addr(...anchor);
function focusGrid() {
  grid.focus({ preventScroll: true });
}
function select(a, b = a, reveal = true) {
  anchor = clamp(a);
  end = clamp(b);
  say('');
  selection();
  if (reveal) cells[addr(...end)].scrollIntoView({ block: 'nearest', inline: 'nearest' });
  focusGrid();
}
function readout() {
  const id = active(),
    td = cells[id];
  const value = book.state.values[id] ?? (book.state.formulas[id] ? 'pending next beat' : 'blank');
  $('value').textContent = `${id} · ${value}`;
  $('expand').hidden = !td.querySelector('canvas.mesh');
  if (!live) return;
  const source = td.querySelector('canvas');
  const preview = $('inspect').querySelector('canvas');
  preview.hidden = !source;
  if (source) {
    const ctx = preview.getContext('2d');
    const scale = Math.min(preview.width / source.width, preview.height / source.height);
    const w = source.width * scale,
      h = source.height * scale;
    ctx.clearRect(0, 0, preview.width, preview.height);
    ctx.drawImage(source, (preview.width - w) / 2, (preview.height - h) / 2, w, h);
  }
  $('inspectName').textContent = `${id} · ${td.dataset.label ?? 'Workspace'}`;
  $('inspectValue').textContent = value;
  $('full').disabled = !value.endsWith(' RGBA');
}
function selection(valuesOnly = false) {
  if (!valuesOnly)
    grid
      .querySelectorAll('.sel,.active,.on,.ref')
      .forEach((el) => el.classList.remove('sel', 'active', 'on', 'ref'));
  const area = rect(),
    [x, y, r, b] = area;
  let count = 0,
    total = 0n,
    rules = 0,
    locked = 0;
  each(area, (id, i, j) => {
    const td = cells[id],
      v = book.state.values[id];
    if (!valuesOnly) {
      td.classList.add('sel');
      if (j === y) grid.querySelector('thead tr').cells[i + 1].classList.add('on');
      if (i === x) td.parentNode.cells[0].classList.add('on');
    }
    if (integer.test(v)) {
      count++;
      total += BigInt(v);
    }
    if (book.state.formulas[id]) rules++;
    if (book.locked.has(id)) locked++;
  });
  if (!valuesOnly) {
    const id = active();
    cells[id].classList.add('active');
    const corner = cells[addr(r, b)];
    if (locked) handle.remove();
    else if (handle.parentNode !== corner) corner.append(handle);
    box.value = name(area);
    if (!dirty) bar.value = book.raw(id);
    bar.readOnly = !!locked;
    editor.draw();
    $('enter').disabled = !!locked;
    $('kind').textContent = locked ? '▣ Protected' : mission.ports[id] ? '◆ Socket' : 'Workspace';
  }
  readout();
  $('info').textContent =
    x !== r || y !== b
      ? `${(r - x + 1) * (b - y + 1)} cells · ${locked} protected · Sum ${total}`
      : locked
        ? 'Inspect or copy · only the clock can update this cell'
        : live
          ? 'All cells editable · Changes apply on the next beat'
          : 'Gold: patch here · Blue: protected · White: workspace';
  $('freeze').hidden = !!locked || !rules || count !== (r - x + 1) * (b - y + 1);
}
function refresh(persist = true) {
  editor.header();
  const { values, formulas, tick } = book.state;
  const target = mission.trace[tick - 1] ?? {};
  for (const [id, td] of Object.entries(cells)) {
    if (live && !persist && !formulas[id]) continue;
    const v = values[id] ?? (formulas[id] ? '·' : '');
    if (td.firstChild.textContent !== v) td.firstChild.textContent = v;
    paint(td, book.sheet, id, v, formulas[id]);
    td.classList.toggle('rule', !!formulas[id]);
    td.classList.toggle('err', v.startsWith('#ERR'));
    td.classList.toggle(
      'lit',
      mission.field
        ? mission.field.includes(id) && v === '1'
        : integer.test(v) && v !== '0' && book.locked.has(id),
    );
    td.classList.toggle('function', v.includes('=>'));
    td.classList.toggle('miss', id in target && v !== String(target[id]));
    td.title =
      (book.locked.has(id) ? 'Protected · ' : '') +
      (formulas[id] ? `${formulas[id]} → ${v}` : v) +
      (id in target ? ` · target ${target[id]}` : '');
  }
  monitor();
  $('undo').disabled = !history.length;
  $('time').textContent = `t=${tick}`;
  selection(live && !persist);
  if (persist) save();
}
function remember(state = book.record) {
  history.push({ state, anchor, end });
  if (history.length > 60) history.shift();
}
function apply(entries) {
  if (!live) stop();
  const prev = book.record;
  try {
    book.edit(entries);
  } catch (e) {
    say(e.message || String(e));
    return false;
  }
  remember(prev);
  dirty = false;
  refresh();
  say('');
  return true;
}
function commit() {
  if (!dirty) return true;
  const entries = [],
    [x, y] = rect();
  try {
    each(rect(), (id, i, j) => entries.push([id, shift(bar.value.trim(), i - x, j - y)]));
    if (apply(entries)) return true;
  } catch (e) {
    say(e.message);
  }
  bar.focus();
  return false;
}
function cancel() {
  dirty = false;
  say('');
  if (!live) coach();
  selection();
  focusGrid();
}
function move(dx, dy, extend = false) {
  const [x, y] = extend ? end : anchor,
    p = [x + dx, y + dy];
  if (extend) select(anchor, p);
  else select(p);
}
function edit(text) {
  if (bar.readOnly) return say('Protected selection. Patch the gold socket or use white cells.');
  if (!live) stop();
  bar.focus();
  if (text !== undefined) {
    bar.value = text;
    dirty = true;
  }
  bar.setSelectionRange(bar.value.length, bar.value.length);
  editor.draw();
}
bar.oninput = () => {
  dirty = true;
  say('');
};
bar.onfocus = () => {
  if (!live) stop();
};
bar.onkeydown = (e) => {
  if (editor.keydown(e)) return;
  if (e.key === 'Escape') {
    e.preventDefault();
    cancel();
  }
  if (e.key === 'Enter' || e.key === 'Tab') {
    e.preventDefault();
    if (!commit()) return;
    if (e.metaKey || e.ctrlKey || active() !== addr(...end) || (e.key === 'Enter' && mission.ports[active()]))
      return focusGrid();
    const n = e.shiftKey ? -1 : 1;
    if (e.key === 'Tab') move(n, 0);
    else move(0, n);
  }
};
box.onfocus = () => box.select();
box.onblur = () => {
  box.value = name(rect());
};
box.onkeydown = (e) => {
  if (e.key === 'Escape') cancel();
  if (e.key !== 'Enter') return;
  try {
    const [a, b = a, ...rest] = box.value.trim().split(':').map(point);
    if (rest.length || Math.max(a[1], b[1]) >= book.rows) throw Error(`Select within A1:L${book.rows}.`);
    select(a, b, false);
    cells[active()].scrollIntoView({ block: 'nearest', inline: 'nearest' });
  } catch (err) {
    say(err.message);
  }
};
$('enter').onclick = () => {
  if (commit()) focusGrid();
};

// Dragging while an operand is expected writes a reference into the editor,
// not into the selected cells. A completed expression commits on click-away.
function wantsRef() {
  return (
    !bar.readOnly &&
    document.activeElement === bar &&
    bar.value.startsWith('=') &&
    /(?:[=(+\-*/<>!&|,:]|\b(?:if|then|else))\s*$/i.test(bar.value.slice(0, bar.selectionStart))
  );
}
let blocked = false;
document.addEventListener(
  'pointerdown',
  (e) => {
    blocked = false;
    if (
      $('stdlib').open ||
      e.target.closest('#library,#assist,#devices,#still') ||
      e.target === bar ||
      (e.target.closest('#grid td') && wantsRef())
    )
      return;
    if (dirty && !commit()) {
      blocked = true;
      e.preventDefault();
      e.stopPropagation();
    }
  },
  true,
);
document.addEventListener(
  'click',
  (e) => {
    if (blocked && e.detail) {
      e.preventDefault();
      e.stopPropagation();
      bar.focus();
    }
  },
  true,
);
grid.onpointerdown = (e) => {
  const id = e.target.closest('td')?.dataset.id;
  if (!id || e.button !== 0) return;
  e.preventDefault();
  const p = point(id);
  if (wantsRef()) {
    drag = {
      type: 'ref',
      start: p,
      left: bar.value.slice(0, bar.selectionStart),
      right: bar.value.slice(bar.selectionEnd),
    };
    preview(p);
  } else if (e.target === handle) {
    drag = { type: 'fill', start: p };
  } else {
    if (e.shiftKey) select(anchor, p, false);
    else select(p, p, false);
    if (e.pointerType !== 'touch') drag = { type: 'select', start: p };
  }
};
function preview(p) {
  if (drag.last?.join() === p.join()) return;
  drag.last = p;
  if (drag.type === 'select') return select(anchor, p, false);
  let area = rect(drag.start, p);
  if (drag.type === 'fill') {
    const [x, y, r, b] = rect();
    area = p[0] - r > p[1] - b ? [x, y, Math.max(p[0], r), b] : [x, y, r, Math.max(p[1], b)];
    drag.area = area;
  } else {
    const prefix = drag.left + name(area);
    bar.value = prefix + drag.right;
    bar.setSelectionRange(prefix.length, prefix.length);
    editor.draw();
    dirty = true;
  }
  grid.querySelectorAll('.ref').forEach((td) => td.classList.remove('ref'));
  each(area, (id) => cells[id].classList.add('ref'));
}
function track() {
  if (!drag?.mouse) return;
  const { left, right, top, bottom } = grid.getBoundingClientRect(),
    [x, y] = drag.mouse;
  const dx = x < left + 44 ? -26 : x > right - 8 ? 26 : 0,
    dy = y < top + 30 ? -30 : y > bottom - 8 ? 30 : 0;
  const td = document
    .elementFromPoint(
      Math.min(right - 18, Math.max(left + 48, x)),
      Math.min(bottom - 18, Math.max(top + 34, y)),
    )
    ?.closest('td');
  if (td) preview(point(td.dataset.id));
  if (dx || dy) {
    grid.scrollBy(dx, dy);
    drag.frame = requestAnimationFrame(track);
  }
}
window.addEventListener('pointermove', (e) => {
  if (!drag) return;
  drag.mouse = [e.clientX, e.clientY];
  cancelAnimationFrame(drag.frame);
  track();
});
window.addEventListener('pointerup', () => {
  if (!drag) return;
  const { area } = drag;
  drag = null;
  if (area) fill(area);
  selection();
});
window.addEventListener('pointercancel', () => {
  drag = null;
  selection();
});
grid.ondblclick = (e) => {
  if (e.target === handle) {
    const [x, y, r, b] = rect();
    let last = b;
    const side = x ? x - 1 : r + 1;
    while (last + 1 < book.rows && book.raw(addr(side, last + 1)) !== '') last++;
    if (last > b) fill([x, y, r, last]);
    else say('No adjacent data below. Drag the corner or enter a range in the address box.');
  } else if (e.target.closest('td') && !dirty) edit();
};
function fill(area, source = rect()) {
  const [x, y, r, b] = source,
    entries = [];
  const first = book.raw(addr(x, y)),
    last = book.raw(addr(r, b));
  const series =
    integer.test(first) &&
    integer.test(last) &&
    ((r === x && b === y + 1 && area[2] === r) || (b === y && r === x + 1 && area[3] === b));
  try {
    each(area, (id, i, j) => {
      if (i <= r && j <= b) return;
      const u = x + ((i - x) % (r - x + 1)),
        v = y + ((j - y) % (b - y + 1));
      const text = series
        ? String(BigInt(first) + BigInt(i - x + j - y) * (BigInt(last) - BigInt(first)))
        : shift(book.raw(addr(u, v)), i - u, j - v);
      entries.push([id, text]);
    });
    if (entries.length && apply(entries)) select([x, y], [area[2], area[3]], false);
  } catch (e) {
    say(e.message);
  }
}

clipboard(grid, () => ({
  book,
  area: rect(),
  say,
  paste(entries, a, b) {
    if (apply(entries)) select(a, b, false);
  },
}));
const arrows = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] };
grid.onkeydown = (e) => {
  const k = e.key,
    mod = e.metaKey || e.ctrlKey;
  if (mod) {
    if (e.ctrlKey && e.code === 'Space' && !bar.readOnly) {
      edit();
      editor.keydown(e);
      return;
    }
    if (['c', 'v'].includes(k.toLowerCase())) return;
    if (k.toLowerCase() === 'z') $('undo').click();
    else if (k.toLowerCase() === 'd') {
      const [x, y, r] = rect();
      fill(rect(), [x, y, r, y]);
    } else if (k.toLowerCase() === 'l' && e.shiftKey) box.focus();
    else if (arrows[k]) {
      const [dx, dy] = arrows[k],
        p = clamp([end[0] + dx * cols.length, end[1] + dy * book.rows]);
      select(e.shiftKey ? anchor : p, p);
    } else return;
  } else if (arrows[k]) move(...arrows[k], e.shiftKey);
  else if (k === 'Enter' || k === 'Tab') {
    const n = e.shiftKey ? -1 : 1;
    move(k === 'Tab' ? n : 0, k === 'Enter' ? n : 0);
  } else if (k === 'Delete' || k === 'Backspace') {
    const entries = [];
    each(rect(), (id) => entries.push([id, '']));
    apply(entries);
  } else if (k === 'F2') edit();
  else if (k === 'Escape') select(anchor);
  else if (k === ' ') $('run').click();
  else if (k === '.') $('step').click();
  else if (k.toLowerCase() === 'r') $('rewind').click();
  else if (k.length === 1 && !e.altKey) edit(k);
  else return;
  e.preventDefault();
};
function stop() {
  timer?.();
  timer = null;
  devices?.mute();
  $('run').textContent = book?.complete ? '▶ Retry' : '▶ Run';
  if (book && !live) coach();
}
$('undo').onclick = () => {
  stop();
  const prev = history.pop();
  if (!prev) return;
  book.restore(prev.state);
  select(prev.anchor, prev.end, false);
  refresh();
};
$('reset').onclick = () => {
  stop();
  remember();
  book.restore(initial(mission));
  select(point(mission.start));
  refresh();
};
$('port').onclick = () => (mission.module ? editor.browse(mission.module) : select(point(mission.start)));
$('practice').onclick = () => {
  const id = mission.start;
  select(point(id));
  if (mission.starter && !book.raw(id)) {
    apply([[id, mission.starter]]);
    return;
  }
  if (book.state.formulas[id]) return edit();
  edit('=');
  $('guide').textContent = 'Click the cell immediately left of D3, or type its address after the =. Press Enter or ✓ to save the rule.';
};
$('speed').onchange = () => {
  if (timer) {
    stop();
    $('run').click();
  } else focusGrid();
};
$('rewind').onclick = () => {
  stop();
  if (!live) remember();
  book.rewind();
  select(point(mission.start));
  refresh();
};
function advance() {
  try {
    devices?.feed(book.sheet, book.state.tick);
    book.advance();
    devices?.listen(book.sheet);
    const demonstrating = mission.starter && book.raw(mission.start) === mission.starter;
    if (book.complete || (demonstrating && book.state.beats.findIndex(b => b.miss) === book.state.tick - 1)) stop();
    refresh(!live);
  } catch (error) {
    stop();
    say(error.message || String(error));
  }
}
$('step').onclick = () => {
  stop();
  if (!live) remember();
  say('');
  advance();
  focusGrid();
};
function run() {
  if (timer) return;
  if (!live) remember();
  if (book.complete) book.rewind();
  say('');
  if (!live) {
    const id = setInterval(advance, Number($('speed').value));
    timer = () => clearInterval(id);
  } else if (devices.interval) {
    // Audio blocks have a fractional duration; don't accumulate timer rounding or redraw time.
    const period = devices.interval;
    let next = performance.now() + period;
    function pump() {
      if (!devices.externalClock) advance();
      if (!timer) return;
      const now = performance.now();
      next = Math.max(now, next + period);
      id = setTimeout(pump, next - now);
    }
    let id = setTimeout(pump, period);
    timer = () => clearTimeout(id);
  } else {
    function animate() {
      advance();
      if (timer) id = requestAnimationFrame(animate);
    }
    let id = requestAnimationFrame(animate);
    timer = () => cancelAnimationFrame(id);
  }
  if (live) monitor();
  else refresh();
}
$('run').onclick = () => {
  focusGrid();
  if (timer) stop();
  else run();
};
$('expand').onclick = () => expandMesh(cells[active()].querySelector('canvas'));
$('help').onclick = () => {
  stop();
  document.querySelector('dialog').showModal();
};
document.querySelector('dialog').onclose = focusGrid;
$('freeze').onclick = () => {
  const entries = [];
  each(rect(), (id) => entries.push([id, book.state.values[id]]));
  if (apply(entries)) focusGrid();
};
$('next').onclick = () => {
  let i = index;
  do {
    i = (i + 1) % missions.length;
  } while (solved.has(i) && i !== index);
  open(i);
};
function openLive() {
  document.body.dataset.sheet = live;
  document.title = `${sheets[live].title} · SheetLang`;
  document.querySelector('header strong').textContent = 'Live sheets';
  $('switch').href = './';
  $('switch').textContent = 'Puzzles ↗';
  nav.setAttribute('aria-label', 'Live sheets');
  for (const [id, sheet] of Object.entries(sheets)) {
    const link = document.createElement('a');
    link.href = '?sheet=' + id;
    link.textContent = sheet.title;
    if (id === live) link.setAttribute('aria-current', 'page');
    nav.append(link);
  }
  for (const id of ['port', 'score', 'monitor', 'speed']) $(id).hidden = true;
  $('inspect').hidden = false;
  $('devices').hidden = !['signal', 'light'].includes(live);
  document.body.classList.toggle('surface-sheet', !!sheets[live].surface);
  $('full').hidden = live !== 'light';
  for (const item of $('devices').querySelectorAll('[data-listen],small')) item.hidden = live !== 'signal';
  $('full').onclick = () => {
    const image = frame(book.sheet, active());
    if (!image) return;
    const still = $('still').querySelector('canvas');
    still.width = image.width;
    still.height = image.height;
    still.getContext('2d').drawImage(image, 0, 0);
    $('still').showModal();
  };
  $('still').onclose = () => {
    $('still').querySelector('canvas').width = 0;
  };
  $('run').title = 'Run or pause (Space)';
  $('undo').title = 'Undo edit (⌘/Ctrl Z)';
  devices = ports(
    live,
    () => {
      if (timer) advance();
    },
    run,
    stop,
  );
  open(live);
  if (document.hidden) document.addEventListener('visibilitychange', run, { once: true });
  else run();
}
function openPuzzles() {
  missions.forEach((m, i) => {
    const button = document.createElement('button');
    button.title = `${i + 1}. ${m.title}`;
    button.setAttribute('aria-label', button.title);
    button.onclick = () => open(i);
    nav.append(button);
  });
  solved = new Set(load('solved', []));
  open(location.hash === '#ghost' ? missions.length - 1 : load('current', 0));
}
try {
  await init();
  if (live) openLive();
  else openPuzzles();
} catch (err) {
  $('task').textContent = 'Could not start SheetLang. Build demo/pkg and serve the demo over HTTP.';
  say(String(err));
  throw err;
}
