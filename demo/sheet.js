'use strict';

// Interaction prototype. These stencils stand in for SheetLang formulas.
// Dimensions of the starter patterns, not the limits of the sheet.
const portrait = innerHeight > innerWidth * 1.2;
const W = portrait ? 36 : 64, H = portrait ? 64 : 36;
const $ = id => document.getElementById(id);
const canvas = document.querySelector('canvas');
const ctx = canvas.getContext('2d');
const blue = '#2853db';
const rules = [
  ['Life', '✳', blue, 'life()', 'Live with 2 or 3 neighbors; born with 3'],
  ['Copy left', '→', '#b45710', '@[-1,0]', 'Read the cell to the left, one tick ago'],
  ['Toggle', '±', '#ad287b', '!@[0,0]', 'Flip between 0 and 1 on each tick'],
  ['Hold', '=', '#08765e', '@[0,0]', 'Keep the current value until painted'],
  ['Wave', '≈', '#714aca', 'wave()', 'Fire when a neighbor is 1, then cool from 2 to 9'],
];
const glider = ['.O.', '..O', 'OOO'];
const pulsar = [
  '..OOO...OOO..', '.............', 'O....O.O....O', 'O....O.O....O',
  'O....O.O....O', '..OOO...OOO..', '.............', '..OOO...OOO..',
  'O....O.O....O', 'O....O.O....O', 'O....O.O....O', '.............', '..OOO...OOO..',
];
const brushes = [
  ['Draw', '▪', blue, ['O'], 'Drag to draw. Start on a live cell to erase.'],
  ['Glider', '↘', blue, glider, 'Click to launch a glider'],
  ['Pulsar', '✳', blue, pulsar, 'Click to place an oscillator'],
];
let state = new Grid(), formulas = new Grid();
let tick = 0, running = false, formulaMode = false, brush = 0, rule = 1;
let focus = { x: 31, y: 17 }, drag = null;
const historyStack = [];
// ... −C, −B, −A, A, B, C ... Z, AA ... ZZ, AAA ...
function column(x) {
  let n = x < 0 ? -x : x+1, label = '';
  while (n > 0) {
    label = String.fromCharCode(65 + (n-1)%26) + label;
    n = Math.floor((n-1)/26);
  }
  return x < 0 ? '−' + label : label;
}
const address = ({x, y}) => column(x) + (y + 1);

function advance() {
  if (program) return tickProgram();
  state = evolve(state, formulas, world);
  tick++;
  render();
}

function stamp(pattern, cx, cy, set) {
  const left = cx - Math.floor(pattern[0].length / 2), top = cy - Math.floor(pattern.length / 2);
  pattern.forEach((line, dy) => [...line].forEach((c, dx) => {
    if (c !== 'O') return;
    const p = resolveCell(left+dx, top+dy, world);
    if (p) set(p.x,p.y);
  }));
}

function remember() {
  historyStack.push({ state: state.clone(), formulas: formulas.clone(), tick, world, folded });
  // A zoomed-out fill can be much larger than the initial example.
  let cells = 0;
  for (let i = historyStack.length - 1; i >= 0; i--) {
    cells += historyStack[i].state.size + historyStack[i].formulas.size;
    if (i < historyStack.length - 1 && (cells > 500000 || historyStack.length - i > 64)) {
      historyStack.splice(0, i+1);
      break;
    }
  }
  $('undo').disabled = false;
}

function undo() {
  if (!historyStack.length || drag) return;
  play(false);
  const previous = historyStack.pop();
  const changed = previous.world !== world;
  ({state, formulas, tick, world} = previous);
  if (changed) {
    folded = previous.folded;
    home();
    syncGeometry();
  }
  $('undo').disabled = !historyStack.length;
  render();
}

let timer;
function play(on) {
  running = on;
  clearInterval(timer);
  if (on) timer = setInterval(advance, 1000 / Number($('speed').value));
  const path = on ? 'M4 3h4v14H4zM12 3h4v14h-4z' : 'M5 3v14l12-7z';
  $('play').innerHTML = `<svg viewBox="0 0 20 20" fill="currentColor"><path d="${path}"/></svg>${on ? 'Pause' : 'Play'}`;
}

const examples = {
  helix: ['torus', 80, 32, 16], bloom: ['sphere', 80, 40, 8],
  tank: ['finite', 80, 42, 8], migration: ['torus', 72, 36, 16],
};
const colors = ['#ffffff','#23caf1','#4083ff','#5347d8','#8f43f4','#e93caf','#ff6257','#ffac34','#ffe985','#29d6aa'];
const cooling = ['#ffffff','#67fff2','#1adce9','#18a8e8','#4566e8','#7044cd','#65339a','#512f82','#362667','#2b2451'];
const fabric = ['#fff','#e5ecff',blue,'#f05668','#8453d4','#009888','#2fa8db','#c33b92','#294071','#ffa733'];
function cellColor(v, surface = false) {
  if (program?.id === 'loom') return fabric[v] ?? blue;
  if ($('example').value === 'bloom') return cooling[v];
  if (v === 1 && $('example').value !== 'helix') return surface ? '#67fff2' : blue;
  return colors[v];
}

function reset(compiled) {
  const example = $('example').value;
  const spec = programs[example];
  const [kind,w,h,speed] = spec ? ['finite',spec.w,spec.h,spec.speed] : (examples[example] ?? ['infinite',W,H,4]);
  world = {kind,w,h};
  folded = wrapped() && prefer3D;
  resetOrbit();
  $('speed').value = speed;
  tick = 0;
  state = new Grid();
  formulas = new Grid();
  historyStack.length = 0;
  $('undo').disabled = true;
  useProgram(spec ? compiled ?? compileProgram(example,spec.source) : null);
  const place = (pattern, x, y) => {
    if (portrait) {
      pattern = [...pattern[0]].map((_, col) => pattern.map(row => row[col]).join(''));
      [x, y] = [y, x];
    }
    stamp(pattern, x, y, (a,b) => state.set(a,b,1));
  };
  switch (example) {
    case 'helix':
      // Every row is a circular delay line. Four ribbons with different
      // phases wind around the tube as the sheet shifts one column per tick.
      for (let y = 0; y < h; y++) for (let x = 0; x < w; x++) {
        formulas.set(x,y,1);
        const phase = (x + 2.5*y) % 80;
        const band = Math.floor(phase/20);
        if (phase%20 < 10) state.set(x,y,[1,4,6,8][band] + Number(phase%20 >= 6));
      }
      break;
    case 'bloom':
    case 'tank': {
      const globe = example === 'bloom';
      for (let y = 0; y < h; y++) for (let x = 0; x < w; x++) {
        // A barrier with two slits. Paint Wave over Hold to open another.
        const wall = !globe && x === 33 && Math.abs(y-13) > 1 && Math.abs(y-28) > 1;
        formulas.set(x,y,wall ? 3 : 4);
      }
      const sources = globe ? [[37,5],[65,24],[12,30]] : [[10,20]];
      for (const [x,y] of sources) formulas.set(x,y,2);
      for (let i = 0; i < (globe ? 30 : 76); i++) state = evolve(state,formulas,world);
      break;
    }
    case 'migration':
      for (let y = 2; y < h; y += 9) for (let x = 2; x < w; x += 9) {
        stamp(glider,x,y,(a,b) => state.set(a,b,1));
      }
      break;
    case 'life': {
      place(pulsar, 13, 11);
      place(pulsar, 50, 24);
      const beacon = ['OO..','OO..','..OO','..OO'];
      place(beacon, 11, 27);
      place(beacon, 53, 9);
      place(['..O....O..','OO.OOOO.OO','..O....O..'], 32, 17);
      place(glider, 26, 25);
      place(glider, 38, 5);
      place(['OOO'], 23, 30);
      place(['OOO'], 40, 10);
      break;
    }
    case 'gun':
      place([
        '........................O...........',
        '......................O.O...........',
        '............OO......OO............OO',
        '...........O...O....OO............OO',
        'OO........O.....O...OO..............',
        'OO........O...O.OO....O.O...........',
        '..........O.....O.......O...........',
        '...........O...O....................',
        '............OO......................',
      ], 25, 9);
      break;
    case 'delay':
      for (let y = 8; y <= H-8; y += 4) {
        for (let x = 6; x < W-6; x++) {
          formulas.set(x, y, x === 6 ? 2 : 1);
          state.set(x, y, Number((x-6) % (y/2) < 2));
        }
      }
      break;
  }
  focus = {x: w/2-1, y: h/2-1};
  brush = 0;
  rule = example === 'tank' || example === 'bloom' ? 4 : 1;
  setLens(example === 'delay');
  play(example !== 'blank');
}

function setLens(isFormula) {
  formulaMode = isFormula;
  $('state').setAttribute('aria-pressed', !isFormula);
  $('formula').setAttribute('aria-pressed', isFormula);
  syncGeometry();
  $('brushes').replaceChildren();
  (isFormula ? rules : brushes).forEach(([label, symbol, color, , description], i) => {
    const button = document.createElement('button');
    button.innerHTML = `<span aria-hidden="true" class="symbol">${symbol}</span>${label}`;
    button.title = description;
    button.style.setProperty('--accent', color);
    button.setAttribute('aria-pressed', i === (isFormula ? rule : brush));
    button.onclick = () => {
      if (isFormula) rule = i; else brush = i;
      setLens(isFormula);
    };
    $('brushes').append(button);
  });
  render();
}

function rect(x, y, w, h, color) {
  ctx.fillStyle = color;
  ctx.fillRect(x, y, w, h);
}
function cellBox(x,y,color) {
  const gap = size >= 6 ? 1 : 0;
  rect(X(x)+gap, Y(y)+gap, Math.max(1, X(x+1)-X(x)-gap), Math.max(1, Y(y+1)-Y(y)-gap), color);
}
function text(label, x, y, color) {
  ctx.fillStyle = color;
  ctx.fillText(label, x, y);
}
function drawSheet(first, last) {
  const {x, y} = focus;
  $('tick').textContent = tick.toLocaleString();
  $('population').textContent = program ? program.status : `${state.size.toLocaleString()} live`;
  $('address').textContent = drag?.range ? `${address(drag.start)}:${address(focus)}` : address(focus);
  const inspected = program?.cells[y*world.w+x];
  $('value').textContent = `:= ${inspected ? shortValue(inspected) : state.get(x,y)}`;
  const expression = inspected ? inspected.formula ?? '—' : rules[formulas.get(x,y)][3];
  $('expression').textContent = $('expression').title = expression;
  if (folded) return drawSurface();
  ctx.textAlign = 'center';
  ctx.textBaseline = 'middle';
  const showCode = formulaMode && size >= 78;
  ctx.font = `500 ${showCode ? 11 : Math.min(18, Math.floor(size * .62))}px monospace`;
  rect(0, 0, width, height, finite() ? '#e7ebf2' : '#fff');
  ctx.save();
  if (finite()) {
    first.x = Math.max(0,first.x);
    first.y = Math.max(0,first.y);
    last.x = Math.min(world.w-1,last.x);
    last.y = Math.min(world.h-1,last.y);
    ctx.beginPath();
    ctx.rect(X(0),Y(0),X(world.w)-X(0),Y(world.h)-Y(0));
    ctx.clip();
    rect(0,0,width,height,'#fff');
  }
  const spacing = size >= 6 ? 1 : size >= 1 ? 10 : 100;
  for (let a = Math.ceil(first.x/spacing)*spacing; a <= last.x; a += spacing) rect(X(a),0,1,height,a ? '#e5e9ef' : '#bcc8db');
  for (let b = Math.ceil(first.y/spacing)*spacing; b <= last.y; b += spacing) rect(0,Y(b),width,1,b ? '#e5e9ef' : '#bcc8db');

  // At overview scale draw occupied cells only; empty space is free.
  const visible = (a,b) => a >= first.x && a <= last.x && b >= first.y && b <= last.y;
  if (formulaMode) formulas.forEach((a,b,f) => {
    if (visible(a,b)) cellBox(a,b,program ? '#d9e3ff' : rules[f][2] + '22');
  });
  state.forEach((a,b,v) => {
    if (visible(a,b)) cellBox(a,b,formulaMode && !program ? rules[formulas.get(a,b)][2] : cellColor(v));
  });
  if (size >= (formulaMode ? 12 : 36)) {
    for (let b = first.y; b <= last.y; b++) for (let a = first.x; a <= last.x; a++) {
      const f = formulas.get(a,b), alive = state.get(a,b);
      if (program) {
        const cell = program.cells[b*world.w+a];
        const label = formulaMode ? (showCode && cell.formula?.length < 11 ? cell.formula : f ? 'ƒ' : '') : shortValue(cell);
        const dark = alive && !(program.id === 'loom' && alive === 1);
        ctx.fillStyle = dark ? '#fff' : '#62739c';
        ctx.fillText(label, X(a)+size/2, Y(b)+size/2+1, size-4);
        continue;
      }
      const label = formulaMode ? rules[f][showCode ? 3 : 1] : alive;
      const color = formulaMode && (f || showCode) ? rules[f][2] : '#aab5c7';
      text(label, X(a)+size/2, Y(b)+size/2+1, alive ? 'white' : color);
    }
  }
  const accent = formulaMode ? rules[rule][2] : blue;
  const start = drag?.range ? drag.start : focus;
  const ax = X(Math.min(x,start.x)), ay = Y(Math.min(y,start.y));
  const aw = X(Math.max(x,start.x)+1)-ax, ah = Y(Math.max(y,start.y)+1)-ay;
  if (drag?.range) {
    rect(ax,ay,aw,ah,accent+'25');
    if (!canFill()) $('address').textContent = 'Range too large';
  }
  else if (!formulaMode && brush) stamp(brushes[brush][3], x,y, (a,b) => cellBox(a,b,blue+'48'));
  ctx.strokeStyle = accent;
  ctx.lineWidth = 2;
  ctx.strokeRect(ax+1, ay+1, Math.max(1,aw-2), Math.max(1,ah-2));
  ctx.restore();
  rect(0,0,width,topEdge,'#f6f8fb');
  rect(0,0,left,height,'#f6f8fb');
  rect(ax,0,aw,topEdge,accent+'18');
  rect(0,ay,left,ah,accent+'18');
  ctx.font = '11px monospace';
  const labelWidth = 7 * Math.max(column(first.x).length, column(last.x).length) + 3;
  const strideX = Math.ceil(labelWidth/size), strideY = Math.ceil(14/size);
  for (let a = first.x; a <= last.x; a++) if (a === x || (a%strideX === 0 && Math.abs(a-x) >= strideX)) {
    text(column(a), X(a)+size/2, topEdge/2+1, a === x ? accent : '#778396');
  }
  for (let b = first.y; b <= last.y; b++) if (b === y || (b%strideY === 0 && Math.abs(b-y) >= strideY)) {
    ctx.fillStyle = b === y ? accent : '#778396';
    ctx.fillText(b+1, left/2, Y(b)+size/2+1, left-4);
  }
  rect(0,0,left,topEdge,'#f6f8fb');
  rect(left,0,1,height,'#d4dae4');
  rect(0,topEdge,width,1,'#d4dae4');
}
