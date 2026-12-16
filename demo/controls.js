'use strict';

function paint(x, y) {
  if (formulaMode) formulas.set(x,y,drag.value);
  else if (drag.range || !brush || drag.erase) state.set(x,y,drag.value);
  else stamp(brushes[brush][3], x, y, (a,b) => state.set(a,b,1));
}
function startEdit(erase, range) {
  if (program) {
    drag = {start:focus, range:program.id === 'loom', core:true};
    return render();
  }
  if (!range) remember();
  const value = formulaMode ? (erase ? 0 : rule) : (erase || state.get(focus.x,focus.y) ? 0 : 1);
  drag = { start: focus, range, value, erase };
  if (!range) paint(focus.x,focus.y);
  render();
}
function moveTo(cell) {
  const {x,y} = focus;
  if (cell.x === x && cell.y === y) return;
  focus = cell;
  if (drag && !drag.range && !drag.core) {
    // Never interpolate through the back of the model or across a seam.
    if (folded) {
      paint(cell.x,cell.y);
      return render();
    }
    // Don't miss cells when the pointer travels faster than pointermove events.
    const dx = cell.x-x, dy = cell.y-y, steps = Math.max(Math.abs(dx), Math.abs(dy));
    for (let i = 1; i <= steps; i++) paint(x+Math.round(dx*i/steps), y+Math.round(dy*i/steps));
  }
  render();
}
// At overview scale a screen-sized rectangle can span millions of cells.
function canFill() {
  const {x,y} = drag.start;
  return (Math.abs(focus.x-x)+1) * (Math.abs(focus.y-y)+1) <= 250000;
}
function finish() {
  if (drag?.core) {
    editProgram(drag.start,focus);
  } else if (drag?.range && canFill()) {
    remember();
    const {x,y} = drag.start;
    for (let a = Math.min(x,focus.x); a <= Math.max(x,focus.x); a++) {
      for (let b = Math.min(y,focus.y); b <= Math.max(y,focus.y); b++) paint(a,b);
    }
  }
  drag = null;
  canvas.style.cursor = spaceDown ? 'grab' : '';
  render();
}

let spaceDown = false, usedSpace = false;
canvas.oncontextmenu = e => e.preventDefault();
canvas.onpointerdown = e => {
  if (drag || !e.isPrimary || (!folded && (e.offsetX < left || e.offsetY < topEdge))) return;
  const hit = folded ? pickSurface(e.offsetX,e.offsetY) : cellAt(e.offsetX,e.offsetY);
  canvas.setPointerCapture(e.pointerId);
  canvas.focus();
  if (e.button === 1 || e.altKey || spaceDown || !hit || !inBounds(hit.x,hit.y)) {
    usedSpace = spaceDown;
    canvas.style.cursor = 'grabbing';
    drag = {pan: true, x: e.clientX, y: e.clientY};
    return;
  }
  focus = hit;
  startEdit(e.button === 2, e.shiftKey && !folded);
};
canvas.onpointermove = e => {
  if (!e.isPrimary) return;
  if (drag?.pan) {
    const dx = e.clientX-drag.x, dy = e.clientY-drag.y;
    drag.x = e.clientX;
    drag.y = e.clientY;
    if (folded) orient(dx,dy);
    else { panX -= dx; panY -= dy; render(); }
  } else if (folded) {
    const hit = pickSurface(e.offsetX,e.offsetY);
    if (hit) moveTo(hit);
  } else if (drag || (e.offsetX >= left && e.offsetY >= topEdge)) {
    const p = cellAt(e.offsetX,e.offsetY);
    if (inBounds(p.x,p.y)) moveTo(p);
    else if (drag) moveTo({x:Math.max(0,Math.min(world.w-1,p.x)), y:Math.max(0,Math.min(world.h-1,p.y))});
  }
};
canvas.onlostpointercapture = finish;

// Preserve the trackpad's own momentum. Only a pinch (or modified wheel)
// changes scale, so a diagonal two-finger swipe pans along both axes.
let gestureScale = null;
canvas.addEventListener('wheel', e => {
  e.preventDefault();
  if (drag || gestureScale !== null) return;
  const unit = e.deltaMode === 1 ? 16 : e.deltaMode === 2 ? height : 1;
  if (e.ctrlKey || e.metaKey) {
    magnify(Math.exp(-e.deltaY * unit * .01), e.offsetX, e.offsetY);
  } else if (folded) {
    orient(-e.deltaX*unit, -e.deltaY*unit);
  } else {
    panX += e.deltaX * unit;
    panY += e.deltaY * unit;
    const p = cellAt(e.offsetX,e.offsetY);
    if (inBounds(p.x,p.y)) focus = p;
    render();
  }
}, {passive: false});

// Safari sends trackpad pinches as cumulative WebKit gestures.
canvas.addEventListener('gesturestart', e => {
  e.preventDefault();
  gestureScale = 1;
});
canvas.addEventListener('gesturechange', e => {
  e.preventDefault();
  if (gestureScale === null || drag || !(e.scale > 0)) return;
  const box = canvas.getBoundingClientRect();
  magnify(e.scale / gestureScale, e.clientX-box.left, e.clientY-box.top);
  gestureScale = e.scale;
});
canvas.addEventListener('gestureend', e => {
  e.preventDefault();
  gestureScale = null;
});

$('topology').onchange = e => {
  changeWorld(e.target.value, world.w, world.h);
  canvas.focus();
};
$('flat').onclick = () => toggleFold(false);
$('fold').onclick = () => toggleFold(true);
$('dimensions').onclick = () => {
  $('cols').value = world.w;
  $('cols').step = world.kind === 'sphere' ? 2 : 1;
  $('rows').value = world.h;
  $('resizeDialog').showModal();
};
$('cancel').onclick = () => $('resizeDialog').close();
$('shape').onsubmit = e => {
  e.preventDefault();
  $('resizeDialog').close();
  changeWorld(world.kind, $('cols').valueAsNumber, $('rows').valueAsNumber);
  canvas.focus();
};

function step() { play(false); advance(); }
$('play').onclick = () => play(!running);
$('step').onclick = step;
$('speed').onchange = () => { play(running); canvas.focus(); };
$('state').onclick = () => setLens(false);
$('formula').onclick = () => setLens(true);
$('cancelMapping').onclick = () => $('embeddingDialog').close();
$('example').onchange = $('reset').onclick = () => {
  const id = $('example').value;
  if (['studio','ring','globe'].includes(id)) {
    $('example').value = currentExample;
    location.href = `puzzles/?sheet=${id}`;
    return;
  }
  currentExample = id;
  reset(); home(); canvas.focus();
};
$('undo').onclick = undo;
$('clear').onclick = () => { remember(); play(false); state = new Grid(); render(); };
$('minus').onclick = () => magnify(1/1.4);
$('plus').onclick = () => magnify(1.4);
$('fit').onclick = home;
$('frame').onclick = fitContent;

const directions = { ArrowUp:[0,-1], ArrowDown:[0,1], ArrowLeft:[-1,0], ArrowRight:[1,0] };
window.onkeydown = e => {
  if (!world || drag || e.altKey || e.target.tagName === 'SELECT' || document.querySelector('dialog[open]')) return;
  const key = e.key.toLowerCase();
  if (e.ctrlKey || e.metaKey) {
    if (key !== 'z') return;
    undo();
  } else if (key === ' ') {
    if (!e.repeat) {
      spaceDown = true;
      usedSpace = false;
      canvas.style.cursor = 'grab';
    }
  } else if (key === '.') step();
  else if (key === 's' || key === 'f') setLens(key === 'f');
  else if (key === 'u') toggleFold();
  else if (key === '0') home();
  else if (key === '1') fitContent();
  else if (key === '+' || key === '=') magnify(1.4);
  else if (key === '-') magnify(1/1.4);
  else if (key === 'delete' || key === 'backspace' || (key === 'enter' && e.target.tagName !== 'BUTTON')) {
    startEdit(key !== 'enter', false);
    finish();
  } else if (directions[e.key]) {
    const [dx,dy] = directions[e.key];
    focus = resolveCell(focus.x+dx, focus.y+dy, world) ?? focus;
    if (!folded) {
      panX += Math.min(0, X(focus.x)-left) + Math.max(0, X(focus.x+1)-width);
      panY += Math.min(0, Y(focus.y)-topEdge) + Math.max(0, Y(focus.y+1)-height);
    }
    render();
  } else return;
  e.preventDefault();
};
window.onkeyup = e => {
  if (e.key !== ' ' || !spaceDown) return;
  spaceDown = false;
  if (!usedSpace) play(!running);
  if (!drag) canvas.style.cursor = '';
};
window.onblur = () => {
  spaceDown = false;
  gestureScale = null;
  canvas.style.cursor = '';
};

let currentExample;
async function boot() {
  document.body.inert = true;
  try {
    await loadPrograms();
    await loadSurfaces();
    const params = new URLSearchParams(location.search);
    const id = params.get('example');
    if (Object.hasOwn(examples,id) || Object.hasOwn(programs,id)) $('example').value = id;
    prefer3D = params.get('view') === '3d';
  } catch (e) {
    console.warn('SheetLang programs unavailable. See demo/README.md for build steps.',e);
    $('coreExamples').disabled = true;
    $('coreExamples').label = 'Build WASM to run these';
    $('example').value = 'life';
  }
  document.body.inert = false;
  currentExample = $('example').value;
  reset();
  resize();
  new ResizeObserver(resize).observe(canvas);
}
boot();
