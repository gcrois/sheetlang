'use strict';

// Topology controls how cells read each other. Folding only changes the camera.
let world, folded = false, prefer3D = false;
const orbit = {yaw: 0, pitch: 0, zoom: 1};
const finite = () => world.kind !== 'infinite';
const inBounds = (x,y) => !finite() || (x >= 0 && y >= 0 && x < world.w && y < world.h);
const wrapped = () => world.kind === 'sphere' || world.kind === 'torus';

function resetOrbit() {
  orbit.yaw = -.55;
  orbit.pitch = world.kind === 'sphere' ? -.44 : .83;
  orbit.zoom = 1;
}
function orient(dx,dy) {
  orbit.yaw += dx * .006;
  orbit.pitch = Math.max(-Math.PI/2, Math.min(Math.PI/2, orbit.pitch - dy * .006));
  render();
}
function syncGeometry() {
  $('topology').value = world.kind;
  $('dimensions').hidden = !finite();
  $('dimensions').textContent = `${world.w} × ${world.h}`;
  $('flat').setAttribute('aria-pressed', !folded);
  $('fold').setAttribute('aria-pressed', folded);
  $('fold').disabled = !wrapped() || !projectMesh;
  $('embedding').hidden = !folded;
  $('embedding').textContent = `ƒ ${embeddings[world.kind] ?? ''}`;
  $('hint').textContent = program ? (program.id === 'loom' ? 'Amber cells are writing formulas  ·  F to see the fabric' : '36 ticks out, 36 ticks back  ·  F to inspect formulas') : folded ? 'Scroll to rotate   ·   Drag to paint   ·   U to unfold' :
    `${formulaMode ? 'S for state' : 'F for formulas'}   ·   Shift-drag to fill   ·   Scroll to pan   ·   Pinch to zoom`;
  render();
}
function changeWorld(kind, w, h) {
  remember();
  world = {kind, w: kind === 'sphere' && w%2 ? w+1 : w, h};
  folded = wrapped() && prefer3D;
  if (finite()) {
    for (const grid of [state,formulas]) {
      grid.forEach((x,y) => { if (!inBounds(x,y)) grid.set(x,y,0); });
    }
  }
  syncGeometry();
  home();
}
function toggleFold(next = !folded) {
  if (drag || (next && (!wrapped() || !projectMesh))) return;
  folded = prefer3D = next;
  syncGeometry();
}

const embeddings = {torus: 'torus', sphere: 'sphere'};
let projectMesh, surfaceFormula, points, meshKey, faces = [], previousView = '';
async function loadSurfaces() {
  ({expression: surfaceFormula} = await import('./puzzles/book.mjs'));
  ({project: projectMesh} = await import('./mesh.mjs'));
}
function sampleEmbedding(source) {
  const sheet = new Sheet();
  try {
    command(sheet,'import render');
    command(sheet,'mode immediate');
    sheet.set_formula('A1',surfaceFormula(source,40));
    return sheet.surface_vertices('A1',world.w,world.h);
  } finally { sheet.free(); }
}
$('embedding').onclick = () => {
  $('mapping').value = embeddings[world.kind];
  $('mappingError').textContent = '';
  $('embeddingDialog').showModal();
};
$('embeddingForm').onsubmit = e => {
  e.preventDefault();
  const source = $('mapping').value.trim().replace(/^=/,'');
  try {
    points = sampleEmbedding(source);
    embeddings[world.kind] = source;
    meshKey = [world.kind,world.w,world.h].join('/');
    previousView = '';
    $('embeddingDialog').close();
    syncGeometry();
    canvas.focus();
  } catch (error) { $('mappingError').textContent = error.message ?? String(error); }
};
function projectSurface() {
  const {kind,w,h} = world;
  const key = [kind,w,h].join('/');
  if (key !== meshKey) {
    points = sampleEmbedding(embeddings[kind]);
    meshKey = key;
  }
  const view = [key,width,height,orbit.yaw,orbit.pitch,orbit.zoom].join('/');
  if (view === previousView) return;
  faces = projectMesh(points,w,h,width,height,orbit);
  previousView = view;
}
function pickSurface(px,py) {
  projectSurface();
  // isPointInPath takes backing-store pixels even with a scaled context.
  const dpr = ctx.getTransform().a;
  for (let i = faces.length-1; i >= 0; i--) {
    const {x,y,path} = faces[i];
    if (ctx.isPointInPath(path,px*dpr,py*dpr)) return {x,y};
  }
  return null;
}
function drawSurface() {
  projectSurface();
  const bg = ctx.createRadialGradient(width/2,height/2,0,width/2,height/2,Math.max(width,height)*.64);
  bg.addColorStop(0,'#23324e');
  bg.addColorStop(1,'#090f1d');
  rect(0,0,width,height,bg);
  ctx.save();
  ctx.lineWidth = .8;
  ctx.lineJoin = 'round';
  for (const {x,y,path,base,shadow} of faces) {
    const v = state.get(x,y), f = formulas.get(x,y);
    const color = formulaMode ? rules[f][2] : cellColor(v,true);
    ctx.fillStyle = v || formulaMode ? color : base;
    ctx.fill(path);
    if (v || formulaMode) {
      ctx.fillStyle = `rgba(6,12,30,${formulaMode && !v ? .54+shadow/2 : shadow})`;
      ctx.fill(path);
    }
    ctx.strokeStyle = x === focus.x && y === focus.y ? '#ffffff' : '#0b1328aa';
    ctx.stroke(path);
  }
  ctx.restore();
}
