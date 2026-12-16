'use strict';

// A square cell has `size` CSS pixels. Pan is measured in pixels from A1,
// not fractions of the original example or the current window size.
const left = 48, topEdge = 25, minSize = 0.125, maxSize = 160;
let width, height, size, baseSize, panX = 0, panY = 0;
const X = x => Math.round(left + x * size - panX);
const Y = y => Math.round(topEdge + y * size - panY);
const cellAt = (px, py) => ({
  x: Math.floor((px - left + panX) / size),
  y: Math.floor((py - topEdge + panY) / size),
});
const boundedSize = n => Math.min(maxSize, Math.max(minSize, n));

function centerView(x, y, scale) {
  size = boundedSize(scale);
  panX = x * size - (width-left)/2;
  panY = y * size - (height-topEdge)/2;
  focus = cellAt((width + left)/2, (height + topEdge)/2);
  render();
}
function defaultScale() {
  return boundedSize(Math.min((width-left)/world.w, (height-topEdge)/world.h));
}
function home() {
  baseSize = defaultScale();
  resetOrbit();
  centerView(world.w/2, world.h/2, baseSize);
}

function fitContent() {
  if (folded || (!state.size && !formulas.size)) return home();
  let x0 = Infinity, x1 = -Infinity, y0 = Infinity, y1 = -Infinity;
  const include = (x, y) => {
    x0 = Math.min(x0, x); x1 = Math.max(x1, x);
    y0 = Math.min(y0, y); y1 = Math.max(y1, y);
  };
  state.forEach(include);
  formulas.forEach(include);
  centerView((x0+x1+1)/2, (y0+y1+1)/2, Math.min(
    (width-left)/(x1-x0+5), (height-topEdge)/(y1-y0+5), 60));
}

function resize() {
  const oldWidth = width, oldHeight = height;
  width = canvas.clientWidth;
  height = canvas.clientHeight;
  const dpr = window.devicePixelRatio || 1;
  canvas.width = Math.round(width * dpr);
  canvas.height = Math.round(height * dpr);
  ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
  baseSize = defaultScale();
  if (!size) return home();
  panX += (oldWidth-width)/2;
  panY += (oldHeight-height)/2;
  render();
}

// Keep the fractional world coordinate under the pinch stationary.
function magnify(factor, px = (width+left)/2, py = (height+topEdge)/2) {
  if (folded) {
    orbit.zoom = Math.max(.3, Math.min(5, orbit.zoom*factor));
    return render();
  }
  const target = boundedSize(size * factor);
  panX += (px - left + panX) * (target / size - 1);
  panY += (py - topEdge + panY) * (target / size - 1);
  size = target;
  const targetCell = cellAt(px,py);
  if (inBounds(targetCell.x,targetCell.y)) focus = targetCell;
  render();
}

// Coalesce high-frequency trackpad input and simulation ticks into one paint.
let pendingFrame = false;
function render() {
  if (!width || pendingFrame) return;
  pendingFrame = true;
  requestAnimationFrame(() => {
    pendingFrame = false;
    $('fit').textContent = `${Math.round((folded ? orbit.zoom : size/baseSize)*100)}%`;
    $('minus').disabled = folded ? orbit.zoom <= .3 : size <= minSize;
    $('plus').disabled = folded ? orbit.zoom >= 5 : size >= maxSize;
    drawSheet(cellAt(left, topEdge), cellAt(width, height));
  });
}
