'use strict';

// Rows and columns are signed sheet coordinates, independent of the camera.
// Store only live cells or overrides of the default Life rule.
class Grid {
  rows = new Map();
  size = 0;

  get(x, y) { return this.rows.get(y)?.get(x) ?? 0; }

  set(x, y, value) {
    let row = this.rows.get(y);
    if (!value) {
      if (row?.delete(x)) {
        this.size--;
        if (!row.size) this.rows.delete(y);
      }
      return;
    }
    if (!row) this.rows.set(y, row = new Map());
    if (!row.has(x)) this.size++;
    row.set(x, value);
  }

  clone() {
    const copy = new Grid();
    for (const [y, row] of this.rows) copy.rows.set(y, new Map(row));
    copy.size = this.size;
    return copy;
  }

  forEach(visit) {
    for (const [y, row] of this.rows) {
      for (const [x, value] of row) visit(x, y, value);
    }
  }
}

// Map addresses, not pixels. On the sphere the top and bottom cell edges
// meet their opposite meridian. Even widths make a half turn exact.
function resolveCell(x, y, world) {
  const {kind, w, h} = world;
  if (kind === 'infinite' || (x >= 0 && x < w && y >= 0 && y < h)) return {x,y};
  if (kind === 'finite') return null;
  const wrap = (v,n) => ((v % n) + n) % n;
  if (kind === 'sphere') {
    y = wrap(y, 2*h);
    if (y >= h) {
      y = 2*h-1-y;
      x += w/2;
    }
  }
  return {x:wrap(x,w), y:wrap(y,h)};
}

function evolve(live, rules, world) {
  const next = new Grid();
  const counts = new Grid();
  // Only neighbors of live cells can survive or be born under Life.
  live.forEach((x, y) => {
    for (let b = y-1; b <= y+1; b++) {
      for (let a = x-1; a <= x+1; a++) {
        if (a === x && b === y) continue;
        if (world.kind === 'infinite') counts.set(a,b,counts.get(a,b)+1);
        else {
          const p = resolveCell(a,b,world);
          if (p) counts.set(p.x,p.y,counts.get(p.x,p.y)+1);
        }
      }
    }
  });
  counts.forEach((x, y, n) => {
    if (n === 3 || (n === 2 && live.get(x, y))) next.set(x, y, 1);
  });
  // Overrides read the same previous tick, even outside the live frontier.
  function read(x,y) {
    const p = resolveCell(x,y,world);
    return p ? live.get(p.x,p.y) : 0;
  }
  rules.forEach((x, y, rule) => {
    const value = live.get(x,y);
    if (rule === 1) next.set(x, y, read(x-1, y));
    if (rule === 2) next.set(x, y, value ? 0 : 1);
    if (rule === 3) next.set(x, y, value);
    if (rule === 4) {
      // An excited cell fires once, then cools for eight ticks. Only the
      // leading edge (value 1) can excite another cell, never its trail.
      const fire = !value && (read(x-1,y) === 1 || read(x+1,y) === 1 ||
        read(x,y-1) === 1 || read(x,y+1) === 1);
      next.set(x,y, value ? (value+1)%10 : Number(fire));
    }
  });
  return next;
}

if (typeof module !== 'undefined') module.exports = {Grid, resolveCell, evolve};
