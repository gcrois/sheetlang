// Run with node --test demo/grid.test.cjs from the repository root.
const test = require('node:test');
const assert = require('node:assert/strict');
const {Grid, resolveCell, evolve} = require('./grid.js');
const sheet = kind => ({kind, w: 8, h: 6});

test('a blinker at the upper edge crosses only the appropriate seam', () => {
  const live = new Grid();
  for (const x of [2,3,4]) live.set(x,0,1);
  const step = kind => evolve(live,new Grid(),sheet(kind));
  assert.equal(step('infinite').get(3,-1), 1);
  assert.equal(step('finite').size, 2);
  assert.equal(step('torus').get(3,5), 1);
  assert.equal(step('sphere').get(7,0), 1);
});

test('a toroidal glider crosses both seams unchanged', () => {
  let live = new Grid();
  const glider = [[7,3],[0,4],[6,5],[7,5],[0,5]];
  for (const [x,y] of glider) live.set(x,y,1);
  for (let i = 0; i < 4; i++) live = evolve(live,new Grid(),sheet('torus'));
  assert.equal(live.size, 5);
  for (const [x,y] of glider) assert.equal(live.get((x+1)%8,(y+1)%6), 1);
});

test('a copy-left row loops on both curved surfaces but empties on a finite sheet', () => {
  const live = new Grid(), rules = new Grid();
  live.set(7,2,8);
  for (let x = 0; x < 8; x++) rules.set(x,2,1);
  for (const kind of ['torus','sphere']) {
    const next = evolve(live,rules,sheet(kind));
    assert.equal(next.size, 1);
    assert.equal(next.get(0,2), 8);
  }
  assert.equal(evolve(live,rules,sheet('finite')).size, 0);
});

test('crossing either pole continues down the opposite meridian', () => {
  const globe = sheet('sphere');
  assert.deepEqual(resolveCell(7,-2,globe), {x:3,y:1});
  assert.deepEqual(resolveCell(7,7,globe), {x:3,y:4});
  assert.deepEqual(resolveCell(-1,12,globe), {x:7,y:0});
  for (const y of [0,5]) {
    const rules = new Grid(), live = new Grid();
    rules.set(6,y,4);
    live.set(2,y,1);
    assert.equal(evolve(live,rules,globe).get(6,y), 1);
    assert.equal(evolve(live,rules,sheet('torus')).get(6,y), 0);
  }
});
