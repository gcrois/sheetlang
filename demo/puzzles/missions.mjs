// Blue cells are instruments: their initial state and their programs are fixed,
// not their values. Ports and any spare cells are the player's workspace.
// Targets are independent time series, never formulas loaded into the sheet.
const series = (n, fn) => Array.from({ length: n }, (_, i) => fn(i + 1));
const letters = 'ABCDEFG';
const mod = (n, m) => ((n % m) + m) % m;
function machine(spec) {
  return {
    values: {},
    rules: {},
    ...spec,
    ticks: spec.trace.length,
    start: Object.keys(spec.ports)[0] ?? 'C3',
  };
}

function loop() {
  const pulse = [7, 0, 2, 0, 0, 9, 0],
    values = {},
    rules = {};
  for (let i = 0; i < 7; i++) {
    const id = letters[i] + '3';
    if (id === 'D3') continue;
    values[id] = pulse[i];
    rules[id] = letters[mod(i - 1, 7)] + '3';
  }
  return machine({
    title: 'Dead air',
    success: 'Three laps, no losses. You made a wire out of a rule! Next, make a switch that remembers.',
    values,
    rules,
    ports: { D3: 'broken relay' },
    task: 'Keep 7, 2 and 9 moving right for three laps. Each beat, every box copies its left neighbor. Gold D3 is broken.',
    guide: 'Find the 2 in C3 (column C, row 3). Press Step once. Where should the 2 go?',
    hint: 'E3 uses =D3 to copy D3’s last value. Move both letters one place left: D3 needs =C3. Press Enter, then Run.',
    trace: series(21, (t) => ({ G3: pulse[mod(6 - t, 7)] })),
  });
}

function latch() {
  let light = 0;
  return machine({
    title: 'The night switch',
    values: { A2: 0, B2: 0, A3: 0, B3: 0, D3: 0 },
    rules: {
      A2: 'if A2 == 3 then 0 else A2+1',
      B2: 'if B2 == 6 then 0 else B2+1',
      A3: 'if A2 == 3 then 1 else 0',
      B3: 'if B2 == 6 then 1 else 0',
      D3: 'C3',
    },
    ports: { C3: 'switch · starts off' },
    task: 'A3 and B3 flash a 1. When just one flashes, flip C3 between 0 and 1. Otherwise leave it alone. Lamp D3 follows one beat later.',
    starter: '=if A3 != B3 then 1 else 0',
    experiment: 'Run this detector. Watch D3: the lamp turns on at beat 6. Does it stay on at beat 7?',
    discovery: 'The detector forgets after one beat. In C3, replace the 1 after then with a flip and the 0 after else with a hold. Open Hint for the math.',
    success: 'The lamp stays on between flashes. You just built a one-bit memory.',
    guide: 'Try a flash detector first. != means “different”. If the flashes differ, it gives 1, otherwise 0. Can you make it remember?',
    hint: 'C3 in its own rule means its last value (initially 0). Use 1-C3 to flip it: 1−0 is 1, and 1−1 is 0. Use C3 alone to hold it.',
    trace: series(34, (t) => {
      const beat = t - 2;
      if (beat > 0 && (beat % 4 === 0) !== (beat % 7 === 0)) light = 1 - light;
      return t < 2 ? {} : { D3: light };
    }),
  });
}

function fold() {
  const values = {},
    rules = {};
  for (let i = 0; i < 7; i++) {
    const a = 'A' + (i + 4),
      b = 'B' + (i + 4);
    values[a] = i;
    rules[a] = `if ${a} == 10 then 0 else ${a}+1`;
    rules[b] = `B2(${a})`;
  }
  return machine({
    title: 'Seven mirrors',
    values,
    rules,
    ports: { B2: 'function · one argument' },
    task: 'Seven scanners sweep from 0 to 10. Make every mirror report its scanner’s distance from 5, always positive or zero.',
    starter: '=(x) => x',
    experiment: 'Press Run. The first beat shares the recipe. On beat 2, B4 gets a 1. How far is 1 from 5?',
    discovery: 'The recipe just echoes x. It should turn both 1 and 9 into 4. Edit only the part after the arrow. Try an if like the switch used.',
    success: 'Seven mirrors, one rule. That reusable recipe is called a function.',
    guide: 'One recipe, seven mirrors. In =(x) => x, each mirror puts its own reading into x. The part after the arrow says what to send back.',
    hint: 'Keep =(x) => and use if x < 5 then … else … after the arrow. Subtract the smaller number from the larger one.',
    trace: series(18, (t) =>
      t === 1
        ? {}
        : Object.fromEntries(series(7, (i) => ['B' + (i + 3), Math.abs(((t + i - 2) % 11) - 5)])),
    ),
  });
}

function echoes() {
  const values = {},
    rules = {},
    tone = (i, t) => mod(3 * i + t * i, 17);
  for (let i = 1; i <= 7; i++) {
    const a = 'A' + (i + 3),
      b = 'B' + (i + 3),
      c = 'C' + (i + 3);
    values[a] = tone(i, 0);
    rules[a] = `if ${a}+${i} > 16 then ${a}+${i}-17 else ${a}+${i}`;
    rules[b] = a;
    rules[c] = `B2(${a})`;
  }
  return machine({
    title: 'Local weather',
    ports: { B2: 'shared sensor · one argument' },
    values,
    rules,
    task: 'Each station in C receives a fresh reading from A. Report how far that reading moved since the last sample, keeping the sign. One sensor must work in every row.',
    guide:
      'Start with =(x) => x. Each C cell supplies its own reading as x. Inside the recipe, @[0,-1] means one row above that C cell. How do you reach its left neighbor instead?',
    hint: 'The caller is in C. Its own previous sample is one column left, at @[-1,0]. Subtract that sample from the argument.',
    trace: series(24, (t) =>
      t === 1 ? {} : Object.fromEntries(series(7, (i) => ['C' + (i + 3), tone(i, t - 1) - tone(i, t - 2)])),
    ),
  });
}

// Rotate an irregular sequence past a read head without a JavaScript clock.
function tape(samples) {
  const values = {},
    rules = {};
  samples.forEach((v, i) => {
    values['A' + (i + 3)] = v;
    rules['A' + (i + 3)] = 'A' + (3 + ((i + 1) % samples.length));
  });
  return { values, rules };
}
function courier() {
  const samples = [5, 2, 9, 4, 3, 1, 7, 0, 6, 8, 2],
    { values, rules } = tape(samples);
  Object.assign(rules, { C3: 'B3(A3)', D3: 'C3', E3: 'D3(A3)' });
  return machine({
    title: 'Sealed letters',
    values,
    rules,
    ports: { B3: 'factory · reading → function' },
    task: 'At C3, seal the current digit into a letter. The letter travels via D3. When opened at E3 it must combine the sealed digit (tens) with the new reading (ones).',
    guide:
      'The letter itself must be callable. A lambda can make another lambda: =(a) => (b) => a+b. Inspect D3 as the letters travel.',
    hint: 'B3 is called once with the old digit. Its result is called two beats later with the new digit. Capture the first argument rather than reading A3 twice.',
    trace: series(24, (t) =>
      t < 4 ? {} : { E3: 10 * samples[(t - 3) % samples.length] + samples[(t - 1) % samples.length] },
    ),
  });
}
function router() {
  const bits = [0, 1, 1, 0, 1, 0, 0, 0, 1, 1, 1, 0, 1],
    { values, rules } = tape(bits);
  Object.assign(values, { A1: 0, C3: 5 });
  Object.assign(rules, {
    A1: 'A1+1',
    B6: '(x) => x+3',
    C6: '(x) => x*2',
    C3: 'if A1 < 2 then C3 else B3(C3)',
  });
  let n = 5;
  return machine({
    title: 'Switchyard',
    values,
    rules,
    ports: { B3: 'route a function' },
    task: 'A3 sends instructions: 0 means add three, 1 means double. Route the right machine to the accumulator C3. The first instruction to execute is the one visible at t=1.',
    guide:
      'The two machines live at B6 and C6. C3 calls whatever arrived in B3 on the previous beat. It holds at 5 for two warm-up beats.',
    hint: 'An if can return the function itself. Choose B6 or C6 without parentheses; let C3 supply the argument.',
    trace: series(30, (t) => {
      if (t > 2) n = bits[(t - 2) % bits.length] ? n * 2 : n + 3;
      return { C3: n };
    }),
  });
}
function compose() {
  const values = { A1: 0 },
    rules = {
      A1: 'A1+1',
      A4: '(x) => 16-x',
      A5: '(x) => if x > 11 then x-12 else x+5',
      A6: '(x) => if x > 8 then 2*x-17 else 2*x',
    };
  const ops = [(x) => 16 - x, (x) => (x + 5) % 17, (x) => (2 * x) % 17];
  for (let i = 0; i < 3; i++) {
    const r = i + 4,
      id = 'C' + r;
    values[id] = r;
    rules[id] = `if A1 == 0 then ${id} else B2(A${r},A${4 + ((i + 1) % 3)},${id})`;
  }
  const current = [4, 5, 6];
  return machine({
    title: 'Three passes',
    values,
    rules,
    ports: { B2: 'conductor · f, g, x' },
    task: 'A beam meets the first lens, then the second, then the first again. Three beams in C4:C6 recirculate through different pairs. Conduct all of them with one program.',
    guide:
      'Each caller passes two functions and its own previous value. The first beat lets the lenses form. Watch what happens when you change the order.',
    hint: 'Start with =(f,g,x) => g(f(x)) for two passes. For the third pass, call the first function on the entire result.',
    trace: series(26, (t) =>
      Object.fromEntries(
        current.map((v, i) => {
          const f = ops[i],
            g = ops[(i + 1) % 3];
          if (t > 1) current[i] = f(g(f(v)));
          return ['C' + (i + 4), current[i]];
        }),
      ),
    ),
  });
}
function vault() {
  const samples = [13, 7, 5, 2, 8, 6, 11, 4, 1, 0, 12, 9, 3],
    { values, rules } = tape(samples);
  Object.assign(rules, { C3: 'B3[0]', D3: 'B3[2]', E3: 'B3[5]', F3: 'B3[1]+B3[3]+B3[4]' });
  return machine({
    title: 'Black box',
    values,
    rules,
    ports: { B3: 'memory · six samples' },
    task: 'Keep the six most recent A3 readings in B3, newest first. The recorder samples one number per beat. Four probes inspect different parts of the memory starting at beat 7.',
    guide:
      'A formula can return an array. Try =[A3, B3[0]] for a two-slot queue. Only the oldest reading should fall out each beat.',
    hint: 'Arrays are zero-based. The next array needs one fresh sample and five items from the previous array. C3:F3 read that array one tick later.',
    trace: series(26, (t) => {
      const a = (i) => samples[mod(t - 2 - i, samples.length)];
      return t < 7 ? {} : { C3: a(0), D3: a(2), E3: a(5), F3: a(1) + a(3) + a(4) };
    }),
  });
}

function field(final) {
  const ids = Array.from({ length: 49 }, (_, i) => letters[i % 7] + (4 + Math.floor(i / 7)));
  const values = { A1: 0 },
    rules = { A1: 'A1+1' };
  const seed = final ? [10, 22, 24, 25, 32, 39] : [8, 33];
  for (const [i, id] of ids.entries()) {
    values[id] = Number(seed.includes(i));
    rules[id] = `if A1 == 0 then ${id} else B2()`;
  }
  let board = ids.map((id) => values[id]);
  const trace = series(final ? 26 : 12, (t) => {
    if (t > 1)
      board = board.map((v, i) => {
        const at = (dx, dy) => {
          const x = (i % 7) + dx,
            y = Math.floor(i / 7) + dy;
          return x < 0 || y < 0 || x > 6 || y > 6 ? 0 : board[y * 7 + x];
        };
        if (final) return t % 2 === 0 ? at(-1, 0) ^ at(1, 0) : at(0, -1) ^ at(0, 1);
        if (v) return 2;
        return [at(-1, 0), at(1, 0), at(0, 1), at(0, -1)].includes(1) ? 1 : 0;
      });
    return Object.fromEntries(ids.map((id, i) => [id, board[i]]));
  });
  // The one-cell halo is part of the fixed, dark boundary. Outside the top
  // and bottom rows or right edge, a helper cell could otherwise inject light.
  const border = [...letters].flatMap((c) => [c + '3', c + '11']).concat(series(9, (i) => 'H' + (i + 2)));
  return machine({
    values,
    rules,
    trace,
    field: ids,
    border,
    ports: { B2: final ? 'broadcast a changing rule' : 'shared rule · no arguments' },
    ...(final
      ? {
          title: 'Changing tides',
          task: 'The field has two seasons. On even beats a light turns on if its east and west neighbors differ. On odd beats compare north and south instead. Outside is dark. Beat 1 holds the seed.',
          guide:
            'All 49 lights call yesterday’s B2. Try making B2 alternate between two lambdas. A1 is the clock. The rule you send at t=0 first acts on beat 2.',
          hint: 'Use if A1/2*2 == A1 then (() => …) else (() => …). Inside each lambda compare two offsets with !=. Use (@[-1,0] || 0) to turn an absent neighbor into zero.',
        }
      : {
          title: 'Fireflies',
          task: 'Two fireflies light up in A4:G10. A dark cell (0) flashes (1) if a neighbor to the north, south, east or west flashed last beat. A used light cools to 2 forever. Recreate the whole wave.',
          guide:
            'All 49 cells call B2() at their own position after a one-beat warm-up. The edge is surrounded by blank cells. Keep that border clear.',
          hint: 'Start with =() => if @[0,0] then 2 else … . Check each of the four neighbors for == 1, joined with ||. A sum alone cannot distinguish two flashes from one cooled cell.',
        }),
  });
}
export const missions = [
  loop(),
  latch(),
  fold(),
  echoes(),
  courier(),
  router(),
  compose(),
  vault(),
  field(false),
  field(true),
  sideband(),
];

function sideband() {
  const melody = [4, 0, 2, 7, -3, 0, -5, 1],
    noise = [12, -5, 17, 4, 0, 11, -6, 14];
  const channel = (sign) => melody.map((x, i) => noise[i] + sign * x);
  return machine({
    title: 'Ghost channel',
    module: 'dsp',
    ports: {},
    values: { A2: 1, A3: channel(1)[0], B3: channel(-1)[0] },
    rules: {
      A2: 'if A2 == 7 then 0 else A2+1',
      A3: `[${channel(1)}][A2]`,
      B3: `[${channel(-1)}][A2]`,
      C3: 'mono(A3,B3)',
      C4: 'mono(B3,A3)',
    },
    task: 'A pirate broadcast hides a melody in stereo. A3 carries noise plus music. B3 carries the same noise minus music. Recover the music in C3 and its mirror in C4.',
    guide:
      'Both mixers are sealed. Open dsp in the import row, duplicate it, then edit mono in B1. Save your copy and import it. Run the receiver.',
    hint: 'Adding the channels cancels the music. What cancels the noise? Watch the amplitude: you want one copy of the melody, not two.',
    trace: series(24, (t) => ({ C3: melody[(t - 1) % 8], C4: -melody[(t - 1) % 8] })),
  });
}
