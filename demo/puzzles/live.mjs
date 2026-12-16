import { addr } from './book.mjs';
import { studio, folded } from './gallery.mjs';

const live = { live: true, trace: [], ports: {}, ticks: Infinity };
const signal = {
  ...live,
  title: 'Dub reactor',
  start: 'C1',
  number: '01 / AUDIO',
  task: 'A plays a broken chord. B opens a resonant filter on loud notes. C sends its own output back through a twelve-block delay.',
  guide:
    'Try 80 in C5 for long echoes, or 0 to cut the loop. Change B5 to sweep the resonance. Click B4 to rewrite the cutoff curve.',
  hint: 'The meter in A3 drives B3, a fast attack and slow release envelope. Each reference costs one block. C1 → C3 → C4 → C8 … C16 → C1 takes 256 ms at 48 kHz. Try =sample(C1,1023) in any blank cell.',
  values: { A5: 32, B5: 76, C5: 52, A6: 140, B6: 72, C6: 12 },
  rules: {
    A1: 'scope(rawmic(),168)',
    B1: 'if A1 then scope(lowpass(A1,B4,B5),43) else 0',
    C1: 'if B1 then scope(mix(B1,C16,68,C5),314) else 0',
    A2: 'if A1 then bars(spectrum(A1),100,168) else 0',
    B2: 'if B1 then bars(spectrum(B1),100,43) else 0',
    C2: 'if C1 then bars(spectrum(C1),100,314) else 0',
    A3: 'gauge(if A1 then rms(A1) else 0,400,168)',
    B3: 'gauge(follow(A3 || 0,B6,C6),400,43)',
    C3: 'scope(C1,304)',
    A4: 'if A1 then blocksize(A1) else 0',
    B4: 'gauge(clamp(A6+B3*A5,40,16000),9000,43)',
    C4: 'scope(C3,282)',
    A7: 'if A1 then sample(A1,1023) else 0',
    B7: 'if B1 then sample(B1,1023) else 0',
    C7: 'if C1 then sample(C1,1023) else 0',
    C8: 'C4',
  },
  labels: [
    ['Input', 'Low-pass', 'Output'],
    ['FFT · input', 'FFT · filtered', 'FFT · output'],
    ['RMS × 1000', 'Envelope', 'Delay · 1'],
    ['Samples / Hz', 'Cutoff · Hz', 'Delay · 2'],
    ['Sensitivity', 'Resonance', 'Feedback %'],
    ['Floor · Hz', 'Attack %', 'Release %'],
    ['Last sample', 'Last sample', 'Last sample'],
  ],
};
for (let row = 9; row <= 16; row++) signal.rules['C' + row] = 'C' + (row - 1);
const light = {
  ...live,
  title: 'Light leaks',
  start: 'C1',
  number: '02 / VIDEO',
  task: 'Subtract the past from the present. B1 finds motion in each color channel. C1 remembers the brightest moving edges as trails.',
  guide:
    'Change C3 from 235 to 200 for short trails, or 255 to paint with motion. B3 changes sensitivity. A4 and B4 move the pixel probe.',
  hint: 'A2 holds yesterday’s frame. Set B1 to =photo(motion(A1,A2,12)) or C1 to =photo(exposure(A1,C3)). Select an image and use Full size to inspect a frozen frame.',
  values: { B3: 3, C3: 235, A4: 480, B4: 270 },
  rules: {
    A1: 'photo(rawcam())',
    B1: 'if A1 then photo(motion(A1,A2,B3)) else 0',
    C1: 'if B1 then photo(exposure(B1,C3)) else 0',
    A2: 'photo(A1)',
    B2: 'photo(B1)',
    C2: 'photo(C1)',
    A3: 'if A1 then blocksize(A1) else 0',
    C4: 'if C1 then blocksize(C1) else 0',
    A5: 'if A1 then pixel(A1,A4,B4) else 0',
    B5: 'if B1 then pixel(B1,A4,B4) else 0',
    C5: 'if C1 then pixel(C1,A4,B4) else 0',
    A6: 'bars(A5,255,168)',
    B6: 'bars(B5,255,43)',
    C6: 'bars(C5,255,314)',
  },
  labels: [
    ['Input', 'Motion', 'Exposure'],
    ['Prior input', 'Prior motion', 'Prior exposure'],
    ['Input size', 'Gain', 'Persistence'],
    ['Probe X', 'Probe Y', 'Output size'],
    ['Input RGBA', 'Motion RGBA', 'Output RGBA'],
    ['Channels', 'Channels', 'Channels'],
  ],
};
const kinetic = {
  ...live,
  title: 'Pinwheel',
  start: 'A10',
  number: '03 / RENDER',
  task: 'The center sends a rotating pulse through eight rings. Each cell borrows a number from a neighbor, then calls the same drawing function in A10.',
  guide:
    'Change C10 to 2 for discs or 3 for color. Try −17 in B10 to reverse the wave. Edit A10 to redraw the whole field with one formula.',
  hint: 'Try =(p) => tile(p,35+mod(p,65),p) in A10. Each disc still passes p on to its neighbors. Type :=180 in a field cell to send a new pulse without deleting its rule.',
  values: { B10: 3, C10: 1, D10: 185 },
  rules: {
    A10: '(p) => if C10 == 1 then vane(p,p,p+D10) else if C10 == 2 then tile(p,25+abs(180-p)*4/10,p+D10) else swatch(p,p+D10,25+abs(180-p)/4)',
  },
  labels: { 9: ['Brush', 'Speed', 'Mode', 'Hue'] },
};
for (let y = 0; y < 9; y++)
  for (let x = 0; x < 9; x++) {
    const dx = Math.sign(4 - x),
      dy = Math.sign(4 - y);
    const source = Math.abs(x - 4) > Math.abs(y - 4) ? `@[${dx},0]` : `@[0,${dy}]`;
    const drift = dx || dy ? (dx ? 23 * dx : -19 * dy) : 'B10';
    kinetic.rules[addr(x, y)] = `if A10 then A10(mod(360+(${source} || 0)+(${drift}),360)) else 0`;
  }
export const sheets = {
  signal,
  light,
  kinetic,
  studio: { ...live, ...studio },
  ring: { ...live, ...folded(false) },
  globe: { ...live, ...folded(true) },
};

// A deterministic input tape, independent of the worksheet's processor.
export const block = 1024,
  rate = 48000;
export function phrase(beat) {
  const pcm = new Float32Array(block);
  for (let i = 0; i < block; i++) {
    const n = beat * block + i,
      step = Math.floor(n / 12288),
      t = (n % 12288) / 48000;
    const hz = [110, 165, 220, 277.18, 329.63, 440, 554.37, 659.25][
      [0, 4, 2, 6, 1, 3, 7, 5, 0, 4, 3, 6, 2, 7, 5, 4][step % 16]
    ];
    const a = t * hz * 2 * Math.PI,
      env = Math.min(1, t * 400) * Math.exp(-t * (step % 3 ? 16 : 8));
    pcm[i] =
      env *
      (0.38 * Math.sin(a) +
        0.21 * Math.sin(1.5 * a) +
        0.13 * Math.sin(4 * a) +
        0.12 * Math.sin(9 * a + 0.7 * Math.sin(30 * a)) +
        0.12 * Math.sin(16 * a));
  }
  return pcm;
}
