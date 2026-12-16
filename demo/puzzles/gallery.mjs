import { addr } from './book.mjs';

// All source cells are ordinary quoted SheetLang strings, editable from the formula bar.
export const studio = {
  title: 'Control room',
  number: '04 / RENDER',
  start: 'A1',
  task: 'Three instruments share one clock. A1 combines two HTML fragments, B1 is a React component and C1 runs a fragment shader.',
  guide:
    'Change A3 to set the speed, or replace A2 with 75. Select B1, then click the card to hold its reading. Edit row 4 to change the renderers themselves.',
  hint: 'Try =present(A2,stitch(A6,A5)) in A1 to reverse the fragments. D2 adds the three instruments: it sees numbers, not pixels.',
  values: { A3: 1 },
  rules: {
    A1: 'if A5 && A6 then present(A2,stitch(A5,A6)) else 0',
    B1: 'if B4 then react(B2,B4,B5) else 0',
    C1: 'if C4 then shader(C2,C4) else 0',
    A2: '50+sine(B3)/20',
    B2: '50+sine(B3+120)/20',
    C2: '50+sine(B3+240)/20',
    D2: 'sum(A1:C1)',
    B3: 'mod((here() || 0)+A3,360)',
    A4: JSON.stringify(
      'b{font:700 23vh system-ui} i{display:block;width:70vw;height:12vh;border-radius:8px;background:linear-gradient(90deg,#79ffdc calc(var(--value)*1%),#34435f 0)}',
    ),
    A5: 'if A4 then fragment("<b>{{value}}%</b><i></i>",A4) else 0',
    A6: 'fragment("<small>CAPACITY</small>","#root{justify-items:center;gap:6vh}small{letter-spacing:.2em;color:#79ffdc}")',
    B4: JSON.stringify(
      "const [hold,set]=React.useState(null);return h('button',{onClick:()=>set(hold===null?value:null)},hold===null?'LIVE':'HELD',h('b',null,hold??value))",
    ),
    B5: JSON.stringify(
      'button{cursor:pointer;background:#e5ceff;color:#412a66;border:0;border-radius:6vh;width:76vw;height:72vh;letter-spacing:.2em}b{display:block;font:700 28vh system-ui}',
    ),
    C4: JSON.stringify(
      'vec2 p=uv-.5; float r=length(p); float a=atan(p.y,p.x); float k=cos(45.*r-value*.1+4.*a); return vec4(.6+.4*k,.32+.3*k,.55+.35*sin(a+time),1.);',
    ),
  },
  labels: [
    ['HTML + CSS', 'React · click to hold', 'GLSL'],
    ['Capacity', 'Level', 'Phase', 'Sum'],
    ['Speed', 'Clock'],
    ['Meter CSS', 'Component', 'Fragment shader'],
    ['Meter', 'Component CSS'],
    ['Caption'],
  ],
};

export function folded(globe) {
  const sheet = {
    title: globe ? 'Polar lights' : 'Chroma loop',
    number: globe ? '06 / SPHERE' : '05 / TORUS',
    start: 'A1',
    surface: true,
    task: globe
      ? 'Bands cross the poles and return on the opposite meridian. A1 wraps B4:K13 onto a globe.'
      : 'Ten circular delay lines run across B4:K13. A1 folds their hues around a torus.',
    guide:
      'Drag the preview to rotate. Change B1 to =sphere, =tube(160) or =(u,v) => torus(u,v+2*u). Only the geometry changes. C1 sets beats per shift.',
    hint: 'Enter :=30 in a colored cell to send a new hue along its path. A2 sums the numbers through A1. Open render in the imports row to inspect the math or fork it.',
    values: { C1: 12 },
    rules: {
      A1: 'if B1 then embed(B4:K13,B1) else 0',
      B1: globe ? 'sphere' : 'torus',
      A2: 'sum(A1)',
      B2: 'mod((here() || 0)+1,max(1,C1))',
      C2: '(p) => swatch(p,p,56)',
    },
    labels: [
      ['Embedding · drag to turn', 'Shape', 'Period'],
      ['Sum through A1', 'Clock', 'Brush'],
    ],
  };
  for (let y = 0; y < 10; y++)
    for (let x = 0; x < 10; x++) {
      const id = addr(x + 1, y + 3);
      const row = y + (x < 5 ? -1 : 1);
      const prior = !globe
        ? addr(((x + 9) % 10) + 1, y + 3)
        : row < 0 || row > 9
          ? addr(((x + 5) % 10) + 1, y + 3)
          : addr(x + 1, row + 3);
      sheet.values[id] = globe ? (18 * (x < 5 ? y : 19 - y) + 15 * (x % 5)) % 360 : (36 * x + 21 * y) % 360;
      sheet.rules[id] = `if C2 then C2(if B2 then here() else ${prior}) else here()`;
    }
  return sheet;
}
