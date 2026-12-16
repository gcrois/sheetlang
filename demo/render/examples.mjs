import { Sheet } from '../pkg/sheetlang.js';
import { command, expression } from '../puzzles/book.mjs';

export function buildSheet(value, cells) {
  const sheet = new Sheet();
  let cell = 'A1';
  try {
    command(sheet, 'import render');
    command(sheet, 'mode immediate');
    sheet.set_formula(cell, String(value));
    for (const [id, text] of Object.entries(cells)) {
      cell = id;
      const code = id.startsWith('B') ? JSON.stringify(text) : text.trim().replace(/^=/, '');
      sheet.set_formula(id, expression(code, 40));
      const result = sheet.get_value(id);
      if (result.startsWith('#ERR')) throw Error(result);
    }
    sheet.set_formula('E1', 'D1 * 2');
    return sheet;
  } catch (e) {
    sheet.free();
    throw Error(`${cell}: ${e.message ?? e}`);
  }
}

// Text editors write ordinary SheetLang string literals. The last cell is a formula.
export const examples = {
  html: {
    label: 'HTML + CSS',
    title: 'Two fragments, one cell',
    description:
      'The dial and its caption each bring their own markup and CSS. Compose them in either order, or put just one in D1.',
    value: 72,
    cells: {
      B1: ['Dial · HTML', '<div class="dial">\n  <div class="face">{{value}}<small>%</small></div>\n</div>'],
      B2: [
        'Dial · CSS',
        `#root {
  gap: 1.4rem;
  justify-items: center;
  background: radial-gradient(ellipse at top, #21484a, #101b27 80%);
}
.dial {
  --arc: calc(var(--value) * 1%);
  width: min(55vh, 68vw);
  aspect-ratio: 1;
  padding: 4%;
  border-radius: 50%;
  background: conic-gradient(#80f6c6, #e8ff86 var(--arc), #426164 var(--arc));
  box-shadow: 0 0 60px #7fffbb22;
}
.face {
  height: 100%; border-radius: 50%;
  display: flex; justify-content: center; align-items: center;
  background: #11252c;
  font: 600 min(19vh, 20vw) system-ui;
  letter-spacing: -.07em;
}
small { font-size: .38em; color: #baffb6; }`,
      ],
      B3: [
        'Caption · HTML',
        '<div class="caption">\n  <b>GREENHOUSE 03</b>\n  <span>Relative humidity · {{value}}%</span>\n</div>',
      ],
      B4: [
        'Caption · CSS',
        `.caption { text-align: center; }
.caption b {
  display: block; margin-bottom: 8px;
  color: #baffb6; font: bold 13px monospace;
  letter-spacing: .2em;
}
.caption span { color: #d4e5ef; font-size: 16px; }`,
      ],
      C1: ['Dial', 'fragment(B1,B2)'],
      C2: ['Caption', 'fragment(B3,B4)'],
      D1: ['Renderer', 'present(A1,stitch(C1,C2))'],
    },
    focus: 'B2',
  },
  shader: {
    label: 'Shader',
    title: 'A field of moving contours',
    description:
      'Write the body of a GLSL fragment function. Each pixel gets uv, resolution, elapsed time in seconds, and the numeric value of A1. Try changing the palette or the shape of the waves.',
    value: 36,
    cells: {
      B1: [
        'GLSL',
        `vec2 p = (uv - .5) * resolution / resolution.y;
float t = time * .45;
float density = 5. + .25 * value;
for (int i = 1; i <= 4; i++) {
  float n = float(i);
  p += .16 / n * sin(n * 5. * p.yx + t + vec2(0., 1.7));
}
float d = length(p) * density - t;
vec3 ink = .54 + .44 * cos(
  vec3(0., 2.1, 4.2) + 4. * p.x + 3. * p.y + t
);
float line = 1. - smoothstep(.01, .09, abs(fract(d) - .5));
return vec4(ink * (.22 + .85 * line) + .1 * ink * sin(6.28 * d), 1.);`,
      ],
      D1: ['Renderer', 'shader(A1,B1)'],
    },
    focus: 'B1',
  },
  react: {
    label: 'React',
    title: 'A component with memory',
    description:
      'Click the card to hold a reading, then move A1. The component keeps its own React state while the worksheet value changes. Use h as shorthand for React.createElement.',
    value: 68,
    cells: {
      B1: [
        'Component',
        `const [held, setHeld] = React.useState(null);
const n = held ?? value;
return h('button', {
  onClick: () => setHeld(held === null ? value : null)
},
  h('header', null, 'LEVEL', held === null ? '  /  LIVE' : '  /  HOLD'),
  h('strong', null, n),
  h('section', null, Array.from({length: 20}, (_, i) =>
    h('i', { key: i, className: i * 5 < n ? 'on' : '' })
  )),
  h('footer', null, held === null ? 'Click to hold' : 'Click to release')
);`,
      ],
      B2: [
        'CSS',
        `#root { background: #31234d; }
button {
  cursor: pointer; width: min(78vw, 430px);
  background: #f6eaff; color: #291343;
  border: 0; border-radius: 20px;
  padding: 7%; text-align: left;
  box-shadow: 0 12px 0 #160d28;
}
header, footer { font: 600 14px monospace; }
strong { font: 750 min(21vh, 18vw) system-ui; letter-spacing: -.08em; }
section { display: flex; gap: 1%; margin: 6px 0 24px; }
i { flex: 1; height: 12vh; background: #dfd1ee; border-radius: 4px; }
i.on { background: #8046fa; }
i.on:nth-last-child(-n+5) { background: #fc5839; }`,
      ],
      D1: ['Renderer', 'react(A1,B1,B2)'],
    },
    focus: 'B1',
  },
};
