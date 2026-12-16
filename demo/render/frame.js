// Each renderer gets a fresh, opaque origin. The parent passes data, not worksheet access.
const root = document.getElementById('root');
function fail(error) {
  const pre = document.createElement('pre');
  pre.textContent = error.message ?? String(error);
  root.replaceChildren(pre);
}

function html(source) {
  const template = document.createElement('template');
  template.innerHTML = source;
  for (const tag of template.content.querySelectorAll('meta,base,script,iframe,object,embed,link'))
    tag.remove();
  root.replaceChildren(template.content);
  const nodes = document.createTreeWalker(root, NodeFilter.SHOW_TEXT);
  const slots = [];
  while (nodes.nextNode()) {
    const node = nodes.currentNode,
      text = node.data;
    if (text.includes('{{value}}'))
      slots.push((value) => (node.data = text.replaceAll('{{value}}', () => value)));
  }
  return (value) => {
    for (const update of slots) update(value);
  };
}

function shader(source) {
  const canvas = document.createElement('canvas');
  root.style.display = 'block';
  root.replaceChildren(canvas);
  const gl = canvas.getContext('webgl2', { alpha: false, antialias: false });
  if (!gl) throw Error('This shader requires WebGL 2.');
  const program = gl.createProgram();
  function compile(type, code) {
    const part = gl.createShader(type);
    gl.shaderSource(part, '#version 300 es\n' + code);
    gl.compileShader(part);
    if (!gl.getShaderParameter(part, gl.COMPILE_STATUS)) throw Error(gl.getShaderInfoLog(part));
    gl.attachShader(program, part);
    gl.deleteShader(part);
  }
  compile(
    gl.VERTEX_SHADER,
    `void main() {
    vec2 p = vec2((gl_VertexID << 1) & 2, gl_VertexID & 2);
    gl_Position = vec4(p * 2. - 1., 0., 1.);
  }`,
  );
  compile(
    gl.FRAGMENT_SHADER,
    `precision highp float;
    uniform vec2 resolution;
    uniform float time, value;
    out vec4 color;
    vec4 shade(vec2 uv) {
    #line 1
    ${source}
    }
    void main() { color = shade(gl_FragCoord.xy / resolution); }`,
  );
  gl.linkProgram(program);
  if (!gl.getProgramParameter(program, gl.LINK_STATUS)) throw Error(gl.getProgramInfoLog(program));
  gl.useProgram(program);
  const resolution = gl.getUniformLocation(program, 'resolution');
  const time = gl.getUniformLocation(program, 'time');
  const input = gl.getUniformLocation(program, 'value');
  new ResizeObserver(() => {
    const scale = Math.min(devicePixelRatio, 2);
    canvas.width = Math.max(1, Math.round(innerWidth * scale));
    canvas.height = Math.max(1, Math.round(innerHeight * scale));
    gl.viewport(0, 0, canvas.width, canvas.height);
    gl.uniform2f(resolution, canvas.width, canvas.height);
  }).observe(root);
  function draw(now) {
    gl.uniform1f(time, now / 1000);
    gl.drawArrays(gl.TRIANGLES, 0, 3);
    requestAnimationFrame(draw);
  }
  requestAnimationFrame(draw);
  return (value) => gl.uniform1f(input, Number(value) || 0);
}

async function react(source) {
  await new Promise((resolve, reject) => {
    const script = document.createElement('script');
    script.src = '../pkg/react.js';
    script.onload = resolve;
    script.onerror = () => reject(Error('Run node web/build-render.mjs to bundle React.'));
    document.head.append(script);
  });
  return SheetReact.component(root, source, fail);
}

async function start(event) {
  if (self === parent || self.origin !== 'null' || event.source !== parent || !event.ports[0]) return;
  removeEventListener('message', start);
  const [kind, source, css] = event.data;
  const channel = event.ports[0];
  try {
    document.getElementById('custom').textContent = css;
    const update = kind === 'shader' ? shader(source) : kind === 'react' ? await react(source) : html(source);
    channel.onmessage = ({ data }) => {
      document.documentElement.style.setProperty('--value', Number(data) || 0);
      update(data);
    };
  } catch (error) {
    fail(error);
  }
}
addEventListener('message', start);
