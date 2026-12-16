import { program } from '../render/program.mjs';
import { drawMesh } from '../mesh.mjs';

// The host understands the drawing protocol, never worksheet source or cell roles.
const surface = () => document.createElement('canvas');
let staging;
export function frame(sheet, id) {
  const pixels = sheet.cell_pixels(id);
  if (!pixels) return;
  const width = parseInt(sheet.get_value(id)),
    height = pixels.length / (4 * width);
  staging ??= surface();
  if (staging.width !== width || staging.height !== height) {
    staging.width = width;
    staging.height = height;
  }
  staging
    .getContext('2d')
    .putImageData(
      new ImageData(new Uint8ClampedArray(pixels.buffer, pixels.byteOffset, pixels.length), width, height),
      0,
      0,
    );
  return staging;
}
function series(text) {
  try {
    const xs = JSON.parse(text);
    if (Array.isArray(xs) && xs.every(Number.isFinite)) return xs;
  } catch {}
}
const fraction = (x) => Math.max(0, Math.min(1, x));
const scenes = new WeakMap();
let expanded;
function redraw(scene) {
  drawMesh(scene.canvas, scene.matrix, scene.points, scene);
  if (expanded === scene)
    drawMesh(document.querySelector('#meshDialog canvas'), scene.matrix, scene.points, scene);
}
function rotate(canvas, scene) {
  canvas.onpointerdown = (e) => {
    if (e.button !== 0) return;
    e.stopPropagation();
    e.preventDefault();
    canvas.setPointerCapture(e.pointerId);
    let x = e.clientX,
      y = e.clientY;
    canvas.onpointermove = (move) => {
      scene.yaw += (move.clientX - x) * 0.012;
      scene.pitch -= (move.clientY - y) * 0.012;
      x = move.clientX;
      y = move.clientY;
      redraw(scene);
    };
    canvas.onlostpointercapture = () => {
      canvas.onpointermove = null;
    };
  };
}
export function expandMesh(source) {
  const scene = scenes.get(source);
  if (!scene) return;
  const dialog = document.getElementById('meshDialog'),
    target = dialog.querySelector('canvas');
  expanded = scene;
  rotate(target, scene);
  dialog.onclose = () => {
    expanded = null;
    target.onpointerdown = null;
  };
  dialog.showModal();
  redraw(scene);
}
function draw(canvas, sheet, id, value, [kind, a, b]) {
  const ctx = canvas.getContext('2d'),
    w = canvas.width,
    h = canvas.height,
    d = Math.min(w, h),
    hue = kind === 2 || kind === 7 ? a : b;
  ctx.fillStyle = '#101933';
  ctx.fillRect(0, 0, w, h);
  ctx.fillStyle = ctx.strokeStyle = `hsl(${hue} 91% 67%)`;
  switch (kind) {
    case 1: {
      if (!Number.isFinite(+value)) return false;
      ctx.fillRect(0, h * 0.76, w * fraction(+value / Math.max(1, a)), h * 0.24);
      ctx.font = `bold ${Math.min(34, h * 0.52)}px monospace`;
      ctx.textAlign = 'right';
      ctx.fillText(value, w - 12, h * 0.59);
      break;
    }
    case 2: {
      const pcm = sheet.cell_audio(id),
        xs = pcm ?? series(value);
      if (!xs?.length) return false;
      const mid = h / 2,
        scale = (0.47 * h) / (pcm ? 1 : xs.reduce((m, x) => Math.max(m, Math.abs(x)), 1));
      ctx.fillStyle = '#33415c';
      ctx.fillRect(0, mid, w, 2);
      ctx.beginPath();
      ctx.lineWidth = 2;
      // Preserve narrow transients when a pixel covers many samples.
      if (xs.length > w) {
        for (let x = 0, i = 0; x < w; x++) {
          let lo = xs[i],
            hi = lo;
          while (i < ((x + 1) * xs.length) / w) {
            lo = Math.min(lo, xs[i]);
            hi = Math.max(hi, xs[i++]);
          }
          ctx.moveTo(x, mid - lo * scale + 1);
          ctx.lineTo(x, mid - hi * scale - 1);
        }
      } else xs.forEach((v, i) => ctx.lineTo((i * w) / Math.max(1, xs.length - 1), mid - v * scale));
      ctx.stroke();
      break;
    }
    case 3: {
      const xs = series(value);
      if (!xs?.length) return false;
      const step = w / xs.length;
      xs.forEach((v, i) => {
        ctx.fillStyle = `hsl(${hue + (i * 48) / xs.length} 89% 66%)`;
        ctx.fillRect(i * step, h, Math.max(1, step * 0.8), -h * fraction(v / Math.max(1, a)));
      });
      break;
    }
    case 4: {
      ctx.save();
      ctx.translate(w / 2, h / 2);
      ctx.rotate((a * Math.PI) / 180);
      ctx.scale(d, d);
      ctx.beginPath();
      ctx.moveTo(-0.41, -0.04);
      ctx.lineTo(0.22, -0.145);
      ctx.lineTo(0.425, 0);
      ctx.lineTo(0.22, 0.145);
      ctx.lineTo(-0.41, 0.04);
      ctx.fill();
      ctx.fillStyle = 'white';
      ctx.beginPath();
      ctx.arc(0.24, 0, 0.056, 0, 2 * Math.PI);
      ctx.fill();
      ctx.restore();
      break;
    }
    case 5:
      ctx.beginPath();
      ctx.arc(w / 2, h / 2, (d * fraction(a / 100)) / 2, 0, Math.PI * 2);
      ctx.fill();
      break;
    case 6: {
      const image = frame(sheet, id);
      if (!image) return false;
      const scale = Math.min(w / image.width, h / image.height),
        iw = image.width * scale,
        ih = image.height * scale;
      ctx.drawImage(image, (w - iw) / 2, (h - ih) / 2, iw, ih);
      break;
    }
    case 7:
      ctx.fillStyle = `hsl(${a} 83% ${b}%)`;
      ctx.fillRect(0, 0, w, h);
      break;
    case 8: {
      try {
        const matrix = JSON.parse(value),
          cols = matrix[0]?.length;
        if (
          !cols ||
          !matrix.every((row) => Array.isArray(row) && row.length === cols && row.every(Number.isFinite))
        )
          throw Error('Expected a rectangular matrix of hues.');
        let scene = scenes.get(canvas);
        if (!scene) {
          scene = { canvas, yaw: -0.45, pitch: 0.68 };
          scenes.set(canvas, scene);
          canvas.classList.add('mesh');
          rotate(canvas, scene);
        }
        scene.points = sheet.surface_vertices(id, cols, matrix.length);
        scene.matrix = matrix;
        redraw(scene);
      } catch (error) {
        ctx.font = '18px monospace';
        ctx.fillStyle = '#ffc2bb';
        ctx.fillText(error.message ?? String(error), 8, h / 2, w - 16);
      }
      break;
    }
    default:
      return false;
  }
  return true;
}
const resize = new ResizeObserver((entries) => {
  for (const { target, contentRect: r } of entries) {
    const w = Math.round(r.width * 2),
      h = Math.round(r.height * 2);
    if (!w || !h || (target.width === w && target.height === h)) continue;
    const prev = surface();
    prev.width = target.width;
    prev.height = target.height;
    prev.getContext('2d').drawImage(target, 0, 0);
    target.width = w;
    target.height = h;
    target.getContext('2d').drawImage(prev, 0, 0, w, h);
  }
});
export function paint(td, sheet, id, value, rule) {
  const ready = rule && !value.startsWith('#ERR');
  const style = ready && sheet.cell_style(id);
  program(td, ready && !style && sheet.cell_renderer(id), value);
  let canvas = td.querySelector('canvas');
  if (canvas && scenes.has(canvas) && style?.[0] !== 8) {
    if (expanded === scenes.get(canvas)) document.getElementById('meshDialog').close();
    resize.unobserve(canvas);
    canvas.remove();
    canvas = null;
  }
  if (style && !canvas) {
    canvas = surface();
    canvas.setAttribute('aria-hidden', 'true');
    td.append(canvas);
    resize.observe(canvas);
  }
  if (canvas && (!style || !draw(canvas, sheet, id, value, style))) {
    resize.unobserve(canvas);
    canvas.remove();
  }
}
