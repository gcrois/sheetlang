// The same clamped-edge 3×3 kernel runs on a WebGL texture or on the CPU.
export function unpack(value) {
  const [m, k, scale, bias] = value;
  const w = m?.[0]?.length,
    h = m?.length;
  if (
    !w ||
    !h ||
    w * h > 65536 ||
    !Array.isArray(m) ||
    !m.every((row) => Array.isArray(row) && row.length === w && row.every(Number.isInteger)) ||
    !Array.isArray(k) ||
    k.length !== 9 ||
    !k.every(Number.isInteger) ||
    !Number.isInteger(scale) ||
    !scale ||
    !Number.isInteger(bias)
  )
    throw Error('B1 needs display(matrix, nine weights, nonzero divisor, bias).');
  return { w, h, bytes: new Uint8ClampedArray(m.flat()), k, scale, bias };
}
export function convolve({ w, h, bytes, k, scale, bias }) {
  const gray = new Uint8ClampedArray(w * h);
  for (let y = 0; y < h; y++)
    for (let x = 0; x < w; x++) {
      let sum = 0;
      for (let j = 0; j < 9; j++) {
        const px = Math.min(w - 1, Math.max(0, x + (j % 3) - 1)),
          py = Math.min(h - 1, Math.max(0, y + Math.floor(j / 3) - 1));
        sum += k[j] * bytes[py * w + px];
      }
      gray[y * w + x] = sum / scale + bias;
    }
  return gray;
}
function cpu(canvas) {
  const ctx = canvas.getContext('2d');
  return {
    name: 'CPU',
    draw(frame) {
      const { w, h } = frame;
      canvas.width = w;
      canvas.height = h;
      const image = ctx.createImageData(w, h);
      convolve(frame).forEach((x, i) => image.data.set([x, x, x, 255], 4 * i));
      ctx.putImageData(image, 0, 0);
    },
  };
}
function gpu(gl) {
  const program = gl.createProgram();
  function attach(type, source) {
    const shader = gl.createShader(type);
    gl.shaderSource(shader, source);
    gl.compileShader(shader);
    if (!gl.getShaderParameter(shader, gl.COMPILE_STATUS)) throw Error(gl.getShaderInfoLog(shader));
    gl.attachShader(program, shader);
    gl.deleteShader(shader);
  }
  attach(
    gl.VERTEX_SHADER,
    `#version 300 es
    void main(){
      vec2 corner=vec2(gl_VertexID==1?3.0:-1.0,gl_VertexID==2?3.0:-1.0);
      gl_Position=vec4(corner,0.,1.);
    }`,
  );
  attach(
    gl.FRAGMENT_SHADER,
    `#version 300 es
    precision highp float;
    uniform highp sampler2D frame;
    uniform float weights[9],scale,bias;
    out vec4 color;
    void main(){
      ivec2 size=textureSize(frame,0), p=ivec2(gl_FragCoord.xy);
      p.y=size.y-p.y-1;
      float sum=0.;
      for(int i=0;i<9;i++) {
        ivec2 q=clamp(p+ivec2(i%3-1,i/3-1),ivec2(0),size-1);
        sum+=texelFetch(frame,q,0).r*weights[i];
      }
      color=vec4(vec3(sum/scale+bias/255.),1.);
    }`,
  );
  gl.linkProgram(program);
  if (!gl.getProgramParameter(program, gl.LINK_STATUS)) throw Error(gl.getProgramInfoLog(program));
  gl.useProgram(program);
  gl.bindTexture(gl.TEXTURE_2D, gl.createTexture());
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, gl.NEAREST);
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, gl.NEAREST);
  gl.pixelStorei(gl.UNPACK_ALIGNMENT, 1);
  const loc = (name) => gl.getUniformLocation(program, name);
  return {
    name: 'WebGL 2',
    draw({ w, h, bytes, k, scale, bias }) {
      if (gl.isContextLost()) throw Error('WebGL context lost');
      if (gl.canvas.width !== w || gl.canvas.height !== h) {
        gl.canvas.width = w;
        gl.canvas.height = h;
      }
      gl.viewport(0, 0, w, h);
      gl.texImage2D(gl.TEXTURE_2D, 0, gl.R8, w, h, 0, gl.RED, gl.UNSIGNED_BYTE, bytes);
      gl.uniform1fv(loc('weights[0]'), k);
      gl.uniform1f(loc('scale'), scale);
      gl.uniform1f(loc('bias'), bias);
      gl.drawArrays(gl.TRIANGLES, 0, 3);
    },
  };
}
export function display(container) {
  let renderer;
  const canvas = document.createElement('canvas');
  try {
    renderer = gpu(canvas.getContext('webgl2', { antialias: false }));
    container.replaceChildren(canvas);
  } catch {
    /* WebGL may be disabled. */
  }
  return (frame) => {
    if (renderer)
      try {
        renderer.draw(frame);
        return renderer.name;
      } catch {
        renderer = null;
      }
    const fallback = document.createElement('canvas');
    container.replaceChildren(fallback);
    renderer = cpu(fallback);
    renderer.draw(frame);
    return renderer.name;
  };
}
