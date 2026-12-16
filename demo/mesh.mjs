// The sheet supplies unrotated XYZ points. The camera, lighting and hit testing
// all use the same projected faces, regardless of the embedding function.
export function project(points, cols, rows, width, height, { yaw, pitch, zoom = 1 }) {
  const ca = Math.cos(yaw),
    sa = Math.sin(yaw),
    cb = Math.cos(pitch),
    sb = Math.sin(pitch);
  const radius = Math.min(width, height) * 0.46 * zoom;
  const vertices = [];
  for (let i = 0; i < points.length; i += 3) {
    const x = points[i],
      y = points[i + 1],
      z = points[i + 2];
    const depth = z * ca - x * sa;
    vertices.push({ x: x * ca + z * sa, y: y * cb - depth * sb, z: y * sb + depth * cb });
  }
  const faces = [];
  for (let y = 0; y < rows; y++)
    for (let x = 0; x < cols; x++) {
      const i = y * (cols + 1) + x;
      const a = vertices[i],
        b = vertices[i + 1],
        c = vertices[i + cols + 2],
        d = vertices[i + cols + 1];
      // Cross the diagonals, not two adjacent edges: one edge collapses at a pole.
      const u = [c.x - a.x, c.y - a.y, c.z - a.z],
        v = [d.x - b.x, d.y - b.y, d.z - b.z];
      const nz = u[0] * v[1] - u[1] * v[0];
      if (nz <= 0) continue;
      const nx = u[1] * v[2] - u[2] * v[1],
        ny = u[2] * v[0] - u[0] * v[2];
      const length = Math.hypot(nx, ny, nz);
      const light = Math.max(0, (-0.35 * nx - 0.56 * ny + 0.73 * nz) / length);
      const shade = Math.round(light * 23 + (nz / length) * 12);
      const path = new Path2D();
      for (const p of [a, b, c, d]) path.lineTo(width / 2 + p.x * radius, height / 2 + p.y * radius);
      path.closePath();
      faces.push({
        x,
        y,
        path,
        depth: (a.z + b.z + c.z + d.z) / 4,
        base: `rgb(${15 + shade} ${23 + shade} ${44 + shade * 1.4})`,
        shadow: 0.44 - 0.25 * light - (0.18 * nz) / length,
      });
    }
  return faces.sort((a, b) => a.depth - b.depth);
}

export function drawMesh(canvas, matrix, points, orbit) {
  const ctx = canvas.getContext('2d'),
    { width, height } = canvas;
  ctx.fillStyle = '#101933';
  ctx.fillRect(0, 0, width, height);
  ctx.lineWidth = Math.max(0.7, width / 600);
  ctx.strokeStyle = '#101933a0';
  for (const { x, y, path, shadow } of project(
    points,
    matrix[0].length,
    matrix.length,
    width,
    height,
    orbit,
  )) {
    ctx.fillStyle = `hsl(${matrix[y][x]} 90% ${64 - shadow * 56}%)`;
    ctx.fill(path);
    ctx.stroke(path);
  }
}
