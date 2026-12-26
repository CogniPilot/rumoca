// ENU geometry shared by the host scene and the standalone Modelica viewport.
const identity = [0, 0, 0, 1, 0, 0, 0];

function part(color, position, triangle) {
  const normal = new Float32Array(position.length);
  for (let i = 2; i < normal.length; i += 3) normal[i] = 1;
  return {slot: -1, local: identity, parent: identity, normal,
    color: [...color.slice(1).match(/../g).map(hex => (parseInt(hex, 16) / 255) ** 2.2), 1],
    position: new Float32Array(position), triangle: new Uint32Array(triangle)};
}

export function ground({size, color, grid}, height = -.012) {
  const r = size / 2, z = height;
  const floor = part(color, [-r, -r, z, r, -r, z, r, r, z, -r, r, z], [0, 1, 2, 0, 2, 3]);
  if (!(grid?.size > 0 && grid.spacing > 0)) return [floor];
  const radius = grid.size / 2, count = Math.min(500, Math.floor(radius / grid.spacing));
  const lines = [[], []], axes = [[], []];
  function strip([positions, triangles], x, y, endX, endY) {
    const first = positions.length / 3, top = height + .01;
    positions.push(x, y, top, endX, y, top, endX, endY, top, x, endY, top);
    triangles.push(first, first + 1, first + 2, first, first + 2, first + 3);
  }
  for (let i = -count; i <= count; i++) {
    const p = i * grid.spacing, width = i ? .012 : .025;
    const target = i ? lines : axes;
    strip(target, -radius, p - width, radius, p + width);
    strip(target, p - width, -radius, p + width, radius);
  }
  const parts = [floor, part(grid.center ?? grid.color, ...axes)];
  if (count) parts.push(part(grid.color, ...lines));
  return parts;
}
