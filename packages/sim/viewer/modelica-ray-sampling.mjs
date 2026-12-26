import {Matrix4, Vector4} from './vendor/three.module.mjs';

export const rayCoverageTile = 8;

// Only pixels near a declared thin drawable need additional primary samples.
export function rayCoverageTiles() {
  let tiles = new Uint32Array();
  const project = new Matrix4();
  const first = new Vector4(), next = new Vector4();
  const start = new Vector4(), end = new Vector4();
  return (objects, camera, width, height) => {
    const columns = Math.ceil(width / rayCoverageTile), rows = Math.ceil(height / rayCoverageTile);
    if (tiles.length !== rows * columns) tiles = new Uint32Array(rows * columns);
    else tiles.fill(0);
    const screenX = point => (point.x / point.w + 1) * width / 2;
    const screenY = point => (1 - point.y / point.w) * height / 2;
    for (const {mesh, world = mesh.matrixWorld} of objects) {
      const path = mesh.userData.coveragePath;
      if (!path?.length) continue;
      project.multiplyMatrices(camera.projectionMatrix, camera.matrixWorldInverse).multiply(world);
      first.set(path[0], path[1], path[2], 1).applyMatrix4(project);
      for (let at = 3; at < path.length; at += 3) {
        next.set(path[at], path[at + 1], path[at + 2], 1).applyMatrix4(project);
        start.copy(first);
        end.copy(next);
        first.copy(next);
        const near = camera.near;
        if (start.w < near && end.w < near) continue;
        if (start.w < near) start.lerp(end, (near - start.w) / (end.w - start.w));
        if (end.w < near) end.lerp(start, (near - end.w) / (start.w - end.w));
        const ax = screenX(start), bx = screenX(end), ay = screenY(start), by = screenY(end);
        const left = Math.max(0, Math.floor((Math.min(ax, bx) - 2) / rayCoverageTile));
        const right = Math.min(columns - 1, Math.floor((Math.max(ax, bx) + 2) / rayCoverageTile));
        const top = Math.max(0, Math.floor((Math.min(ay, by) - 2) / rayCoverageTile));
        const bottom = Math.min(rows - 1, Math.floor((Math.max(ay, by) + 2) / rayCoverageTile));
        if (left > right) continue;
        for (let row = top; row <= bottom; row++)
          tiles.fill(1, row * columns + left, row * columns + right + 1);
      }
    }
    return tiles;
  };
}
