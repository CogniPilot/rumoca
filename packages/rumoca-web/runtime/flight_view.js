// Body FLU and the world are right handed. The renderer is Y-up. A scene
// authored nose +Z has left +X; a scene authored nose +X has left -Z.
export function fluVector(THREE, value, fallback, forwardAxis) {
  const [x, y, z] = Array.isArray(value) && value.length === 3 && value.every(Number.isFinite)
    ? value : fallback;
  return forwardAxis === 'x' ? new THREE.Vector3(x, z, -y) : new THREE.Vector3(y, z, x);
}

export function updateFrameMatrices(frames, matrices, state, forwardAxis) {
  const read = ref => Number(typeof ref === 'number' ? ref : state[ref]) || 0;
  for (const frame of frames) {
    const [px, py, pz = 0] = frame.position.map(read);
    const yaw = read(frame.heading);
    const q = frame.quaternion?.map(read) || [Math.cos(yaw/2), 0, 0, Math.sin(yaw/2)];
    const norm = Math.hypot(...q);
    const [w, x, y, z] = norm ? q.map(v => v/norm) : [1, 0, 0, 0];
    const r11 = 1-2*(y*y+z*z), r12 = 2*(x*y-w*z), r13 = 2*(x*z+w*y);
    const r21 = 2*(x*y+w*z), r22 = 1-2*(x*x+z*z), r23 = 2*(y*z-w*x);
    const r31 = 2*(x*z-w*y), r32 = 2*(y*z+w*x), r33 = 1-2*(x*x+y*y);
    const m = matrices.get(frame.name);
    if (forwardAxis === 'x') {
      m.set(r11, r13, -r12, px, r31, r33, -r32, pz, -r21, -r23, r22, -py, 0, 0, 0, 1);
    } else {
      m.set(r22, r23, r21, py, r32, r33, r31, pz, r12, r13, r11, px, 0, 0, 0, 1);
    }
  }
}

// Camera local axes are right, up, back. Their world-Y components give
// gravity in view coordinates, including any offset between the mount and nose.
export function cameraAttitude(camera) {
  camera.updateMatrixWorld();
  const e = camera.matrixWorld.elements;
  return { roll: Math.atan2(-e[1], e[5]), pitch: Math.atan2(-e[9], Math.hypot(e[1], e[5])) };
}

export function drawPitchLadder(ctx, width, height, camera, roll, pitch, color, dim) {
  const focal = height * camera.projectionMatrix.elements[5] / 2;
  ctx.save();
  ctx.translate(width/2, height/2);
  ctx.rotate(-roll);
  ctx.font = '12px monospace';
  ctx.textAlign = 'center';
  ctx.textBaseline = 'middle';
  for (let deg = -30; deg <= 30; deg += 10) {
    const delta = pitch - deg * Math.PI / 180;
    if (Math.abs(delta) >= Math.PI/2) continue;
    const y = focal * Math.tan(delta);
    const half = deg === 0 ? 160 : deg % 20 === 0 ? 72 : 45;
    const gap = deg === 0 ? 35 : 16;
    ctx.lineWidth = deg === 0 ? 2 : 1.5;
    ctx.strokeStyle = deg === 0 ? color : dim;
    ctx.beginPath();
    ctx.moveTo(-half, y); ctx.lineTo(-gap, y);
    ctx.moveTo(gap, y); ctx.lineTo(half, y);
    ctx.stroke();
    if (deg !== 0) {
      ctx.fillStyle = color;
      ctx.fillText(String(deg), -half-18, y);
      ctx.fillText(String(deg), half+18, y);
    }
  }
  ctx.restore();
}
