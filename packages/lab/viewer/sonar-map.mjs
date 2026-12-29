import {SonarVertexStage,SonarFragmentStage} from './generated/earth-materials.mjs';

// Fan echoes have measured slant range and bearing. Four-beam DVL lock also
// supplies height-resolved intersections from the calibrated downward beams.
export function sonarMap(T, scene) {
  const maxKeys = 48, rays = 48, stride = 180, capacity = maxKeys * rays;
  const centers = new Float32Array(capacity * 3);
  const beams = new Float32Array(capacity * 3);
  const headings = new Float32Array(capacity);
  const track = new Float32Array(maxKeys * 3);
  const dvlPoints = new Float32Array(maxKeys * 4 * 3);
  const dvlGeometry = new T.BufferGeometry();
  dvlGeometry.setAttribute('position', new T.BufferAttribute(dvlPoints, 3).setUsage(T.DynamicDrawUsage));
  dvlGeometry.setDrawRange(0, 0);
  const dvl = new T.Points(dvlGeometry, new T.PointsMaterial({
    color: 0xecfcff, size: .12, fog: false, depthTest: false, depthWrite: false
  }));
  const tilt = new T.Euler(0, 0, 0, 'ZYX'), ray = new T.Vector3();
  const sinBeam = Math.sin(Math.PI / 8), cosBeam = Math.cos(Math.PI / 8);
  const dvlAxes = [[sinBeam,0],[-sinBeam,0],[0,sinBeam],[0,-sinBeam]];
  const splatGeometry = new T.InstancedBufferGeometry();
  const quad = new T.PlaneGeometry(2, 2);
  splatGeometry.index = quad.index;
  splatGeometry.setAttribute('position', quad.getAttribute('position'));
  splatGeometry.setAttribute('center', new T.InstancedBufferAttribute(centers, 3).setUsage(T.DynamicDrawUsage));
  splatGeometry.setAttribute('beam', new T.InstancedBufferAttribute(beams, 3).setUsage(T.DynamicDrawUsage));
  splatGeometry.setAttribute('heading', new T.InstancedBufferAttribute(headings, 1).setUsage(T.DynamicDrawUsage));
  splatGeometry.instanceCount = 0;
  const splats = new T.Mesh(splatGeometry, new T.ShaderMaterial({
    transparent: true, depthWrite: false, depthTest: false,
    vertexShader: SonarVertexStage,
    fragmentShader: SonarFragmentStage
  }));
  const trackGeometry = new T.BufferGeometry();
  trackGeometry.setAttribute('position', new T.BufferAttribute(track, 3).setUsage(T.DynamicDrawUsage));
  trackGeometry.setDrawRange(0, 0);
  const path = new T.Line(trackGeometry, new T.LineBasicMaterial({
    color: 0xffaf53, fog: false, depthTest: false, depthWrite: false, transparent: true
  }));
  const group = new T.Group();
  splats.frustumCulled = path.frustumCulled = dvl.frustumCulled = false;
  splats.renderOrder = 10;
  path.renderOrder = 11;
  group.visible = false;
  dvl.renderOrder = 12;
  group.add(splats, path, dvl);
  scene.add(group);
  return {
    group,
    update(rows) {
      let hits = 0, dvlCount = 0;
      const count = Math.min(maxKeys, Math.floor(rows.length / stride));
      for (let key = 0; key < count; key++) {
        const base = key * stride, x = rows[base], y = rows[base+1], z = rows[base+2];
        track.set([x, y, z], 3*key);
        const packedTilt = rows[base + 175];
        if (packedTilt > 0) {
          const code = packedTilt - 1;
          const roll = (Math.floor(code / 2048) - 1800) * Math.PI / 1800;
          const pitch = (code % 2048 - 900) * Math.PI / 1800;
          tilt.set(roll, pitch, rows[base+3], 'ZYX');
          for (let beam = 0; beam < 4; beam++) {
            const range = rows[base + 176 + beam];
            const [forward, port] = dvlAxes[beam];
            ray.set(range * forward, range * port, -.075 - range * cosBeam).applyEuler(tilt);
            dvlPoints.set([x + ray.x, y + ray.y, z + ray.z], 3*dvlCount++);
          }
        }
        for (let ray = 0; ray < rays; ray++) {
          const offset = base + 8 + ray*3;
          const dx = rows[offset], dy = rows[offset+1], dz = rows[offset+2];
          if (!(dx || dy || dz) || !Number.isFinite(dx+dy+dz)) continue;
          centers.set([x,y,z], 3*hits);
          beams.set([dx,dy,dz], 3*hits);
          headings[hits] = rows[base+3];
          hits++;
        }
      }
      for (const name of ['center', 'beam', 'heading']) {
        splatGeometry.attributes[name].needsUpdate = true;
      }
      dvlGeometry.attributes.position.needsUpdate = true;
      dvlGeometry.setDrawRange(0, dvlCount);
      trackGeometry.attributes.position.needsUpdate = true;
      splatGeometry.instanceCount = hits;
      trackGeometry.setDrawRange(0, count);
    }
  };
}
