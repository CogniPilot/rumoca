import * as T from '../../vendor/three.module.mjs';
import {enuToScene} from '../../frames.mjs';

function rows(index, name, columns) {
  const variable = index.variables.find(entry => entry.name === name);
  const count = variable?.dimensions?.[0] ?? 0;
  return Array.from({length: count}, (_, row) =>
    Array.from({length: columns}, (_, column) => name + '[' + (row+1) + ',' + (column+1) + ']')).flat();
}

function lineMaterial(color) {
  return new T.LineBasicMaterial({color, depthTest: false, transparent: true, opacity: .87});
}

function shapes(count, size, geometry, material, parent) {
  return Array.from({length: count}, (_, i) => {
    const line = new T.LineSegments(geometry, material);
    line.visible = false;
    line.renderOrder = 20;
    parent.add(line);
    return {line, offset: i * size};
  });
}

export function mountFlightPhysics(scene, aircraft, {session,index,signal,inspect,read}) {
  const probes = rows(index, 'collisionProbes', 4);
  const wheels = rows(index, 'collisionWheels', 4);
  const buildings = rows(index, 'collisionBuildings', 7);
  if (!probes.length || !wheels.length || !buildings.length) return;
  const panel = document.getElementById('vehicleControls');
  const toggle = document.getElementById('physicsView');
  const collisions = document.getElementById('collisionShapes');
  const bodies = document.getElementById('physicsRig');
  const status = document.getElementById('physicsStatus');
  const layers = document.createElement('div');
  layers.className = 'control-row';
  layers.append(collisions.closest('label'),bodies.closest('label'));
  panel.append(toggle.closest('label'),layers,status);
  toggle.checked = inspect;
  collisions.checked = true;
  const root = new T.Group();
  root.name = 'F-16 collision geometry';
  const axes = new T.AxesHelper(3.3);
  axes.material.depthTest = false;
  axes.renderOrder = 20;
  aircraft.add(axes);
  scene.add(root);
  const rings = [];
  for (let axis=0; axis<3; axis++) {
    for (let i=0; i<32; i++) {
      for (const j of [i,i+1]) {
        const angle = j*Math.PI/16;
        const point = [0,0,0];
        point[(axis+1)%3] = Math.cos(angle);
        point[(axis+2)%3] = Math.sin(angle);
        rings.push(...point);
      }
    }
  }
  const sphere = new T.BufferGeometry().setAttribute('position',new T.Float32BufferAttribute(rings,3));
  const cube = new T.BoxGeometry(2,2,2);
  const box = new T.EdgesGeometry(cube);
  cube.dispose();
  const materials = [lineMaterial(0x7eefff),lineMaterial(0xffb162),lineMaterial(0xf1df73)];
  const contact = shapes(probes.length/4,4,sphere,materials[0],root);
  const tires = shapes(wheels.length/4,4,sphere,materials[1],root);
  const colliders = shapes(buildings.length/7,7,box,materials[2],root);
  const probesBinding = session.bind_outputs(JSON.stringify([...probes,...wheels]));
  const boxBinding = session.bind_outputs(JSON.stringify(buildings));
  function updateBoxes() {
    const values = session.read_bound(boxBinding);
    for (const {line,offset} of colliders) {
      const [e,n,u,hx,hy,hz,yaw] = values.subarray(offset, offset+7);
      enuToScene(e,n,u,line.position);
      line.scale.set(hx,hz,hy);
      line.rotation.y = yaw;
      line.visible = Math.min(hx,hy,hz) > 0;
    }
  }
  function updateSpheres(list, data, start, enabled) {
    for (const [i,{line,offset}] of list.entries()) {
      const [e,n,u,r] = data.subarray(start+offset,start+offset+4);
      line.visible = enabled(i) && r > 0;
      if (!line.visible) continue;
      enuToScene(e,n,u,line.position);
      line.scale.setScalar(r);
    }
  }
  signal.addEventListener('abort',() => {
    root.removeFromParent();
    axes.removeFromParent();
    axes.dispose();
    sphere.dispose();
    box.dispose();
    for (const material of materials) material.dispose();
  },{once:true});
  return () => {
    root.visible = toggle.checked && collisions.checked;
    axes.visible = toggle.checked && bodies.checked;
    status.hidden = layers.hidden = !toggle.checked;
    if (!root.visible) return;
    updateBoxes();
    const pose = session.read_bound(probesBinding);
    updateSpheres(contact,pose,0,() => true);
    updateSpheres(tires,pose,probes.length,i => read('landingGearExtension')>.95 &&
      read(['noseGearIntegrity','leftGearIntegrity','rightGearIntegrity'][i])>.01);
    const message = 'Body axes · cyan airframe · orange wheels · yellow building colliders';
    if (status.textContent !== message) status.textContent = message;
  };
}
