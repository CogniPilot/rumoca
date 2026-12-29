import {enuQuaternionToScene, enuToScene, sceneKit as T} from './frames.mjs';
import {pathAxes, pathPin, pathSection, pathSegment} from './generated/scene-projections.mjs';

// The same forward/left/up conversion applies to knots, normals and fitting axes.
function flu(out, point, offset) {
  return enuToScene(point[offset], point[offset+1], point[offset+2], out);
}

// One batch per material family. Each pair of adjacent Modelica knots shares
// its endpoint with the next segment, including on an easing sheet.
function drawSet(body, set, signal, surface) {
  const {knots, strips, radius, ribbon} = set;
  const section = pathSection(radius, Number(!!ribbon));
  const geometry = ribbon ? new T.BoxGeometry(2,1,2) : new T.CylinderGeometry(1,1,1,section.sides);
  const material = new T.MeshStandardMaterial({roughness:section.roughness});
  const mesh = new T.InstancedMesh(geometry, material, strips * (knots - 1));
  mesh.frustumCulled = false;
  mesh.name = set.first > 1 ? `${set.path}[${set.first}]` : set.path;
  mesh.instanceMatrix.setUsage(T.DynamicDrawUsage);
  const colors = [set.color, set.alternate].map(value => new T.Color(value));
  mesh.count = 0;
  const replaced = new Map();
  for (const name of set.replaces.split(',').filter(Boolean)) {
    const node = body.getObjectByName(T.PropertyBinding.sanitizeNodeName(name));
    if (node) {
      replaced.set(node, node.visible);
      node.visible = false;
    }
  }
  // These meshes arrive with the first session sample, after the initial
  // glTF material pass. Bind the same sun, atmosphere and water uniforms.
  surface.apply(mesh);
  body.add(mesh);
  signal.addEventListener('abort', () => {
    mesh.removeFromParent();
    mesh.dispose();
    geometry.dispose();
    material.dispose();
    for (const [node, visible] of replaced) node.visible = visible;
  }, {once:true});

  const segment = new T.Object3D();
  segment.scale.set(section.halfWidth,1,section.halfDepth);
  return (points, offset) => {
    let index = 0;
    for (let i = 0; i < strips; i++) {
      offset += 3;
      for (let j = 1; j < knots; j++, offset += 3) {
        const row = pathSegment(points[offset-3], points[offset-2], points[offset-1],
          points[offset], points[offset+1], points[offset+2]);
        if (!row.visible || !Number.isFinite(row.span)) continue;
        enuToScene(row.cx, row.cy, row.cz, segment.position);
        enuQuaternionToScene([row.qw,row.qx,row.qy,0], segment.quaternion);
        segment.scale.y = row.span;
        segment.updateMatrix();
        mesh.setColorAt(index, colors[i % 2]);
        mesh.setMatrixAt(index++, segment.matrix);
      }
    }
    mesh.count = index;
    mesh.instanceMatrix.needsUpdate = true;
    if (mesh.instanceColor) mesh.instanceColor.needsUpdate = true;
    return offset;
  };
}

// Body-local samples are committed with the link poses. Convert through the
// imported glTF hierarchy so a parent rotation is never applied a second time.
function localFrame(node, body, matrix) {
  node.updateWorldMatrix(true, false);
  return matrix.copy(node.matrixWorld).invert().multiply(body.matrixWorld);
}

function bindSurface(body, set, signal) {
  const node = body.getObjectByName(T.PropertyBinding.sanitizeNodeName(set.surface));
  const mesh = node?.isMesh ? node : node?.getObjectByProperty('isMesh',true);
  const count = set.strips * set.knots;
  if (mesh?.geometry.attributes.position.count !== count) {
    throw Error('Mesh ' + set.surface + ' requires ' + count + ' vertices in Modelica order');
  }
  const original = mesh.geometry;
  const geometry = mesh.geometry = original.clone();
  const positions = geometry.attributes.position.setUsage(T.DynamicDrawUsage);
  const matrix = new T.Matrix4(), point = new T.Vector3();
  signal.addEventListener('abort', () => {
    mesh.geometry = original;
    geometry.dispose();
  }, {once:true});
  return (points, offset) => {
    localFrame(mesh, body, matrix);
    for (let i=0; i<count; i++, offset+=3) {
      flu(point, points, offset).applyMatrix4(matrix);
      positions.setXYZ(i,point.x,point.y,point.z);
    }
    positions.needsUpdate = true;
    geometry.computeVertexNormals();
    geometry.computeBoundingBox();
    geometry.computeBoundingSphere();
    return offset;
  };
}

function bindAnchors(body, set, signal) {
  const nodes = set.anchors.split(',').map(name => {
    const node = body.getObjectByName(T.PropertyBinding.sanitizeNodeName(name));
    if (!node) throw Error('Missing attachment ' + name);
    const rest = node.position.clone(), rotation = node.quaternion.clone(), visible = node.visible;
    signal.addEventListener('abort', () => {
      node.position.copy(rest);
      if (set.layout === "frames" || set.layout === "axes") node.quaternion.copy(rotation);
      if (set.anchorGate) node.visible = visible;
    }, {once:true});
    return node;
  });
  const matrix = new T.Matrix4(), normal = new T.Vector3(), front = new T.Vector3(0,0,1);
  const basis = new T.Matrix4(), x = new T.Vector3(), y = new T.Vector3();
  return (points, offset) => {
    for (const node of nodes) {
      localFrame(node.parent, body, matrix);
      flu(node.position, points, offset).applyMatrix4(matrix);
      offset += 3;
      if (set.layout === "frames") {
        flu(normal, points, offset);
        if (pathPin(1, normal.lengthSq()).orient) {
          normal.transformDirection(matrix);
          node.quaternion.setFromUnitVectors(front, normal);
        }
        offset += 3;
      } else if (set.layout === "axes") {
        flu(x, points, offset).transformDirection(matrix);
        flu(y, points, offset+3).transformDirection(matrix);
        const axes = pathAxes(x.x, x.y, x.z, y.x, y.y, y.z);
        if (axes.valid) {
          y.set(axes.yx, axes.yy, axes.yz);
          normal.set(axes.zx, axes.zy, axes.zz);
          node.quaternion.setFromRotationMatrix(basis.makeBasis(x, y, normal));
        }
        offset += 6;
      }
    }
    if (set.anchorGate) {
      const visible = !!pathPin(points[offset++], 0).visible;
      for (const node of nodes) node.visible = visible;
    }
    return offset;
  };
}

export function bindPaths(body, sets, signal, surface) {
  const draw = sets.map(set => {
    if (set.surface) {
      const draw = bindSurface(body, set, signal);
      return (points, offset) => draw(points, offset) + (set.readings ? set.strips : 0);
    }
    if (set.anchors) return bindAnchors(body, set, signal);
    if (set.layer) return (_, offset) => offset + set.strips * (3 * set.knots + (set.readings ? 1 : 0));
    return drawSet(body, set, signal, surface);
  });
  return points => {
    body.updateWorldMatrix(true,false);
    let offset = 0;
    for (const apply of draw) offset = apply(points, offset);
  };
}
