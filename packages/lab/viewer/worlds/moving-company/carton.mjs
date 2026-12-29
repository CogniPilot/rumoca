// SPDX-License-Identifier: Apache-2.0
import * as T from '../../vendor/three.module.mjs';
import {bindCarton,CartonPosition} from '../../generated/moving-materials.mjs';
import {shell} from './shell.mjs';
import {boxes} from './variations.mjs';

export function board({kraft,print,rows=boxes.length,environment=null}) {
  const mat=new T.MeshPhysicalMaterial({map:kraft,bumpMap:kraft,bumpScale:.00028,
    roughness:.89,metalness:0,clearcoat:1,clearcoatRoughness:.10,envMap:environment,envMapIntensity:.85});
  mat.defines.PANEL_ROWS=rows.toFixed(1);
  mat.onBeforeCompile=shader=>bindCarton(shader,print);
  return mat;
}

export function cartons(scene, stock, capacity) {
  const material=board(stock);
  const groups=new Map();
  function make(data) {
    const geometry=shell(data.cartonSize,data.handhold,capacity===1);
    const spec=new T.InstancedBufferAttribute(new Float32Array(4*capacity),4);
    geometry.setAttribute('cartonSpec',spec);
    const mesh=new T.InstancedMesh(geometry,material,capacity);
    mesh.castShadow=mesh.receiveShadow=true;
    mesh.layers.enable(1);
    mesh.count=0;
    scene.add(mesh);
    const group={mesh,spec};
    groups.set(data.kind,group);
    return group;
  }
  const matrix=new T.Matrix4();
  const scale=new T.Vector3();
  function add(data,x=0,z=0){
    const [width,depth,h]=data.cartonSize;
    const {mesh,spec}=groups.get(data.kind)??make(data);
    const i=mesh.count++;
    spec.setXYZW(i,width,h,depth,data.kind);
    matrix.makeRotationY(data.yaw).scale(scale.set(width,h,depth));
    const position=CartonPosition({width,depth,height:h,heading:data.yaw,
      landingHalfHeight:data.landing[2],handhold:data.handhold[2]});
    matrix.setPosition(x+data.pickup[0],position.center,z-data.pickup[1]);
    mesh.setMatrixAt(i,matrix);
    return {mesh,i,position};
  }
  return {add,groups};
}
