// SPDX-License-Identifier: Apache-2.0
import * as T from './vendor/three.module.mjs';
import {nearWeight, pixelThreshold} from './level-of-detail.mjs';

function dither(material) {
  material.onBeforeCompile = shader => {
    shader.vertexShader = 'attribute vec2 coverage; varying vec2 maskRange;\n' + shader.vertexShader
      .replace('#include <begin_vertex>','#include <begin_vertex>\nmaskRange = coverage;');
    shader.fragmentShader = 'varying vec2 maskRange;\n' + pixelThreshold + '\n' + shader.fragmentShader
      .replace('#include <clipping_planes_fragment>',`#include <clipping_planes_fragment>
        float threshold = lodThreshold(gl_FragCoord.xy);
        if (threshold < maskRange.x || threshold >= maskRange.y) discard;`);
  };
  return material;
}

function upload(attribute,count) {
  if (!count) return;
  attribute.clearUpdateRanges();
  attribute.addUpdateRange(0,count*attribute.itemSize);
  attribute.needsUpdate=true;
}

function makeTier(capacity, signals) {
  const interval = new T.InstancedBufferAttribute(new Float32Array(2*capacity),2);
  interval.setUsage(T.DynamicDrawUsage);
  const values=signals?new T.InstancedBufferAttribute(new Float32Array(4*capacity),4).setUsage(T.DynamicDrawUsage):null;
  return {interval, values, count:0, meshes:[], matrices:new Map()};
}

// Rest poses share one transform stream across every part at a given level.
// Animated render entities can supply individual transforms indexed by link.
export function renderInstances(asset, capacity, parent, {articulated=true,optional=false,layer=0,firstLevel=0,castShadow=true,finish,signals=false}={}) {
  const transitions = asset.userData.levels;
  const tiers = Array.from({length:transitions.length+1},()=>makeTier(capacity,signals));
  const material = dither(new T.MeshStandardMaterial({vertexColors:true,roughness:.37,metalness:.13,envMapIntensity:.82}));
  finish?.(material);
  const depth = dither(new T.MeshDepthMaterial({depthPacking:T.RGBADepthPacking}));
  for (const node of asset.children) {
    if ((node.userData.optional && !optional)||node.userData.level<firstLevel) continue;
    const tier=tiers[node.userData.level];
    const link=articulated ? node.userData.link : 0;
    const geometry=node.geometry.clone();
    geometry.setAttribute('coverage',tier.interval);
    if(tier.values)geometry.setAttribute('instanceSignals',tier.values);
    const mesh=new T.InstancedMesh(geometry,material,capacity);
    if (!tier.matrices.has(link)) tier.matrices.set(link,mesh.instanceMatrix.setUsage(T.DynamicDrawUsage));
    mesh.instanceMatrix=tier.matrices.get(link);
    mesh.customDepthMaterial=depth;
    mesh.castShadow=castShadow;
    mesh.receiveShadow=true;
    mesh.layers.set(layer);
    mesh.frustumCulled=false;
    tier.meshes.push(mesh);
    parent.add(mesh);
  }

  function append(level,min,max,root,links,state) {
    if (min>=max) return;
    const tier=tiers[level];
    const index=tier.count++;
    if (index>=capacity) throw Error('Render instance capacity exceeded');
    tier.interval.setXY(index,min,max);
    if(tier.values)state.toArray(tier.values.array,index*4);
    for(const [link,attr] of tier.matrices)(links?.[link] ?? root).toArray(attr.array,index*16);
  }

  return {
    begin() { for (const tier of tiers) tier.count=0; },
    write(pixels, root, links, state) {
      for (let i=firstLevel;i<transitions.length;i++) {
        const transition=transitions[i];
        const fraction=nearWeight(pixels,transition.pixels,transition.band);
        if (fraction===0) continue;
        append(i,0,fraction,root,links,state);
        append(i+1,fraction,1,root,links,state);
        return;
      }
      append(tiers.length-1,0,1,root,links,state);
    },
    end() {
      for (const {meshes,count,matrices,interval,values} of tiers) {
        for (const mesh of meshes) {
          mesh.visible=count>0;
          mesh.count=count;
        }
        for (const attr of matrices.values()) upload(attr,count);
        upload(interval,count);
        if(values)upload(values,count);
      }
      return tiers.map(tier=>tier.count);
    },
    dispose() {
      for (const {meshes} of tiers) for (const mesh of meshes) {
        mesh.dispose();
        mesh.geometry.dispose();
        mesh.removeFromParent();
      }
      depth.dispose();
      material.dispose();
    },
  };
}
