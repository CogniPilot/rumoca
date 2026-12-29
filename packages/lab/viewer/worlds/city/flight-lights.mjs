import lights from '../../vehicle-beams.json' with {type: 'json'};
import {sceneKit as T} from '../../frames.mjs';
import {labRuntime} from '../../modelica-gltf.mjs';
import {cockpitLighting as lighting} from '../../gui-f16-deck.mjs';

// Keep the light counts stable while a pilot joins or restarts. Three.js
// specializes every lit material in the scene to these counts.
export function deckLights(scene, signal) {
  const lamp = new T.SpotLight(parseInt(lighting.lampColor,16), 0, lighting.lampRange,
    lighting.lampAngle, lighting.lampPenumbra);
  const flood = new T.PointLight(parseInt(lighting.floodColor,16), 0, lighting.floodRange);
  flood.userData.earthBeam = true;
  scene.add(lamp, lamp.target, flood);
  signal.addEventListener('abort', () => {
    scene.remove(lamp, lamp.target, flood);
    lamp.dispose?.();
    flood.dispose?.();
  }, {once:true});
  return {lamp, flood};
}

function flareTexture(runtime) {
  const canvas = Object.assign(document.createElement('canvas'), {width: 64, height: 64});
  const pixels = new Uint8ClampedArray(runtime.lampFlare());
  canvas.getContext('2d').putImageData(new ImageData(pixels,64,64),0,0);
  return new T.CanvasTexture(canvas);
}

export function mountFlightLights(visual, noseDoor, read, signal, model) {
  let texture, project;
  const response = new Float32Array(2);
  const lamps = [];
  function bind(spec) {
    const root = spec.kind === 'beam' ? noseDoor : visual;
    const lens = root?.getObjectByName(T.PropertyBinding.sanitizeNodeName(spec.lens));
    if (!lens?.isMesh) return;
    const color = parseInt(spec.color,16);
    lens.geometry.computeBoundingBox();
    const center = lens.geometry.boundingBox.getCenter(new T.Vector3());
    const previous=lens.material;
    const material = lens.material = previous.clone();
    material.emissive.setHex(color);
    const flare = new T.Sprite(new T.SpriteMaterial({
      map: texture, color, transparent:true, depthWrite: false, toneMapped: false,
      ...(!T.native && {blending:T.AdditiveBlending}),
    }));
    flare.userData.aircraftFlare=true;
    if(T.native)flare.userData.webGLView=(gl,node)=>()=>{
      node.material.blending=gl.AdditiveBlending;
    };
    flare.position.copy(center);
    flare.position.y += spec.lift;
    flare.scale.setScalar(spec.diameter);
    lens.add(flare);
    lamps.push({spec, material, flare, lens, previous});
  }

  function install(runtime) {
    if (signal.aborted) return;
    project = runtime.lensPower;
    texture = flareTexture(runtime);
    for (const spec of lights) {
      if (spec.lens && (spec.entity===model || spec.entity==='RumPakStd.'+model)) bind(spec);
    }
    update();
  }
  if (T.native) install(T.native);
  else labRuntime().then(install);

  signal.addEventListener('abort', () => {
    texture?.dispose();
    for (const {material, flare, lens, previous} of lamps) {
      flare.removeFromParent();
      if(lens.material===material)lens.material=previous;
      material.dispose();
      flare.material.dispose();
    }
  }, {once: true});
  function update() {
    for (const lamp of lamps) {
      const {spec, material, flare} = lamp;
      let root=flare.parent;
      while(root.parent && !root.userData.debris)root=root.parent;
      let power = read(spec.power);
      if (!Number.isFinite(power) && spec.alternate) power = read(spec.alternate);
      power = root.userData.debris ? 0 : power || 0;
      if (lamp.power === power) continue;
      lamp.power = power;
      project(power, spec.emission, spec.opacity, response);
      material.emissiveIntensity = response[0];
      flare.visible = response[1] > 0;
      flare.material.opacity = response[1];
    }
  }
  return update;
}
