import {sceneKit as T,useThree} from './frames.mjs';
import {threeMaterials} from './surface-appearance.mjs';
import {planetNavigation} from './planet-navigation.mjs';
import {earthRadius, enuDirectionToEcef, eyeToPlanet, planetFrame, polarRatio} from './planet-camera.mjs';
import {cameraWorldFocus, cameraWorldLens, cameraWorldZoom, planetShell} from './generated/scene-projections.mjs';

const gpu=useThree ? null : await import('./planet-viewport.mjs');

async function globeTexture(name, signal) {
  const texture = await new T.TextureLoader().loadAsync(new URL('./assets/planet/' + name, import.meta.url).href);
  if (signal.aborted) texture.dispose();
  signal.throwIfAborted();
  texture.flipY = false;
  texture.wrapS = T.RepeatWrapping;
  if (name === 'earth-july.webp') texture.colorSpace = T.SRGBColorSpace;
  signal.addEventListener('abort', () => texture.dispose(), {once:true});
  return texture;
}

async function globePass(site, signal) {
  const [surfaceMap, cloudMap] = await Promise.all(['earth-july.webp','clouds.webp'].map(name => globeTexture(name, signal)));
  signal.throwIfAborted();
  const {cloudBase = 1050, cloudTop = 2300} = site;
  const values = {
    surfaceMap, cloudMap, opacity:1, storm:0, cloudScale:1,
    radius:earthRadius, shell:[polarRatio,...planetShell(earthRadius,cloudBase,cloudTop)], layer:[cloudBase,cloudTop],
    eye:new T.Vector4(), rayRight:new T.Vector3(), rayUp:new T.Vector3(), rayForward:new T.Vector3(), sun:new T.Vector3(),
  };
  const uniforms = Object.fromEntries(Object.entries(values).map(([name,value]) => [name,{value}]));
  const material = new T.ShaderMaterial({
    uniforms, depthWrite:false, depthTest:false, transparent:true, toneMapped:false,
    vertexShader:threeMaterials.CloudCaptureVertexStage, fragmentShader:threeMaterials.PlanetView,
  });
  const screen = new T.Mesh(new T.PlaneGeometry(2,2), material);
  screen.frustumCulled = false;
  const scene = new T.Scene();
  scene.add(screen);
  signal.addEventListener('abort', () => { screen.geometry.dispose(); material.dispose(); }, {once:true});

  const frame = planetFrame(site);
  return (renderer, camera, light, blend) => {
    const {eye, squaredOffset} = eyeToPlanet(...camera.position.toArray(), frame);
    values.eye.set(...eye, squaredOffset);
    const m = camera.matrixWorld.elements;
    const lens = cameraWorldLens(camera.fov, camera.position.length(), camera.aspect);
    const axis = i => enuDirectionToEcef(m[i],m[i+1],m[i+2],frame);
    values.rayRight.fromArray(axis(0)).multiplyScalar(lens.horizontal);
    values.rayUp.fromArray(axis(4)).multiplyScalar(lens.vertical);
    values.rayForward.fromArray(axis(8)).negate();
    values.sun.fromArray(enuDirectionToEcef(...light.sun.toArray(),frame));
    uniforms.storm.value = light.clouds.strength ?? 0;
    uniforms.cloudScale.value = light.clouds.cover === 0 ? 0 : 1;
    uniforms.opacity.value = blend;
    const clear = renderer.autoClear;
    renderer.autoClear = false;
    try { renderer.render(scene, camera); } finally { renderer.autoClear = clear; }
  };
}

function threeGlobe(canvas,site,signal,redraw) {
  const credit = document.createElement('small');
  credit.className = 'planet-credit';
  credit.textContent = 'Earth and clouds · NASA';
  credit.hidden = true;
  canvas.after(credit);
  signal.addEventListener('abort', () => credit.remove(), {once:true});
  let pending, render;
  return {
    get ready() { return Boolean(render); },
    prepare() {
      pending ??= globePass(site, signal).then(pass => { render = pass; redraw(); }).catch(err => {
        if (!signal.aborted) { credit.textContent = err.message; redraw(); }
      });
    },
    blend(amount) {
      credit.hidden = !amount;
      return render ? amount : 0;
    },
    draw(renderer,camera,light,amount) { render(renderer,camera,light,amount); },
  };
}

function gpuGlobe(canvas,site,signal,redraw) {
  // Blend the same generated planet pass over either WebGPU viewport. The
  // local scene keeps its own canvas, depth range and input listeners.
  const overlay=document.createElement('canvas');
  overlay.hidden=true;
  overlay.setAttribute('aria-hidden','true');
  overlay.style.cssText='position:fixed;inset:0;width:100%;height:100%;pointer-events:none;z-index:1';
  canvas.after(overlay);
  signal.addEventListener('abort',()=>overlay.remove(),{once:true});
  const viewport=gpu.mountPlanetViewport(overlay,signal,{site:{cloudBase:1050,cloudTop:2300,...site},redraw});
  return {
    get ready() { return viewport.ready; },
    prepare:viewport.prepare,
    blend(amount) {
      viewport.visible(amount>0,amount);
      return viewport.ready ? amount : 0;
    },
    draw(_renderer,camera,{sun,clouds}) {
      viewport.draw(camera,sun,{...clouds,low:clouds.cover,storm:clouds.strength??0,
        visible:clouds.cover===0 ? false : undefined});
    },
  };
}

// The global view shares the aim point in the site's east/north/up frame.
export function scenePlanet(canvas, camera, light, signal, redraw) {
  const pass=(useThree ? threeGlobe : gpuGlobe)(canvas,light.site,signal,redraw);
  const globe = new T.PerspectiveCamera();
  const origin = new T.Vector3();
  const focus = new T.Vector3();
  const navigation = planetNavigation(T, globe, canvas, () => focus, light.site);
  let zoom = cameraWorldZoom(0,1);

  function reset() {
    zoom = cameraWorldZoom(0,1);
    navigation.reset();
    pass.blend(0);
    delete canvas.dataset.planetDistance;
  }

  function limits(mount, orbit) {
    zoom = cameraWorldZoom(orbit.distance, Number(navigation.atIsland));
    mount.maxDistance = zoom.maximum;
    if (zoom.prepare) pass.prepare();
    return zoom.localDistance;
  }

  function blend() {
    const amount = pass.blend(zoom.opacity);
    if (!amount) delete canvas.dataset.planetDistance;
    else canvas.dataset.planetDistance = String(zoom.range);
    return amount;
  }

  function draw(renderer, amount) {
    globe.aspect = camera.aspect;
    globe.fov = camera.fov;
    globe.updateProjectionMatrix();
    origin.copy(camera.position);
    camera.getWorldDirection(focus);
    const {bearing,tilt} = cameraWorldFocus(-focus.x, focus.z, -focus.y);
    origin.addScaledVector(focus, zoom.localDistance);
    focus.set(origin.x, -origin.z, origin.y);
    navigation.applyAnchor(zoom.range, bearing, tilt);
    pass.draw(renderer, globe, light, amount);
  }

  function begin(x,y) {
    if (!pass.ready || !zoom.regional) return false;
    navigation.begin(x, y, zoom.range);
    return true;
  }
  return {limits, blend, draw, reset, begin, drag:navigation.drag, clear:navigation.clear};
}
