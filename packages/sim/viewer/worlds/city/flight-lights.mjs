import * as T from '../../vendor/three.module.mjs';

function flareTexture() {
  const canvas = Object.assign(document.createElement('canvas'), {width: 64, height: 64});
  const paint = canvas.getContext('2d');
  const glow = paint.createRadialGradient(32, 32, 0, 32, 32, 32);
  glow.addColorStop(0, 'rgba(255,255,255,1)');
  glow.addColorStop(0.15, 'rgba(255,255,255,0.62)');
  glow.addColorStop(0.4, 'rgba(255,255,255,0.14)');
  glow.addColorStop(1, 'rgba(255,255,255,0)');
  paint.fillStyle = glow;
  paint.fillRect(0, 0, 64, 64);
  return new T.CanvasTexture(canvas);
}

export function mountFlightLights(visual, noseDoor, read, signal) {
  const texture = flareTexture();
  const lamps = [];
  function bind(root, name, output, color, size, beam) {
    const lens = root?.getObjectByName(name);
    if (!lens?.isMesh) return;
    lens.geometry.computeBoundingBox();
    const center = lens.geometry.boundingBox.getCenter(new T.Vector3());
    const material = lens.material = lens.material.clone();
    material.emissive.setHex(color);
    const flare = new T.Sprite(new T.SpriteMaterial({
      map: texture, color, blending: T.AdditiveBlending, depthWrite: false, toneMapped: false,
    }));
    flare.position.copy(center);
    flare.position.y += name === 'TailStrobe' ? 0.045 : 0.008;
    flare.scale.setScalar(size);
    lens.add(flare);
    let spot;
    if (beam) {
      spot = new T.SpotLight(color, 0, beam.range, beam.angle, 0.80, 2);
      spot.position.copy(center);
      spot.position.z -= 0.02;
      spot.target.position.copy(spot.position).add(new T.Vector3(0, -beam.dip, -1));
      lens.add(spot, spot.target);
    }
    lamps.push({output, material, flare, spot, beam});
  }

  bind(visual, 'Navigation_lens_Left', 'navigationLight', 0xff2920, 0.46);
  bind(visual, 'Navigation_lens_Right', 'navigationLight', 0x29ff71, 0.46);
  const inlet = Number.isFinite(read('recognitionLight')) ? 'recognitionLight' : 'navigationLight';
  bind(visual, 'InletPositionLeft', inlet, 0xff2920, 0.36);
  bind(visual, 'InletPositionRight', inlet, 0x29ff71, 0.36);
  bind(visual, 'TailPosition', 'navigationLight', 0xf5f7ff, 0.35);
  bind(visual, 'TailStrobe', 'strobeLight', 0xf5f9ff, 1.12);
  bind(noseDoor, 'LandingLamp', 'landingLight', 0xfff2d8, 0.66,
    {candela: 36000, range: 240, angle: 0.16, dip: 0.08});
  bind(noseDoor, 'TaxiLamp', 'taxiLight', 0xffe8ca, 0.53,
    {candela: 5800, range: 100, angle: 0.28, dip: 0.12});

  signal.addEventListener('abort', () => {
    texture.dispose();
    for (const {material, flare, spot} of lamps) {
      material.dispose();
      flare.material.dispose();
      spot?.dispose();
    }
  }, {once: true});
  return (sunHeight=0) => {
    for (const {output, material, flare, spot, beam} of lamps) {
      let root=flare.parent;
      while(root.parent && !root.userData.debris)root=root.parent;
      const power=root.userData.debris ? 0 : read(output) || 0;
      material.emissiveIntensity = power * (output === 'strobeLight' ? 7 : beam ? 4 : 2.8);
      flare.visible = power > 0;
      flare.material.opacity = power * (output === 'strobeLight' ? 0.95 : 0.74);
      if (spot) spot.intensity = power * beam.candela * (1-.985*T.MathUtils.smoothstep(sunHeight,0,.30));
    }
  };
}
