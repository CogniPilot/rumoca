import * as T from '../../vendor/three.module.mjs';

const width = 480, height = 360, centerX = width / 2, centerY = height / 2;
const green = '#91ffad';

function surface(root, name, transparent, size, signal) {
  const mesh = root.getObjectByName(name);
  if (!mesh?.geometry.attributes.uv) return;
  const canvas = Object.assign(document.createElement('canvas'), size);
  const paint = canvas.getContext('2d');
  const texture = new T.CanvasTexture(canvas);
  texture.colorSpace = T.SRGBColorSpace;
  texture.flipY = false;
  texture.generateMipmaps = false;
  texture.minFilter = T.LinearFilter;
  const material = new T.MeshBasicMaterial({
    map: texture, transparent, depthWrite: !transparent, toneMapped: false, side: T.DoubleSide,
  });
  mesh.material = material;
  mesh.castShadow = false;
  mesh.visible = false;
  if (transparent) mesh.renderOrder = 8;
  signal.addEventListener('abort', () => {
    material.dispose();
    texture.dispose();
  }, {once: true});
  return {mesh, paint, texture, pageKey:root.getObjectByName(name+'Page')};
}

function line(paint, ...points) {
  paint.beginPath();
  paint.moveTo(...points[0]);
  for (const point of points.slice(1)) paint.lineTo(...point);
  paint.stroke();
}

function circle(paint, x, y, radius) {
  paint.beginPath();
  paint.arc(x, y, radius, 0, Math.PI * 2);
  paint.stroke();
}

function symbology(paint, fontSize) {
  paint.strokeStyle = green;
  paint.fillStyle = green;
  paint.lineWidth = 2;
  paint.textAlign = 'center';
  paint.textBaseline = 'middle';
  paint.font = fontSize + 'px monospace';
}

function pitchLadder(paint, read) {
  const spacing = height * read('hudLadderSpacing');
  const horizon = height * (read('hudHorizon') - 0.5);
  const nearest = Math.round(read('hudPitch') / 5);
  paint.save();
  paint.translate(centerX, centerY);
  // The canvas is wider than the glass is tall. Rotate in physical glass coordinates.
  paint.scale(1, 1.16);
  paint.rotate(-read('hudBank'));
  paint.scale(1, 1 / 1.16);
  for (let rung = nearest - 2; rung <= nearest + 2; rung++) {
    const angle = 5 * rung;
    const y = horizon - spacing * rung;
    const outer = angle === 0 ? 108 : 67;
    paint.setLineDash(angle < 0 ? [8, 6] : []);
    for (const side of [-1, 1]) {
      line(paint, [side * 24, y], [side * outer, y], [side * outer, y + 7 * Math.sign(angle)]);
      if (angle) paint.fillText(String(Math.abs(angle)), side * 89, y);
    }
  }
  paint.restore();
}

function readouts(paint, read) {
  const speed = Math.round(read('airspeed') * 3600 / 1852);
  const heightFeet = Math.round(read('altitudeMSL') / 0.3048);
  const heading = read('hudHeading');
  const tick = Math.round(heading / 5) * 5;
  for (let mark = tick - 15; mark <= tick + 15; mark += 5) {
    const x = centerX + (mark - heading) * 6;
    line(paint, [x, 305], [x, mark % 10 === 0 ? 294 : 299]);
    if (mark % 10 === 0) paint.fillText(String(((mark + 360) % 360) / 10).padStart(2, '0'), x, 282);
  }
  paint.strokeRect(centerX - 25, 314, 50, 26);
  paint.fillText(String(Math.round(heading) % 360).padStart(3, '0'), centerX, 327);
  for (const [side, name, value, step] of [[-1, 'KTAS', speed, 10], [1, 'MSL', heightFeet, 100]]) {
    const x = centerX + side * 134;
    for (let level = -4; level <= 4; level++) {
      const y = centerY + level * 15;
      const tickValue = Math.round(value / step) * step - level * step;
      if (side < 0 && tickValue < 0) continue;
      line(paint, [x, y], [x + 8 * side, y]);
      if (level && level % 2 === 0) {
        paint.fillText(String(tickValue), x + side * 28, y);
      }
    }
    paint.strokeRect(x + side * 32 - 31, centerY - 13, 62, 26);
    paint.fillText(String(value), x + side * 32, centerY);
    paint.fillText(name, x + side * 28, 100);
  }
  paint.fillText('M ' + read('mach').toFixed(2), 81, 269);
  paint.fillText(Math.round(Math.max(0, read('heightAboveAirport')) / 0.3048) + ' AGL', 392, 269);
}

function guidance(paint, read) {
  if (read('airspeed') > 8) {
    const x = width * read('hudFlightPathX'), y = height * read('hudFlightPathY');
    circle(paint, x, y, 11);
    line(paint, [x - 11, y], [x - 25, y]);
    line(paint, [x + 11, y], [x + 25, y]);
    line(paint, [x, y - 11], [x, y - 22]);
  }
  const localizer = read('localizerVisible') > 0, glide = read('glideSlopeVisible') > 0;
  if (localizer) {
    const x = centerX + 60 * read('localizer');
    line(paint, [x, centerY - 33], [x, centerY + 33]);
  }
  if (glide) {
    const y = centerY - 56 * read('glideSlope');
    line(paint, [centerX - 33, y], [centerX + 33, y]);
  }
  paint.fillText(localizer || glide ? 'ILS' : 'NAV', 81, 294);
}

function drawCombiner(paint, read, simplified) {
  paint.clearRect(0, 0, width, height);
  symbology(paint, 19);
  paint.shadowColor = '#33ff6b';
  paint.shadowBlur = 3;
  readouts(paint, read);
  if (!simplified) {
    paint.save();
    paint.beginPath();
    paint.rect(120, 38, 240, 220);
    paint.clip();
    pitchLadder(paint, read);
    paint.restore();
  }
  guidance(paint, read);
}

function drawMonitor(paint, read, navigation) {
  paint.fillStyle = '#0a1317';
  paint.fillRect(0, 0, 256, 256);
  symbology(paint, 19);
  paint.fillText(navigation ? 'NAV / ILS' : 'FLIGHT', 128, 28);
  circle(paint, 128, 123, 62);
  circle(paint, 128, 123, 29);
  line(paint, [128, 50], [128, 58]);
  line(paint, [45, 123], [58, 123]);
  line(paint, [198, 123], [211, 123]);
  if (navigation) {
    if (read('localizerVisible') > 0) {
      const x = 128 + 52 * read('localizer');
      line(paint, [x, 65], [x, 181]);
    }
    if (read('glideSlopeVisible') > 0) {
      const y = 123 - 52 * read('glideSlope');
      line(paint, [70, y], [186, y]);
    }
    paint.fillText(Math.max(0, read('runwayDistance') / 1852).toFixed(1) + ' NM', 128, 219);
  } else {
    paint.save();
    paint.translate(128, 123);
    paint.rotate(-read('hudBank'));
    const y = Math.max(-48, Math.min(48, 2.4 * read('hudPitch')));
    line(paint, [-48, y], [-12, y], [0, y + 7], [12, y], [48, y]);
    paint.restore();
    paint.fillText(Math.round(read('airspeed') * 3600 / 1852) + ' KTAS', 128, 219);
  }
}

// Luminance-based IR presentation. The render stays on the GPU and shares
// the aircraft pose with the HUD, independent of the pilot's head rotation.
function forwardCamera(scene, aircraft, renderer, left, signal, quality) {
  const target = new T.WebGLRenderTarget(256,256);
  const nose = new T.PerspectiveCamera(34,1,.5,20000);
  const feed = {value:target.texture};
  left.mesh.material.onBeforeCompile = shader => {
    shader.uniforms.feed = feed;
    shader.fragmentShader = 'uniform sampler2D feed;\n'+shader.fragmentShader.replace('#include <map_fragment>',`
      vec4 ink=texture2D(map,vMapUv);
      vec3 view=texture2D(feed,vec2(vMapUv.x,1.-vMapUv.y)).rgb;
      float level=sqrt(dot(view,vec3(.21,.72,.07)));
      diffuseColor.rgb*=mix(vec3(.32,.86,.49)*level*.57,ink.rgb,ink.a);
    `);
  };
  signal.addEventListener('abort',()=>target.dispose(),{once:true});
  let last=-Infinity;
  const forward=new T.Vector3(), gaze=new T.Vector3();
  return (camera,now)=>{
    if(now-last<(quality.value==='low'?220:110))return;
    forward.set(1,0,0).applyQuaternion(aircraft.quaternion);
    if(camera.getWorldDirection(gaze).dot(forward)<.55)return;
    last=now;
    aircraft.localToWorld(nose.position.set(7.9,0,0));
    nose.layers.set(9);
    nose.quaternion.copy(aircraft.quaternion);
    nose.rotateY(-Math.PI/2);
    nose.rotateX(-.065);
    const active=renderer.getRenderTarget();
    left.mesh.visible=false;
    renderer.setRenderTarget(target);
    try {renderer.render(scene,nose);}
    finally {renderer.setRenderTarget(active);left.mesh.visible=true;}
  };
}

function drawVideo(paint,read){
  paint.clearRect(0,0,256,256);
  symbology(paint,16);
  paint.fillStyle=paint.strokeStyle='#edfff0';
  paint.fillText('IR',25,19);
  paint.fillText(Math.round(read('airspeed')*3600/1852)+' KT',205,19);
  paint.fillText(Math.round(read('altitudeMSL')/.3048)+' FT',188,236);
  paint.save();
  paint.translate(128,128);
  circle(paint,0,0,6);
  for(let a=0;a<4;a++){
    line(paint,[11,0],[28,0]);
    paint.rotate(Math.PI/2);
  }
  paint.restore();
}

function chartSource(region){
  if(!region?.material.map?.image)return;
  if(!region.geometry.boundingBox)region.geometry.computeBoundingBox();
  const chart=Object.assign(document.createElement('canvas'),{width:896,height:768});
  chart.getContext('2d').drawImage(region.material.map.image,0,0,chart.width,chart.height);
  return {chart,...region.geometry.boundingBox};
}

function drawChart(paint,region,position,heading){
  const scale=128/(3*1852);
  paint.fillStyle='#101519';
  paint.fillRect(0,0,256,256);
  if(region){
    const {min,max}=region;
    paint.drawImage(region.chart,128+(min.x-position.x)*scale,128+(min.z-position.z)*scale,
      (max.x-min.x)*scale,(max.z-min.z)*scale);
    paint.fillStyle='rgba(4,14,21,.54)';
    paint.fillRect(0,0,256,256);
  }
  symbology(paint,15);
  paint.strokeStyle='#c8e5edab';
  paint.fillStyle='#e4f4fa';
  paint.lineWidth=1;
  circle(paint,128,128,107);
  circle(paint,128,128,54);
  paint.fillText('N',128,12);
  paint.fillText('3 NM',34,237);
  paint.fillText(String(Math.round(heading)%360).padStart(3,'0')+'°',220,237);
  const x=128-position.x*scale,y=128-position.z*scale;
  line(paint,[x-23,y-4],[x+23,y+4]);
  paint.fillText('KLAF',x,y-16);
  paint.save();
  paint.translate(128,128);
  paint.rotate(heading*Math.PI/180);
  paint.fillStyle='#84ffae';
  paint.beginPath();
  paint.moveTo(0,-11);paint.lineTo(-7,8);paint.lineTo(0,4);paint.lineTo(7,8);
  paint.fill();
  paint.restore();
}

export function mountCockpitDisplays(visual, aircraft, read, signal, scene, renderer, quality) {
  const panel=(name,width=256,height=256)=>surface(visual,name,false,{width,height},signal);
  const combiner=surface(visual,'HUDDisplay',true,{width,height},signal);
  const left=panel('LeftDisplay'),right=panel('RightDisplay'),data=panel('DataDisplay',384,80);
  const consoles=['ConsoleLeft','ConsoleRight'].map(name=>panel(name,640,256));
  const region=chartSource(scene.getObjectByName('USDA_2025_Lafayette_regional_terrain'));
  const video=left && forwardCamera(scene,aircraft,renderer,left,signal,quality);
  const position=new T.Vector3();
  let paintedAt=-Infinity, instrumentsAt=-Infinity, previousMap, previousVideo;
  function draw(camera,settings) {
    const active=read('crashTime')<0 && Number.isFinite(read('hudHeading')) &&
      aircraft.getWorldPosition(position).distanceToSquared(camera.position)<16;
    for(const screen of [combiner,left,right,data,...consoles]){
      if(screen)screen.mesh.visible=active;
    }
    const now=performance.now();
    if(!active || now-paintedAt<32)return active;
    paintedAt=now;
    if(combiner)drawCombiner(combiner.paint,read,settings.simple);
    if(combiner)combiner.texture.needsUpdate=true;
    if(now-instrumentsAt<125 && settings.map===previousMap && settings.video===previousVideo)return active;
    instrumentsAt=now;
    previousMap=settings.map;
    previousVideo=settings.video;
    if(left && settings.video){
      video(camera,now);
      drawVideo(left.paint,read);
    }else if(left)drawMonitor(left.paint,read,false);
    if(right && settings.map)drawChart(right.paint,region,position,read('hudHeading'));
    else if(right)drawMonitor(right.paint,read,true);
    for(const [screen,option] of [[left,settings.video?'FLT':'IR'],[right,settings.map?'ILS':'MAP']]){
      if(!screen?.pageKey)continue;
      symbology(screen.paint,16);
      screen.paint.fillText(option,128,242);
    }
    if(data){
      const p=data.paint;
      p.fillStyle='#030a09';p.fillRect(0,0,384,80);
      symbology(p,26);
      const gear=read('landingGearExtension');
      p.fillText('PWR '+Math.round(100*read('exhaustPower'))+'%   GEAR '+(gear>.99?'DN':gear<.01?'UP':'MOV'),192,22);
      p.fillText('NAV '+(read('navigationLight')?'ON':'OFF')+'   M '+read('mach').toFixed(2),192,58);
    }
    for(const screen of [left,right,data]){
      if(!screen)continue;
      screen.texture.needsUpdate=true;
      screen.mesh.material.color.setScalar(settings.brightness);
    }
    return active;
  }
  return {draw,left,right,consoles};
}
