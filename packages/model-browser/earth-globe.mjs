// SPDX-License-Identifier: Apache-2.0
// Orthographic Earth picker. Use the viewer's Blue Marble imagery and the
// corresponding NASA Black Marble night lights (earth-globe/NOTICE.txt).
import * as T from '../sim/vendor/three.module.mjs';

const radians = Math.PI / 180;
const clamp = T.MathUtils.clamp;
const wrap = x => x - Math.floor((x + 180) / 360) * 360;
const limit = x => clamp(x, -84.99999, 84.99999);

function basis(latitude, longitude) {
  const lat = latitude * radians, lon = longitude * radians;
  const c = Math.cos(lat), s = Math.sin(lat), u = Math.cos(lon), v = Math.sin(lon);
  const right = new T.Vector3(-v, 0, u);
  const up = new T.Vector3(-u*s, c, -v*s);
  const front = new T.Vector3(u*c, s, v*c);
  return new T.Matrix3().set(right.x,up.x,front.x, right.y,up.y,front.y, right.z,up.z,front.z);
}

const fragmentShader = `
uniform sampler2D dayMap, cloudMap, lightMap, atlas;
uniform vec4 windowMap;
uniform mat3 axes;
uniform vec2 size;
uniform vec3 sun, marker;
uniform float radius, scale;
const float PI = 3.14159265359;

float hash(vec2 p) {
  vec3 v = fract(p.xyx * vec3(.1031,.1030,.0973));
  v += dot(v, v.yzx + 33.33);
  return fract((v.x + v.y) * v.z);
}

vec3 space(vec2 pos) {
  vec2 p = pos/22.;
  vec2 id = floor(p);
  float h = hash(id);
  vec2 star = .1 + .8*vec2(hash(id+35.),hash(id-20.));
  float d = length(fract(p)-star)*22.;
  float point = exp(-d*d*2.7) * smoothstep(.35,1.,h);
  float dust = .03*exp(-abs(pos.y+.34*pos.x)/60.);
  return vec3(.025,.052,.087)+vec3(.23,.37,.63)*dust
    + point*mix(vec3(.45,.63,.87),vec3(.98,.92,.83),hash(id+60.));
}

vec2 globeUV(vec3 n) {
  return vec2(.5+.5*atan(n.z,n.x)/PI,.5-asin(clamp(n.y,-1.,1.))/PI);
}

float coverage(vec2 uv, vec2 dx, vec2 dy) {
  // Stitch the two ends of the composite with the adjoining Pacific strip.
  float clouds = textureGrad(cloudMap,uv,dx,dy).r;
  float edge = min(uv.x,1.-uv.x);
  if (edge<.023) {
    float blend = textureGrad(cloudMap,uv+vec2(.037,0.),dx,dy).r;
    clouds = mix(blend,clouds,smoothstep(.001,.023,edge));
  }
  return clouds;
}

vec3 surface(vec3 q, float light, vec2 pos) {
  vec3 n = axes*q;
  vec2 uv = globeUV(n);
  // Match the MIP footprint across the longitude discontinuity.
  vec2 dx=dFdx(uv), dy=dFdy(uv);
  dx.x -= round(dx.x);
  dy.x -= round(dy.x);
  vec3 albedo = textureGrad(dayMap,uv,dx,dy).rgb;
  float luminous = textureGrad(lightMap,uv,dx,dy).r;
  float clouds = coverage(uv,dx,dy);
  float shadow = coverage(globeUV(normalize(n+.013*sun)),dx,dy);
  // The coverage composite has radial streaks where the meridians meet.
  float polar = smoothstep(.969, .999, abs(n.y));
  clouds = mix(clouds,.32,polar);
  shadow = mix(shadow,.32,polar);
  float water = smoothstep(.005,.052,albedo.b-max(albedo.r,albedo.g)*.91);
  float sunlit = smoothstep(-.145,.205,light);
  float incidence = pow(max(light,0.),.55);
  vec3 halfSun = normalize(sun+axes[2]*1.00001);
  float glint = max(0., dot(n,halfSun));
  vec3 land = pow(albedo,vec3(.81))*vec3(1.36,1.42,1.29);
  vec3 ocean = vec3(.026,.175,.333) + albedo*vec3(.53,.76,.70)
    + vec3(.19,.41,.49)*pow(glint,12.)
    + vec3(.36,.40,.36)*pow(glint,105.);
  vec3 day = mix(land,ocean,water) * (.26+.87*incidence) * (1.-.34*shadow);
  day = mix(day,vec3(.93,.97,1.)*(.46+.64*incidence),.88*pow(clouds,1.26));
  vec3 dark = vec3(.018,.044,.096)+vec3(.057,.097,.13)*(1.-water)+.072*clouds;
  vec3 lights = mix(vec3(1.,.50,.17),vec3(1.,.90,.63),luminous);
  dark += lights * pow(max(0.,luminous-.008),.66) * (1.53-.64*clouds);
  vec3 color = mix(dark,day,sunlit);
  float rim = 1.-q.z;
  color += vec3(.07,.18,.26)*rim*(.30+.70*sunlit);
  color = mix(color,vec3(.32,.67,.97),pow(rim,3.3)*(.15+.73*sunlit));
  color += vec3(.58,.77,.94)*pow(rim,11.)*(.10+.80*sunlit);
  if(windowMap.z>0. && radius>415.) {
    // Project small differences from the double-precision view center.
    // Absolute asin(latitude) can lose hundreds of metres at runway scale.
    float c=axes[1].y, s=axes[2].y;
    float delta=c*q.y-s*dot(q.xy,q.xy)/(1.+q.z);
    float north=atanh(clamp(delta/(c*c-s*delta),-.999999,.999999));
    float east=atan(q.x,c*q.z-s*q.y);
    vec2 local=windowMap.xy+vec2(east,-north)*windowMap.z/(2.*PI);
    vec2 coord=local/windowMap.w;
    if(all(greaterThanEqual(coord,vec2(0.))) && all(lessThan(coord,vec2(1.)))) {
      vec4 chart=texture(atlas,coord);
      float tilePixels=radius*2.*PI*c/windowMap.z;
      float blend=smoothstep(415.,1850.,radius)*smoothstep(120.,240.,tilePixels)*chart.a;
      color=mix(color,chart.rgb,blend);
    }
  }
  // The point is a screen-space reticle, occluded by the back hemisphere.
  vec3 target = marker*axes;
  float d = length(pos-target.xy*radius);
  if(target.z>0. && d<26.){
    color += vec3(.39,.19,.025)*exp(-.009*d*d);
    color = mix(color,vec3(.03,.07,.105),1.-smoothstep(6.,7.,d));
    color = mix(color,vec3(1.,.78,.18),1.-smoothstep(3.5,4.2,d));
    color = mix(color,vec3(1.,.96,.79),1.-smoothstep(.5,1.4,abs(d-8.)));
  }
  return color;
}

void main() {
  vec2 pos = gl_FragCoord.xy / scale - size*.5;
  vec2 p = pos/radius;
  float r = length(p);
  vec3 q = vec3(p/max(1.,r),sqrt(max(0.,1.-r*r)));
  float light = dot(axes*q,sun);
  vec3 color = space(pos);
  float alt = max(r-1.,0.);
  float haze = .17*exp(-alt*10.)+.31*exp(-alt*45.)+.55*exp(-alt*236.);
  color += vec3(.22,.61,1.)*haze*(.16+.84*smoothstep(-.4,.62,light));
  if(r<1.+1./radius) {
    vec3 planet = surface(q,light,pos);
    color = mix(color,planet,1.-smoothstep(-.7,.7,(r-1.)*radius*scale));
  }
  gl_FragColor = vec4(color,1.);
}`;

// Rasterize only the small Web Mercator window in view. The globe shader
// projects the atlas onto the sphere, so map pixels and clicks use one basis.
const styles = [
  ['park','#81a783'], ['water','#30658c'], ['waterway','#30658c',1.8],
  ['apron','#acb4b3'], ['building','#839194'], ['minor','#f7f6ea',1.5],
  ['major','#848f89',4.8], ['major','#ffda88',3.2], ['rail','#77828a',1.2],
  ['taxiway','#6c7a7e',2], ['runway','#435668',6], ['runway','#fff5d7',.8],
];

function paintTile({lines},z) {
  const tile=document.createElement('canvas');
  tile.width=tile.height=512;
  const ctx=tile.getContext('2d');
  ctx.scale(2,2);
  ctx.fillStyle='#cdd3c0';
  ctx.fillRect(0,0,256,256);
  ctx.lineJoin=ctx.lineCap='round';
  const paths=new Map();
  for(const [kind,points] of lines) {
    if(!points.length)continue;
    if(!paths.has(kind))paths.set(kind,new Path2D());
    const path=paths.get(kind);
    path.moveTo(points[0][0]*256,points[0][1]*256);
    for(let i=1;i<points.length;i++)path.lineTo(points[i][0]*256,points[i][1]*256);
  }
  for(const [kind,color,width] of styles) {
    const path=paths.get(kind);
    if(!path)continue;
    if(width) {
      const heavy=kind==='runway'||kind==='taxiway';
      ctx.lineWidth=width*clamp(2**((z-13)/(heavy?2:5)),.45,1.55);
      ctx.strokeStyle=color;
      ctx.setLineDash(kind==='runway'&&width<1?[4,4]:kind==='rail'?[2,2]:[]);
      ctx.stroke(path);
    } else {
      ctx.fillStyle=color;
      ctx.fill(path,'evenodd');
    }
  }
  return tile;
}

function mapLayer(uniforms,signal,redraw) {
  const atlas=document.createElement('canvas');
  const side=4, tileSize=512;
  atlas.width=atlas.height=1;
  const ctx=atlas.getContext('2d');
  const map=new T.CanvasTexture(atlas);
  map.flipY=false;
  map.generateMipmaps=false;
  map.minFilter=T.LinearFilter;
  uniforms.atlas={value:map};
  uniforms.windowMap={value:new T.Vector4()};
  const cache=new Map(), pending=new Set();
  let active='',region,revision=0,timer,queue=[];
  function place(job,tile) {
    if(job.revision!==revision||signal.aborted)return;
    ctx.drawImage(tile,job.i*tileSize,job.j*tileSize);
    map.needsUpdate=true;
    redraw();
  }
  async function load(job) {
    const {id,z,x,y}=job;
    pending.add(id);
    try {
      const url=new URL('../sim/earth/map',import.meta.url);
      url.search=new URLSearchParams({z,x,y});
      const response=await fetch(url,{signal});
      if(!response.ok)return;
      const tile=paintTile(await response.json(),z);
      if(signal.aborted)return;
      cache.set(id,tile);
      if(cache.size>32)cache.delete(cache.keys().next().value);
      place(job,tile);
    } catch {
      // Keep the imagery underneath unavailable tiles.
    } finally {
      pending.delete(id);
      pump();
    }
  }
  function pump(){
    while(queue.length&&pending.size<4&&!signal.aborted){
      const job=queue[0];
      if(pending.has(job.id))return;
      queue.shift();
      if(cache.has(job.id))place(job,cache.get(job.id));
      else load(job);
    }
  }
  signal.addEventListener('abort',()=>{
    clearTimeout(timer);
    cache.clear();
    map.dispose();
  },{once:true});
  function project(latitude,longitude) {
    if(!region)return;
    const {west,north,n}=region;
    const x=n*(.5+longitude/360)-west;
    const y=n*(.5-Math.asinh(Math.tan(latitude*radians))/(2*Math.PI))-north;
    uniforms.windowMap.value.set(x-n*Math.round((x-side/2)/n),y,n,side);
  }
  function prepare(west,north,n) {
    if(!region){
      atlas.width=atlas.height=side*tileSize;
      // Three textures cannot change dimensions after the first upload.
      map.dispose();
    } else {
      // Reuse the previous chart at the new scale while finer tiles arrive.
      const scale=n/region.n;
      const x=region.west*scale-west, y=region.north*scale-north;
      ctx.globalCompositeOperation='copy';
      ctx.drawImage(atlas,(x-n*Math.round(x/n))*tileSize,y*tileSize,
        atlas.width*scale,atlas.height*scale);
      ctx.globalCompositeOperation='source-over';
    }
    region={west,north,n};
    map.needsUpdate=true;
  }
  function updateMap(latitude,longitude,radius,width,height,immediate){
    const lat=latitude*radians;
    const pixels=2*Math.PI*radius*Math.cos(lat);
    const z=clamp(Math.floor(Math.log2(pixels/256)+1e-7),2,14), n=2**z;
    const x=n*(.5+longitude/360),y=n*(.5-Math.asinh(Math.tan(lat))/(2*Math.PI));
    const west=Math.round(x)-2, north=clamp(Math.round(y)-2,0,n-side);
    const range=(c,h)=>[Math.max(0,Math.floor(c-h)),Math.min(side-1,Math.floor(c+h))];
    const [left,right]=range(x-west,(width/2+35)*n/pixels);
    const [top,bottom]=range(y-north,(height/2+35)*n/pixels);
    const key=[z,west,north,left,right,top,bottom].join('/');
    if(key===active)return;
    active=key;
    revision++;
    queue=[];
    clearTimeout(timer);
    const refresh=()=>{
      prepare(west,north,n);
      for(let j=top;j<=bottom;j++)for(let i=left;i<=right;i++){
        const dx=west+i+.5-x,dy=north+j+.5-y;
        const tx=(west+i+n)%n,ty=north+j;
        const job={id:[z,tx,ty].join('/'),z,x:tx,y:ty,i,j,revision,distance:dx*dx+dy*dy};
        if(cache.has(job.id))place(job,cache.get(job.id));
        else queue.push(job);
      }
      queue.sort((a,b)=>a.distance-b.distance);
      pump();
      redraw();
    };
    if(immediate)refresh();
    else timer=setTimeout(refresh,95);
  }
  return {updateMap,project};
}

function globeSurface(canvas, signal, redraw) {
  const renderer = new T.WebGLRenderer({canvas, powerPreference:'low-power'});
  const camera = new T.Camera();
  const geometry = new T.PlaneGeometry(2,2);
  const scene = new T.Scene();
  const textures = [];
  const uniforms = {
    size:{value:new T.Vector2()}, scale:{value:1}, radius:{value:0},
    axes:{value:new T.Matrix3()}, sun:{value:new T.Vector3()}, marker:{value:new T.Vector3()},
  };
  const loader = new T.TextureLoader();
  const maps = {
    dayMap:'../sim/assets/planet/earth-july.webp',
    cloudMap:'../sim/assets/planet/clouds.webp',
    lightMap:'./earth-globe/BlackMarble_2016_01deg_gray.jpg',
  };
  for (const [key,path] of Object.entries(maps)) {
    const tex = loader.load(new URL(path,import.meta.url).href,redraw);
    tex.flipY = false;
    tex.wrapS = T.RepeatWrapping;
    textures.push(tex);
    uniforms[key] = {value:tex};
  }
  const {updateMap,project}=mapLayer(uniforms,signal,redraw);
  const material = new T.ShaderMaterial({
    uniforms, fragmentShader,
    vertexShader:'void main(){gl_Position=vec4(position.xy,0.,1.);}',
    depthTest:false, depthWrite:false,
  });
  const mesh = new T.Mesh(geometry,material);
  mesh.frustumCulled = false;
  scene.add(mesh);
  signal.addEventListener('abort',()=>{
    textures.forEach(tex=>tex.dispose());
    material.dispose();
    geometry.dispose();
    renderer.dispose();
    renderer.forceContextLoss();
    canvas.remove();
  },{once:true});
  function render(axes,sun,marker,radius,width,height,latitude,longitude) {
    // Clouds and lights can arrive after the base map.
    if (!uniforms.dayMap.value.image || !width || !height) return;
    const scale = Math.min(window.devicePixelRatio||1,2);
    if (width !== uniforms.size.value.x || height !== uniforms.size.value.y || scale !== uniforms.scale.value) {
      renderer.setPixelRatio(scale);
      renderer.setSize(width,height,false);
      uniforms.size.value.set(width,height);
      uniforms.scale.value = scale;
    }
    uniforms.axes.value.copy(axes);
    uniforms.sun.value.copy(sun);
    uniforms.marker.value.copy(marker);
    uniforms.radius.value = radius;
    project(latitude,longitude);
    renderer.render(scene,camera);
  }
  return {render,updateMap};
}

/** Drag to orbit, scroll or pinch to zoom, click the visible hemisphere to select. */
export function mountGlobe(host,{onSelect,onMode,signal=new AbortController().signal}) {
  signal.throwIfAborted();
  const canvas = document.createElement('canvas');
  Object.assign(canvas.style,{display:'block',width:'100%',height:'100%',cursor:'grab',touchAction:'none'});
  canvas.tabIndex = 0;
  canvas.setAttribute('aria-label','Earth. Drag or use arrow keys to rotate, zoom with plus and minus, click or press Enter to choose a location.');
  let latitude = 32, longitude = -106, zoom = 1, flight, frame;
  const rightLight = new T.Vector3(-.77,.37,.56).normalize();
  const marker = new T.Vector3(), sun = rightLight.clone().applyMatrix3(basis(latitude,longitude));
  const radius = ()=>base()*zoom;
  const redraw = ()=>{
    if (!frame && !signal.aborted) frame = requestAnimationFrame(draw);
  };
  const {render,updateMap} = globeSurface(canvas,signal,redraw);
  let local=false,target;
  function setMode(enabled){
    if(local===enabled)return;
    local=enabled;
    onMode?.(local);
  }
  function base(){return .444*Math.min(canvas.clientWidth,canvas.clientHeight);}
  function placeZoom(lat){return 2**13*267/(Math.PI*2*Math.cos(lat*radians)*Math.max(1,base()));}
  function zoomToPlace(){
    const [lat,lon]=target??[latitude,longitude];
    animate(lat,lon,placeZoom(lat));
  }
  function zoomOut(){
    animate(latitude,longitude,1);
  }
  function animate(lat,lon,end){
    const dy=limit(lat)-latitude, dx=wrap(lon-longitude);
    const change=Math.log(end/zoom);
    const duration=matchMedia('(prefers-reduced-motion: reduce)').matches
      ? 1 : Math.min(950,260+Math.hypot(dx,dy)*4+Math.abs(change)*100);
    flight={start:performance.now(),lat:latitude,lon:longitude,dy,dx,duration,initial:zoom,change};
    setMode(end*base()>415);
    if(local)updateMap(lat,lon,end*base(),canvas.clientWidth,canvas.clientHeight,true);
    redraw();
  }
  function draw(now) {
    frame = 0;
    if (flight) {
      const t = clamp((now-flight.start)/flight.duration,0,1);
      const f = t*t*(3-2*t);
      zoom = flight.initial*Math.exp(f*flight.change);
      latitude = flight.lat + f*flight.dy;
      longitude = wrap(flight.lon + f*flight.dx);
      sun.copy(rightLight).applyMatrix3(basis(latitude,longitude));
      if (t === 1) flight = undefined;
      else redraw();
    }
    if(!flight){
      setMode(radius()>415);
      if(local)updateMap(latitude,longitude,radius(),canvas.clientWidth,canvas.clientHeight,false);
    }
    render(basis(latitude,longitude),sun,marker,radius(),canvas.clientWidth,canvas.clientHeight,latitude,longitude);
  }
  function flyTo(lat,lon) {
    if (!Number.isFinite(lat) || !Number.isFinite(lon) || signal.aborted) return;
    target=[limit(lat),wrap(lon)];
    marker.set(0,0,1).applyMatrix3(basis(...target));
    animate(...target,flight ? flight.initial*Math.exp(flight.change) : zoom);
  }
  function select(x,y) {
    const d = x*x+y*y;
    if (d>1) return;
    const p = new T.Vector3(x,y,Math.sqrt(1-d)).applyMatrix3(basis(latitude,longitude));
    const lat = limit(Math.asin(clamp(p.y,-1,1))/radians);
    const lon = clamp(Math.atan2(p.z,p.x)/radians,-179.99999,179.99999);
    flyTo(lat,lon);
    onSelect?.(lat,lon);
  }
  const contacts = new Map();
  let moved = false;
  function separation() {
    const [a,b] = contacts.values();
    return Math.hypot(a.x-b.x,a.y-b.y);
  }
  function orbit(dx,dy) {
    flight = undefined;
    longitude = wrap(longitude+dx);
    latitude = limit(latitude+dy);
    redraw();
  }
  function magnify(ratio) {
    flight=undefined;
    zoom = clamp(zoom*ratio,.82,placeZoom(latitude)*8);
    redraw();
  }
  canvas.addEventListener('pointerdown',e=>{
    if (e.button !== 0) return;
    canvas.focus({preventScroll:true});
    canvas.setPointerCapture(e.pointerId);
    moved = contacts.size > 0;
    contacts.set(e.pointerId,{x:e.clientX,y:e.clientY});
    canvas.style.cursor = 'grabbing';
  },{signal});
  canvas.addEventListener('pointermove',e=>{
    const p = contacts.get(e.pointerId);
    if (!p) return;
    const dx = e.clientX-p.x, dy = e.clientY-p.y;
    if (!moved && Math.hypot(dx,dy)<4) return;
    moved = true;
    const old = contacts.size===2 && separation();
    p.x = e.clientX;
    p.y = e.clientY;
    if (old) magnify(separation()/old);
    else if (contacts.size===1) orbit(-dx/radius()/radians/Math.cos(latitude*radians),dy/radius()/radians);
  },{signal});
  function release(e) {
    if (!contacts.delete(e.pointerId)) return;
    if (!contacts.size) canvas.style.cursor='grab';
    if (moved || e.type !== 'pointerup') return;
    const rect = canvas.getBoundingClientRect();
    select((e.clientX-rect.left-rect.width/2)/radius(), (rect.top+rect.height/2-e.clientY)/radius());
  }
  for (const name of ['pointerup','pointercancel','lostpointercapture']) {
    canvas.addEventListener(name,release,{signal});
  }
  canvas.addEventListener('wheel',e=>{
    e.preventDefault();
    magnify(Math.exp(-e.deltaY*(e.deltaMode === 1 ? .045 : .0014)));
  },{signal,passive:false});
  canvas.addEventListener('keydown',e=>{
    const step = (e.shiftKey ? 20 : 5)/zoom;
    const action = {
      ArrowUp:()=>orbit(0,step),ArrowDown:()=>orbit(0,-step),
      ArrowRight:()=>orbit(step,0),ArrowLeft:()=>orbit(-step,0),
      '+':()=>magnify(1.35),'=':()=>magnify(1.35),'-':()=>magnify(1/1.35),
      Enter:()=>select(0,0),' ':()=>select(0,0),
    }[e.key];
    if (typeof action==='function') {
      e.preventDefault();
      action();
    }
  },{signal});
  host.append(canvas);
  const resize = new ResizeObserver(redraw);
  resize.observe(canvas);
  signal.addEventListener('abort',()=>{
    resize.disconnect();
    cancelAnimationFrame(frame);
  },{once:true});
  redraw();
  return {flyTo,zoomToPlace,zoomOut};
}
