// Usage: node packages/lab/check-cloud-depth.mjs http://localhost:8080/sim/
import assert from 'node:assert/strict';
import {createRequire} from 'node:module';

async function measure(logarithmicDepthBuffer) {
  const T=await import('./vendor/three.module.mjs');
  const {cloudLayer,cloudField}=await import('./earth-clouds.mjs');
  const {viewMaterials}=await import('./material-bindings.mjs');
  const scene=new T.Scene(), stop=new AbortController();
  const renderer=new T.WebGLRenderer({logarithmicDepthBuffer});
  renderer.setSize(192,108);
  const camera=new T.PerspectiveCamera(48,192/108,.05,24000);
  camera.position.y=1650;
  camera.updateMatrixWorld();
  const vapor=cloudField(T);
  // Constant mass makes the optical depth depend only on distance.
  vapor.image.data.fill(128);
  const uniforms={
    sunDir:{value:new T.Vector3(1,0,1).normalize()},moonDir:{value:new T.Vector3()},
    cloudLimits:{value:new T.Vector2(1050,2300)},cloudTravel:{value:new T.Vector2()},
    layers:{value:new T.Vector3(1,0,0)},opticalRange:{value:24000},vaporField:{value:vapor},
  };
  const draw=cloudLayer(scene,renderer,uniforms,stop.signal);
  const panel=new T.Mesh(new T.PlaneGeometry(2,2),new T.MeshBasicMaterial({color:0}));
  scene.add(panel);
  const gl=renderer.getContext(), pixel=new Uint8Array(4);
  const readings=[];
  for(const distance of [1,30,40,95,300,850]) {
    panel.position.copy(camera.position);
    panel.position.z-=distance;
    panel.scale.setScalar(distance);
    draw(camera,'low',0,{low:1});
    renderer.render(scene,camera);
    gl.readPixels(96,54,1,1,gl.RGBA,gl.UNSIGNED_BYTE,pixel);
    readings.push(pixel[1]);
  }
  // A featureless surface isolates attenuation from the moving volume.
  const moving=cloudField(T);
  uniforms.vaporField.value=moving;
  camera.position.set(0,980,0);
  camera.lookAt(600,0,-850);
  camera.updateMatrixWorld();
  panel.position.set(0,0,0);
  panel.scale.setScalar(20000);
  panel.rotation.x=-Math.PI/2;
  panel.material.color.set(0xffffff);
  function surface(travel) {
    uniforms.cloudTravel.value.set(travel,travel*.32);
    draw(camera,'high',0,{low:.45});
    renderer.render(scene,camera);
    const frame=new Uint8Array(192*108*4);
    gl.readPixels(0,0,192,108,gl.RGBA,gl.UNSIGNED_BYTE,frame);
    return frame.filter((_,i)=>i%4===1);
  }
  const first=surface(0),still=surface(0),wind=surface(1100);
  const changed=wind.filter((value,i)=>Math.abs(value-first[i])>8).length;
  const shadow={min:Math.min(...first),max:Math.max(...first),moving:changed/first.length,
    stable:still.every((value,i)=>value===first[i])};
  // Above an opaque cloud deck, swapping the land below for a flowing
  // channel should not trace the river shape across the cloud tops.
  const materials=viewMaterials(T,scene,undefined,stop.signal);
  const channel=new T.Mesh(panel.geometry,new T.MeshStandardMaterial({name:'Reach'}));
  channel.material.userData.waterFlow=[.1,-.8,0,.9];
  channel.scale.copy(panel.scale);
  channel.rotation.copy(panel.rotation);
  channel.position.y=160;
  scene.add(channel);
  materials.apply(channel,true);
  camera.position.set(0,2800,0);
  camera.lookAt(0,0,-800);
  camera.updateMatrixWorld();
  uniforms.vaporField.value=vapor;
  function above(visible,cover) {
    channel.visible=visible;
    uniforms.layers.value.x=cover;
    draw(camera,'low',0,{low:cover});
    renderer.render(scene,camera);
    gl.readPixels(96,54,1,1,gl.RGBA,gl.UNSIGNED_BYTE,pixel);
    return pixel[0];
  }
  const aerial={clear:above(true,0),river:above(true,1),land:above(false,1)};
  stop.abort();
  moving.dispose();
  vapor.dispose();
  panel.geometry.dispose();
  panel.material.dispose();
  const error=gl.getError();
  renderer.dispose();
  return {readings,shadow,aerial,error};
}

const {chromium}=createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE??'playwright-core');
const browser=await chromium.launch({
  executablePath:process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE,
  args:(process.env.PLAYWRIGHT_CHROMIUM_ARGS??'').split(' ').filter(Boolean),
});
try{
  const page=await browser.newPage();
  const entry=new URL('cloud-depth-check.html?renderer=three',process.argv[2]);
  await page.route(entry.href,route=>route.fulfill({contentType:'text/html',body:'<!doctype html>'}));
  await page.goto(entry.href);
  for(const logDepth of [true,false]){
    const {readings,shadow,aerial,error}=await page.evaluate(measure,logDepth);
    console.log({logDepth,readings,shadow,aerial});
    assert.ok(Math.abs(aerial.land-aerial.clear)>40,'water must be distinct in clear weather');
    assert.ok(Math.abs(aerial.land-aerial.river)<12,'clouds must cover both land and water');
    assert.ok(shadow.stable,'a paused cloud field must stay still');
    assert.ok(shadow.max-shadow.min>24,'a broken cloud deck must cast visible shadows');
    assert.ok(shadow.moving>.05,'wind must advect the shadows');
    assert.equal(error,0);
    const [seat,near,mid,jet,far,bank]=readings;
    assert.ok(seat<6 && seat<near && near<mid && mid<jet && jet<far && far<bank);
    assert.ok(mid-near<bank*.15,'crossing 35 m must not introduce a full column of cloud');
    assert.ok(jet<bank*.75,'the nearby airframe must remain visible');
  }
}finally{await browser.close();}
