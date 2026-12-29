import test from 'node:test';
import assert from 'node:assert/strict';
import {PerspectiveCamera,Vector3} from '../viewer/vendor/three.module.mjs';
import {solarProjection} from '../viewer/earth-flare.mjs';

for(const [name,width,height,left,bottom] of [
  ['centred',1280,720,0,0],['side drawer',1894,943,642,0],['bottom drawer',600,880,0,416],
]){
  test('solar glare and sky share a pixel with '+name,()=>{
    const camera=new PerspectiveCamera(48,width/height,.05,24000);
    camera.setViewOffset(width,height,-left/2,bottom/2,width,height);
    camera.position.set(-420,1850,312);
    camera.lookAt(-419,1850.05,311.9);
    camera.updateMatrixWorld(true);
    const world=new Vector3(1,.13,-.19).normalize();
    const sun=new Vector3(world.x,-world.z,world.y);
    const clip=camera.position.clone().addScaledVector(world,16000).project(camera);
    for(const scale of [.75,1,2]) {
      const p=solarProjection(camera,sun,true,height*scale,new Vector3());
      assert.ok(p.z>0);
      assert.ok(Math.abs(p.x/p.z-clip.x*width*scale*.5)<1e-6);
      assert.ok(Math.abs(p.y/p.z-clip.y*height*scale*.5)<1e-6);
    }
  });
}

test('a shifted frustum clips glare at the visible edges',()=>{
  const camera=new PerspectiveCamera(90,1,.1,100);
  camera.setViewOffset(800,800,-200,0,800,800);
  camera.updateMatrixWorld(true);
  const project=x=>solarProjection(camera,new Vector3(x,1,.03),true,800,new Vector3());
  assert.equal(project(.6).z,0);
  assert.ok(project(-1.2).z>0);
  camera.clearViewOffset();
  assert.ok(project(.6).z>0);
  assert.equal(project(-1.2).z,0);
});
