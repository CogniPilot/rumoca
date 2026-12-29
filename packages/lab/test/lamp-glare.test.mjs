import assert from 'node:assert/strict';
import {test} from 'node:test';
import * as T from '../viewer/vendor/three.module.mjs';
import {lampGlare} from '../viewer/lamp-glare.mjs';

test('lamp glare tests against the same depth as the airport and leaves the buffer alone',()=>{
  const scene=new T.Scene(), scope=new AbortController();
  const lamps={data:new Float32Array(48),count:0};
  const show=lampGlare(T,scene,lamps,{value:new T.Vector3()},scope.signal);
  const panel=scene.getObjectByName('Directed lamp glare');
  const {material}=panel;
  assert.equal(material.depthTest,true);
  assert.equal(material.depthWrite,false);
  for(const stage of ['vertex','fragment']){
    for(const directive of ['logdepthbuf_pars_','logdepthbuf_']){
      assert.ok(material[stage+'Shader'].includes('#include <'+directive+stage+'>'));
    }
  }
  show(true);
  assert.equal(panel.visible,false);
  lamps.count=2;
  show(true);
  assert.equal(panel.visible,true);
  assert.equal(panel.count,2);
  show(false);
  assert.equal(panel.visible,false);
  scope.abort();
  assert.deepEqual(scene.children,[]);
});
