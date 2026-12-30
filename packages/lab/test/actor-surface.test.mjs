import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import test from 'node:test';
import {loadFmuIndex,openFmuSession} from '../viewer/fmu-session.mjs';
import {fileFetch} from './runtime-test-support.mjs';

const runtime=process.env.ACTOR_SURFACE_RUNTIME;
test('the garment mask preserves exposed skin as the surface FMU moves between vertices', {
  skip: runtime ? false : 'set ACTOR_SURFACE_RUNTIME to the compiled Momentum.SurfaceSample runtime',
},async()=>{
  const base=pathToFileURL(resolve(runtime)+'/');
  const manifest=JSON.parse(await readFile(new URL('manifest.json',base),'utf8'));
  const index=await loadFmuIndex(new URL(manifest.index,base),manifest.sha256,{fetch:fileFetch});
  const sim=await openFmuSession({base,index,fetch:fileFetch});
  try{
    const write=sim.bind_inputs('["outfit","point[1]","point[2]","point[3]"]');
    const read=sim.bind_outputs('["clothingDepth"]');
    for(const outfit of [1,2]){
      for(const [part,x,y,hidden] of [
        ['torso',0,1.25,true],['face',0,1.62,false],['upper arm',.32,1.25,outfit===2],
        ['hand',.60,1.05,false],['thigh',.12,.65,true]
      ]){
        sim.write_bound(write,Float64Array.of(outfit,x,y,.04));
        sim.step(.0001);
        assert.equal(sim.read_bound(read)[0]>0,hidden,'outfit '+outfit+' '+part);
      }
    }
  }finally{sim.free();}
});
