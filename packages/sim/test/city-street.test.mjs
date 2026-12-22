import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import test from 'node:test';

const resources=new URL('../../../modelica/Rumoca/Worlds/City/',import.meta.url);

test('block fill leaves all four rounded corners to the junction mesh',async()=>{
  const [bytes,layout]=await Promise.all([
    readFile(new URL('Resources/Visualization/City.glb',resources)),
    readFile(new URL('Layout.mo',resources),'utf8'),
  ]);
  const city=JSON.parse(bytes.toString('utf8',20,20+bytes.readUInt32LE(12)));
  const frontage=Number(layout.match(/frontageOffset\(unit="m"\)=([\d.]+)/)[1]);
  const lots=city.nodes.filter(node=>/^Block \d+ paving$/.test(node.name));
  assert.equal(lots.length,4);
  for(const {mesh,translation} of lots){
    const {POSITION}=city.meshes[mesh].primitives[0].attributes;
    const {min,max}=city.accessors[POSITION];
    for(const axis of [0,2]){
      const nearest=Math.sign(translation[axis])*(translation[axis]+(translation[axis]>0?min[axis]:max[axis]));
      assert.ok(nearest>=frontage-1e-5,'paving must start behind the street corner');
    }
  }
});
