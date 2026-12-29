import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {test} from 'node:test';
import {MeshStandardMaterial, RepeatWrapping, ShaderLib, Texture} from '../viewer/vendor/three.module.mjs';
import {modelicaTextureAddress} from '../viewer/modelica-textures.mjs';
import {applySurfaceAppearance, bindSurfaceProgram, projectSurfaceAppearance} from '../viewer/surface-appearance.mjs';
import {SurfaceFragmentStage, surfaceRoles} from '../viewer/generated/earth-materials.mjs';

test('Modelica selects scenery materials, camera layers and treatment precedence', () => {
  const role = (name, material = '') => surfaceRoles({name}, {name: material});
  assert.deepEqual(role('Terrain1', 'Runway ASPHALT'), {
    detail: 'pavement', ground: true, visible: true, water: false, distant: false, coated: true,
  });
  assert.equal(role('Terrain1', 'broadleaf').detail, 'grass');
  assert.deepEqual(role('Forest', 'tree-02'), {
    detail: 'crown', ground: false, visible: false, water: false, distant: true, coated: true,
  });
  assert.equal(role('Runway paint').coated, true);
  assert.equal(role('Hangar').visible, true);
  assert.equal(role('Lafayette_water').water, true);
  assert.equal(role('Lafayette_water_Bridge').water, false);
  assert.equal(role('Vehicle', 'street-tree-02').detail, undefined);
});

test('Modelica samples the sail texture edge without wrapping across the cloth', () => {
  const cloth = new Texture();
  assert.deepEqual(modelicaTextureAddress(cloth), ['clamp-to-edge', 'clamp-to-edge']);
  cloth.wrapS = RepeatWrapping;
  assert.deepEqual(modelicaTextureAddress(cloth), ['repeat', 'clamp-to-edge']);
});

test('Hobie sail prints share the model declaration across renderer adapters', async () => {
  const file = new URL('../../../modelica/packs/RumPakStd/Entities/Hobie16/Resources/Visualization/sail-appearance.json', import.meta.url);
  const surfaces = JSON.parse(await readFile(file, 'utf8'));
  const raceNumber = new Texture();
  const programKeys = [];
  for (const declaration of Object.values(surfaces)) {
    const material = new MeshStandardMaterial();
    applySurfaceAppearance(material, declaration, {raceNumber});
    assert.deepEqual(material.userData.surfaceAppearance, {
      wovenFabric: true,
      print: {map: raceNumber, uv: declaration.print.uv},
    });
    const shader = {...ShaderLib.standard, uniforms:{}};
    material.onBeforeCompile(shader);
    assert.equal(shader.vertexShader, ShaderLib.standard.vertexShader);
    assert.equal(shader.fragmentShader, SurfaceFragmentStage);
    assert.equal(shader.uniforms.surfacePrint.value, raceNumber);
    assert.deepEqual(shader.uniforms.surfacePrintUv.value, declaration.print.uv);
    programKeys.push(material.customProgramCacheKey());
  }
  assert.equal(programKeys[0], programKeys[1], 'Both UV rectangles use the same shader');
});

test('a late decal uses the renderer texture and preserves the shared native material', () => {
  const source={userData:{name:'sail'}}, target=new MeshStandardMaterial();
  const uniforms={viewTime:{value:5}}, decal={texture:'raceNumber',uv:[0.2,0.4,0.1,0.2]};
  const original={image:{}}, projection=new Texture(original.image);
  let uploads=0;
  const texture=value=>{
    assert.equal(value, original);
    uploads++;
    return projection;
  };
  bindSurfaceProgram(target,{uniforms});
  applySurfaceAppearance(source,{wovenFabric:true,print:decal},{raceNumber:original});
  projectSurfaceAppearance(source,target,texture);
  const version=target.version;
  projectSurfaceAppearance(source,target,texture);
  assert.equal(uploads,2,'each frame can refresh a changed canvas');
  assert.equal(target.version,version,'no recompile for unchanged material bindings');
  assert.equal(source.userData.surfaceAppearance.print.map,original);
  assert.equal(target.userData.surfaceAppearance.print.map,projection);
  const shader={uniforms:{}};
  target.onBeforeCompile(shader);
  assert.equal(shader.fragmentShader,SurfaceFragmentStage);
  assert.equal(shader.uniforms.surfacePrint.value,projection);
  assert.equal(shader.uniforms.viewTime,uniforms.viewTime);
  assert.equal(target.defines.LAB_SURFACE_PRINT,1);
  assert.equal(target.defines.LAB_SURFACE_WOVEN,1);
  delete source.userData.surfaceAppearance;
  projectSurfaceAppearance(source,target,texture);
  assert.equal(target.defines.LAB_SURFACE_PRINT,undefined);
  assert.equal(target.defines.LAB_SURFACE_WOVEN,undefined);
});

test('Purdue shares aerial albedo across terrain levels and leaves pavement independent', async () => {
  const source = '../../../modelica/packs/RumPakStd/Worlds/PurdueAirport/Resources/Visualization/';
  const bytes = await readFile(new URL(source + 'PurdueAirport.glb', import.meta.url));
  const gltf = JSON.parse(bytes.toString('utf8', 20, 20 + bytes.readUInt32LE(12)));
  const photos = gltf.materials.filter(m => m.name.startsWith('NAIP '));
  assert.equal(photos.length, 3);
  const factors = photos.map(({pbrMetallicRoughness: pbr}) => {
    assert.ok(pbr.baseColorTexture);
    const [r, g, b, a] = pbr.baseColorFactor;
    assert.ok(0 < r && r < g && 0 < b && b < g && g < 1);
    assert.equal(a, 1);
    return pbr.baseColorFactor;
  });
  assert.deepEqual(factors[0], factors[1]);
  assert.deepEqual(factors[1], factors[2]);
  const paved = gltf.materials.filter(m => /asphalt/i.test(m.name) && m.pbrMetallicRoughness.baseColorTexture);
  assert.equal(paved.length, 2);
  for (const {pbrMetallicRoughness: pbr} of paved) {
    assert.deepEqual(pbr.baseColorFactor ?? [1, 1, 1, 1], [1, 1, 1, 1]);
  }
});
