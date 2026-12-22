import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {test} from 'node:test';
import {MeshStandardMaterial, Texture} from '../viewer/vendor/three.module.mjs';
import {applySurfaceAppearance} from '../viewer/surface-appearance.mjs';

test('Hobie sail prints share the model declaration across renderer adapters', async () => {
  const file = new URL('../../../modelica/packs/RumPakStd/Entities/Sailboat/Hobie16/Resources/Visualization/sail-appearance.json', import.meta.url);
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
    const shader = {
      uniforms: {},
      vertexShader: '#include <uv_pars_vertex>\n#include <uv_vertex>',
      fragmentShader: '#include <map_fragment>\n#include <roughnessmap_fragment>\n#include <opaque_fragment>',
    };
    material.onBeforeCompile(shader);
    assert.equal(shader.uniforms.surfacePrint.value, raceNumber);
    assert.deepEqual(shader.uniforms.surfacePrintUv.value, declaration.print.uv);
    programKeys.push(material.customProgramCacheKey());
  }
  assert.equal(programKeys[0], programKeys[1], 'Both UV rectangles use the same shader');
});
