import {readFile, writeFile} from 'node:fs/promises';
import {join} from 'node:path';

const [solvePath, output] = process.argv.slice(2);
if (!solvePath || !output) throw new Error('Usage: node packages/sim/prepare-agibot-preview-runner.mjs SOLVE_JSON GENERATED_DIRECTORY');
const {layout, solve_layout: solve} = JSON.parse(await readFile(solvePath, 'utf8'));
if (solve.state_scalar_count !== 115 || layout.bindings.position?.Y?.index !== 0 || layout.bindings.velocity?.Y?.index !== 58) {
  throw new Error('The preview runner expects the A3 Ultra P1 floating-base state layout');
}
const fields = [
  'windENU', 'effort', 'contactPoint', 'contactNormal', 'contactGap', 'activeContacts', 'contactBody',
  'bodyPosition', 'bodyRotation', 'position', 'velocity', 'rig.sphereBody', 'rig.sphereCentre', 'rig.sphereRadius',
];
const aliases = fields.map(field => {
  const entry = layout.bindings[field];
  const index = (entry?.P ?? entry?.Y)?.index;
  if (!Number.isSafeInteger(index) || index < 0) throw new Error(`Missing Solve IR storage for ${field}`);
  return `constexpr int ${field.replace('.', '_')} = ${index};`;
});
await writeFile(join(output, 'bindings.hpp'), `#pragma once
namespace slot {
${aliases.join('\n')}
}
constexpr int ny = ${layout.y_scalars}, np = ${layout.p_scalars}, nx = ${solve.state_scalar_count};
`);
await writeFile(join(output, 'host.cpp'), `struct LaunchDim { int x; };
static constexpr LaunchDim blockIdx{0}, blockDim{1}, threadIdx{0};
#define __global__
#define __device__
#define __host__
#include "AgibotPolicyPlant_ode.cu"

// The preview evaluates one lane on the host.
extern "C" void attachPlantWorkspace() {
#ifdef AGIBOTPOLICYPLANT_TYPED_WORKSPACE_BYTES
  alignas(64) static unsigned char storage[AGIBOTPOLICYPLANT_TYPED_WORKSPACE_BYTES];
  AgibotPolicyPlant_typed_workspace_attach(storage);
#endif
}
`);
