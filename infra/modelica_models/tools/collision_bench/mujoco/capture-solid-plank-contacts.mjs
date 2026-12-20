// SPDX-License-Identifier: Apache-2.0
// Record MuJoCo's sole-plank contacts at fixed robot poses as a fixture for
// check-ocean-solid-plank-manifold.mjs: each foot pose and every contact the
// pinned MuJoCo release reports for it, with its own point, gap and normal.
import assert from 'node:assert/strict';
import {readFile, writeFile} from 'node:fs/promises';
import {resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import {meshPose} from './native-convex-mesh.mjs';

const [mujocoDir, modelPath, statesPath, output] = process.argv.slice(2);
assert(output, 'Usage: node capture-solid-plank-contacts.mjs MUJOCO_DIR MODEL.mjb STATES.json OUTPUT.json');
const {default: loadMuJoCo} = await import(pathToFileURL(resolve(mujocoDir, 'mujoco.js')));
const version = JSON.parse(await readFile(resolve(mujocoDir, 'package.json'), 'utf8')).version;
const mj = await loadMuJoCo();
const vfs = new mj.MjVFS();
let model, data;
try {
  vfs.addBuffer('model.mjb', await readFile(modelPath));
  model = mj.MjModel.from_binary_path('model.mjb', vfs);
  data = new mj.MjData(model);
  const name = geom => mj.mj_id2name(model, mj.mjtObj.mjOBJ_GEOM.value, geom);
  const feet = ['left_foot_collision', 'right_foot_collision'];
  const cases = [];
  for (const {label, qpos} of JSON.parse(await readFile(statesPath, 'utf8'))) {
    assert.equal(qpos.length, model.nq, `${label}: the pose must set every coordinate`);
    data.qpos.set(qpos);
    mj.mj_forward(model, data);
    const pairs = new Map();
    for (let i = 0; i < data.ncon; ++i) {
      const c = data.contact.get(i);
      const [board, foot] = Array.from(c.geom, name);
      if (!board.startsWith('board_') || !feet.includes(foot)) continue;
      const key = `${board}|${foot}`;
      if (!pairs.has(key)) pairs.set(key, {label, board, foot, footPose: meshPose(data, c.geom[1]), contacts: []});
      pairs.get(key).contacts.push({point: Array.from(c.pos), gap: c.dist, normal: Array.from(c.frame.slice(0, 3))});
    }
    cases.push(...pairs.values());
  }
  await writeFile(output, JSON.stringify({mujoco: version, cases}, null, 1) + '\n');
  console.log(JSON.stringify({mujoco: version, cases: cases.length,
    contacts: cases.map(c => c.contacts.length)}));
} finally {
  data?.delete();
  model?.delete();
  vfs.delete();
}
