import {readFile, writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {linkPoseColumns, sceneFormat, traceFormat, validateScene, validateTrace} from './viewer/render-contract.mjs';

const [assets, csv, output, source] = process.argv.slice(2);
if (!assets || !csv || !output || !source) {
  throw new Error('Usage: node packages/sim/export-multibody-trace.mjs ASSET_MANIFEST LINK_POSE_CSV OUTPUT_DIRECTORY SOURCE_LABEL');
}

const manifest = JSON.parse(await readFile(assets, 'utf8'));
const scene = validateScene({...manifest, format:sceneFormat, frame:'ENU'});
const [header, ...lines] = (await readFile(csv, 'utf8')).trim().split(/\r?\n/);
const columns = header.match(/"(?:[^"]|"")*"|[^,]+/g).map(name => name.replace(/^"|"$/g, '').replaceAll('""', '"'));
const indices = new Map(columns.map((name, i) => [name, i]));
const poseColumns = scene.bodyNames.flatMap((_, row) => Array.from({length:linkPoseColumns}, (_, col) =>
  indices.get(`linkPose[${row + 1},${col + 1}]`)));
if (poseColumns.includes(undefined) || !indices.has('time')) throw new Error('The CSV does not contain every Modelica link-pose column');
const times = [];
const poses = [];
for (const line of lines) {
  const values = line.split(',');
  times.push(Number(values[indices.get('time')]));
  poses.push(poseColumns.map(i => Number(values[i])));
}
const trace = validateTrace({format:traceFormat, frame:'ENU', source, times, poses}, scene.bodyNames.length);
await writeFile(join(output, 'scene.json'), JSON.stringify(scene));
await writeFile(join(output, 'poses.json'), JSON.stringify(trace));
