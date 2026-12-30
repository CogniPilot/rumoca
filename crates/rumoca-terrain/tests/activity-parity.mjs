// SPDX-License-Identifier: Apache-2.0
// RUMOCA_LAB_SITE=/path/to/site cargo test --release --manifest-path crates/rumoca-terrain/Cargo.toml \
//   --bin rumoca-terrain staged_activity_matches -- --ignored --nocapture
import {readFileSync} from 'node:fs';
import {pathToFileURL} from 'node:url';
import {gunzipSync} from 'node:zlib';

const [modulePath, file, times] = process.argv.slice(2);
const {streetProgress, streetPose, streetWalkerLook, streetWalkerJoint, vehicleActor} =
  await import(pathToFileURL(modulePath));
const packed = readFileSync(file);
const {routes} = JSON.parse(file.endsWith('.gz') ? gunzipSync(packed) : packed);
const tracks = routes.map(route => ({route, end: 1}));

// Walk forward like the browser, independently of Rust's binary search.
// Use the declared output order and include subjects beyond the draw distance.
function sample(track, [seconds, sun, eye]) {
  const {id, walk, speed, offset, activity, threshold, points, wheelTravel} = track.route;
  const length = points.at(-1)[3];
  const progress = streetProgress({}, seconds, speed, offset, length, sun, ...activity, threshold);
  const row = {id, progress: Object.values(progress)};
  if (!progress.active) return row;
  if (progress.station < points[track.end - 1][3]) track.end = 1;
  while (track.end < points.length - 1 && progress.station >= points[track.end][3]) track.end++;
  const i = track.end;
  row.end = i;
  const a = points[i - 1], b = points[i];
  const pose = streetPose({}, progress.station, progress.travel, speed, Number(walk), ...eye,
    ...a, ...b, wheelTravel?.[i - 1] ?? a[3], wheelTravel?.[i] ?? b[3],
    ...(points[i - 2] ?? points.at(-2)), ...(points[i + 1] ?? points[1]), length, id);
  row.pose = Object.values(pose);
  if (walk) {
    row.look = Object.values(streetWalkerLook({}, id));
    row.joints = Array.from({length: 14}, (_, channel) =>
      Object.values(streetWalkerJoint({}, channel + 1, pose.phase, pose.walking)));
  } else {
    row.car = Object.values(vehicleActor({}, id, ...eye, pose.x, pose.y, pose.z, pose.odometer, sun));
  }
  return row;
}

process.stdout.write(JSON.stringify(JSON.parse(times).map(tick => tracks.map(t => sample(t, tick)))));
