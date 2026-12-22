import assert from 'node:assert/strict';
import test from 'node:test';
import {supportPlanes} from '../viewer/agibot-preview.mjs';
import {boardwalkGuards, curbHeight, guardSampler, islandObstacleInput, islandObstacleSlots} from '../viewer/island-obstacles.mjs';
import {cocktailScale} from '../viewer/microduck-cocktail.mjs';

test('the bridge joins both toe boards with a clear opening between the posts', () => {
  const sections = Array.from({length: 32}, (_, i) => {
    const angle = Math.PI * i / 16;
    return [2, 3].map(r => [r * Math.sin(angle), -r * Math.cos(angle), 1]);
  });
  const spur = [-.425, .425, -4.5, -2.97];
  const roof = {x: 0, y: -5.25, width: 2, length: 1.5, height: 1};
  const {boards, posts, ropes} = boardwalkGuards({sections, deckHeight: 1}, spur, roof, () => 0);
  assert.ok(curbHeight < .1);
  for (const x of [-.425, .425]) {
    for (const y of [-4.5, -2.97]) {
      const joining = boards.filter(([u, v, , half]) => Math.abs(Math.hypot(x - u, y - v) - half) < .005);
      assert.equal(joining.length, 2);
      assert.equal(posts.filter(([u, v]) => Math.hypot(x - u, y - v) < .001).length, 1);
    }
  }
  assert.ok(ropes.some(([,,z]) => z >= 2));
  assert.ok(!ropes.some(([x, y, , u, v]) => Math.abs(x + u) < .8 && (y + v) / 2 < -2.5));
});

test('guard contacts rotate into the walking frame without changing measured pelvis height', () => {
  const guards = {boards: [], posts: [], ropes: [[1, 3, 5, 3, 3, 5, .018]]};
  const sample = supportPlanes([2, 2, 4], Math.PI / 2, () => 4, guards);
  const planes = JSON.parse(sample(new Float64Array(78), [.95, 0, 1], [.95, 0, 1]));
  assert.deepEqual(planes.slice(104, 108), [0, 0, 1, 0]);
  const [nx, ny, nz, d] = planes.slice(108);
  assert.ok(Math.abs(nx + 1) < 1e-8 && Math.hypot(ny, nz) < 1e-8);
  assert.ok(Math.abs(.95 * nx + d - .032) < 1e-8);
  const nearby = guardSampler(guards);
  assert.equal(nearby(2, 3, 4.01, .01, []), undefined);
});

test('the reference cocktail scales to one foot at the rim', () => {
  assert.equal(.164 * cocktailScale, .3048);
});

test('nearby guard contacts survive moving objects entering and leaving a cell', () => {
  const rope = [1, 2, .2, 1, 2.4, .2, .018];
  const sample = islandObstacleInput({caps: [rope]}, {x: 1, y: 2, z: 0});
  const point = {x: 1.1, y: 2.2, z: .2};
  const offset = 7 * islandObstacleSlots;
  const first = sample(point).slice(offset);
  assert.equal(first[6], .018);
  const mixed = sample(point, [1.1, 2.2, .2, 1.1, 2.2, .3, .05]);
  assert.ok(mixed.slice(offset).includes(.05));
  assert.deepEqual(sample(point).slice(offset), first);
  assert.equal(sample(point), undefined);
  assert.ok(sample({...point, x: 5}).every(value => value === 0));
});
