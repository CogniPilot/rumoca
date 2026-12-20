import assert from "node:assert/strict";
import test from "node:test";

import {
  gpuPIndexForName,
  gpuPeriodicClock,
  gpuRk4StepPlan,
  gpuLaneFaultMessage,
  gpuLaneStatus,
  gpuTypedWorkspace,
} from "../runtime/rumoca_gpu.js";

test("GPU RK4 plan separates output interval from internal fixed step", () => {
  const plan = gpuRk4StepPlan(0, 30, 0.1, 0.0125);

  assert.equal(plan.outputCount, 300);
  assert.equal(plan.internalSteps, 2400);
  assert.equal(plan.outputDt, 0.1);
  assert.equal(plan.internalDt, 0.0125);
});

test("GPU RK4 plan handles a final partial output interval", () => {
  const plan = gpuRk4StepPlan(0, 1.05, 0.1, 0.0125);

  assert.equal(plan.outputCount, 11);
  assert.equal(plan.internalSteps, 84);
});

test("GPU input binding helper finds named P slots from solve layout", () => {
  const prep = {
    var_layout: {
      bindings: {
        x: { Y: { index: 0, byte_offset: 0 } },
        aoa_cmd: { P: { index: 3, byte_offset: 24 } },
      },
    },
  };

  assert.equal(gpuPIndexForName(prep, "aoa_cmd"), 3);
  assert.equal(gpuPIndexForName(prep, "x"), null);
  assert.equal(gpuPIndexForName(prep, "missing"), null);
});

test("periodic GPU events keep absolute phase across partial RK4 steps", () => {
  const clock = gpuPeriodicClock({period: [1, 10], phase: [1, 20], anchor: "absolute"}, 0);
  assert.equal(clock.next, 0.05);
  assert.equal(clock.consume(0.049), false);
  for (let i = 0; i < 1200; i++) {
    const t = 0.05 + i * 0.1;
    assert.equal(clock.consume(t), true);
    assert.equal(clock.consume(t), false);
  }
  const restart = gpuPeriodicClock({period: [1, 10], phase: [1, 20], anchor: "absolute"}, 0.23);
  assert.equal(restart.next, 0.25);
  const relative = gpuPeriodicClock({period: [1, 10], phase: [0, 1], anchor: "simulation_start"}, 5);
  assert.equal(relative.consume(5), true);
  assert.equal(relative.consume(5), false);
  assert.throws(() => gpuPeriodicClock({period: [0, 1], phase: [1, 1], anchor: "absolute"}, 0));
});

test("GPU typed workspace reads its binding and cell count from the layout", () => {
  assert.equal(gpuTypedWorkspace({algebraic_refresh: "refresh_algebraics"}), null);
  assert.deepEqual(
    gpuTypedWorkspace({
      algebraic_refresh: "refresh_algebraics",
      typed_workspace: {binding: 6, cells_per_lane: 101726},
    }),
    {binding: 6, words: 101726},
  );
  assert.throws(() => gpuTypedWorkspace({typed_workspace: {binding: 6, cells_per_lane: 8}}));
  assert.throws(() => gpuTypedWorkspace({
    algebraic_refresh: "refresh_algebraics",
    typed_workspace: {binding: 6, cells_per_lane: 0},
  }));
});

test("GPU lane status names the first faulted call's site and equation", () => {
  const layout = {
    algebraic_refresh: "refresh_algebraics",
    typed_workspace: {binding: 6, cells_per_lane: 40},
    lane_status: {
      cell: 37,
      argument_fault: 4294967295,
      fault_sites: ["Wing.mo:4:12"],
      rows: ["Wing.mo:9:3"],
    },
  };
  const status = gpuLaneStatus(layout);
  assert.equal(status.cell, 37);
  assert.equal(gpuLaneFaultMessage(status, [0, 0, 0]), null);
  const message = gpuLaneFaultMessage(status, [2, 1, 0]);
  assert.match(message, /faulted at Wing\.mo:4:12/);
  assert.match(message, /equation at Wing\.mo:9:3/);
  assert.match(message, /2 calls faulted/);
  assert.match(gpuLaneFaultMessage(status, [1, 0xffffffff, 0]), /not an Integer or Boolean/);
  assert.throws(() => gpuLaneStatus({...layout, lane_status: {...layout.lane_status, cell: 38}}));
});
