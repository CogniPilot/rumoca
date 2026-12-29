// SPDX-License-Identifier: BSD-3-Clause AND Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Unitree G1 and NablaPO 7519cca nominal box scene. See first_order/hoi/README.md.
partial package CarryPayload "Free cuboid shared by the carry tasks"
  constant Real half[3] = {0.16887,0.16228,0.18169};
  constant Real payload = 2;
  constant Real center[3] = {0.00055,-0.00205,0.0086};
  constant Real orientation[4] = {0.0904900008279835,0.517660004736589,
    0.8505200077822581,-0.021340000195261003};
  // The scene computes mass*(half[j]^2 + half[k]^2)/3 in binary64 before
  // uploading each principal moment. Round the completed data once on device.
  constant Real principal[3] = {0.03956403633333333,0.04101888866666666,0.03656791686666667};
  // R(orientation)*diagonal(principal)*transpose(R(orientation)), in body axes.
  constant Real centralInertia[3,3] = [
    0.040649953733820104, 0.0006472742645136578, 0.00046199882610630915;
    0.0006472742645136578, 0.0398254838006823, -0.0003440546291306537;
    0.00046199882610630915, -0.0003440546291306537, 0.03667540433216423];
end CarryPayload;
