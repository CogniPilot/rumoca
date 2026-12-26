// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
model ResourceGrid "Pointwise maps with different working sets and reuse"
  function scale
    input Real x[:];
    output Real y[size(x,1)];
  algorithm
    y := {0.75*x[i] - 0.125 for i in 1:size(x,1)};
  end scale;

  function update
    input Real x[:];
    output Real y[size(x,1)];
  algorithm
    y := {x[i]*(1.0 - x[i]) + 0.25*x[size(x,1)+1-i] for i in 1:size(x,1)};
  end update;

  function project
    input Real x[:];
    output Real y[size(x,1)];
  algorithm
    y := {(x[i] + x[1])*(x[i] - x[size(x,1)]) +
          (x[size(x,1)+1-i]*x[i] + x[1]*0.25) for i in 1:size(x,1)};
  end project;

  function pair
    input Real x[:];
    output Real y[size(x,1)];
  algorithm
    y := update(scale(x));
  end pair;

  function coupled
    input Real x[:];
    output Real y[size(x,1)];
  algorithm
    y := project(update(x));
  end coupled;

  input Real x4[4] = zeros(4);
  output Real y4[4] = pair(x4);
  output Real z4[4] = coupled(x4);
  input Real x6[6] = zeros(6);
  output Real y6[6] = pair(x6);
  output Real z6[6] = coupled(x6);
  input Real x8[8] = zeros(8);
  output Real y8[8] = pair(x8);
  output Real z8[8] = coupled(x8);
  input Real x12[12] = zeros(12);
  output Real y12[12] = pair(x12);
  output Real z12[12] = coupled(x12);
  input Real x16[16] = zeros(16);
  output Real y16[16] = pair(x16);
  output Real z16[16] = coupled(x16);
  input Real x20[20] = zeros(20);
  output Real y20[20] = pair(x20);
  output Real z20[20] = coupled(x20);
  input Real x24[24] = zeros(24);
  output Real y24[24] = pair(x24);
  output Real z24[24] = coupled(x24);
  input Real x32[32] = zeros(32);
  output Real y32[32] = pair(x32);
  output Real z32[32] = coupled(x32);
  input Real x40[40] = zeros(40);
  output Real y40[40] = pair(x40);
  output Real z40[40] = coupled(x40);
  input Real x48[48] = zeros(48);
  output Real y48[48] = pair(x48);
  output Real z48[48] = coupled(x48);
  input Real x64[64] = zeros(64);
  output Real y64[64] = pair(x64);
  output Real z64[64] = coupled(x64);
  input Real x80[80] = zeros(80);
  output Real y80[80] = pair(x80);
  output Real z80[80] = coupled(x80);
  input Real x96[96] = zeros(96);
  output Real y96[96] = pair(x96);
  output Real z96[96] = coupled(x96);
end ResourceGrid;
