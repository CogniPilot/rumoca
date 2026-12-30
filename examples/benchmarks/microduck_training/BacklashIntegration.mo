// SPDX-License-Identifier: Apache-2.0
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
// Adapted from MuJoCo Warp 3.8.1, _src/{derivative,forward,math}.py.
// Mjlab-Velocity2-Rough-Backlash-MicroDuck in Pollen Robotics microduck_rl
// 2f1f76bc6abb4df32ebf46510215b3d2c497c2b9, with BAM feeding fixed-gain motors.
within;
model BacklashIntegration "Velocity2 sparse implicit-fast update after the constraint solve"
  import Integration = Rumoca.Benchmarks.MuJoCo.Warp.Integration;

  function nextRate
    input Real rate, acceleration[1], stepSize;
    output Real value;
  protected
    Real updated[1];
  algorithm
    updated := Integration.advanceVelocity({rate},acceleration,stepSize);
    value := updated[1];
  end nextRate;

  function freePose "One scalar-first free joint, integrated with updated velocity"
    input Real q[7], v[6], stepSize;
    output Real next[7];
  algorithm
    next := Integration.advancePosition(q,v,{0},{1},{1},stepSize);
  end freePose;

  function hinge "Warp rounds the scalar joint displacement before addition"
    input Real position, rateAndStep[2];
    output Real next;
  algorithm
    next := position + Integration.scaleByStepSize(rateAndStep[2],rateAndStep[1]);
  end hinge;

  function nextTime
    input Real timeBefore, stepSize;
    output Real timeAfter;
  algorithm
    timeAfter := timeBefore + stepSize;
  end nextTime;

  input Real mass = 1, damping = 0, stepSize = 0.005;
  input Real rate = 0, implicitAcceleration = 0, position = 0, timeBefore = 0;
  input Real base[7] = {0,0,0,1,0,0,0}, updatedTwist[6] = zeros(6);
  output Real diagonal = PollenImplicitDerivative.roundedDiagonal({mass,damping},stepSize);
  output Real updatedRate = nextRate(rate,{implicitAcceleration},stepSize);
  output Real updatedBase[7] = freePose(base,updatedTwist,stepSize);
  output Real updatedPosition = hinge(position,{updatedRate,stepSize});
  output Real timeAfter = nextTime(timeBefore,stepSize);
end BacklashIntegration;
