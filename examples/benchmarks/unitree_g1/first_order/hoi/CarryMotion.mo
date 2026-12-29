// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 The NablaPO Authors
// Copyright 2026 CogniPilot Foundation.
// Adapted to Modelica from sailab-ai/NablaPO 7519cca, tasks/hoi/motion.py.
// Resampling uses the same scalar-first rotations as the free-body solver.
model CarryMotion "Motion reference for the two free joints and 29 hinges"
  input Real left[43]=zeros(43), right[43]=zeros(43), preceding[43]=zeros(43), earlier[43]=zeros(43);
  input Real timing[3]={0,1,1};
  output Real pose[43], rate[41];

  function orientation "Use a consistent hemisphere before interpolating a quaternion"
    input Real a[4], b[4], previous[4], elapsed, period;
    output Real unit[4];
  protected
    Real near[4], value[4];
  algorithm
    near := if a*b < 0 then -b else b;
    value := a+(near-a)/period*elapsed;
    unit := Rumoca.LieGroups.SO3.Quat.normalize(if value*previous < 0 then -value else value);
  end orientation;

  function spin "Angular velocity resolved in the body frame"
    import Q = Rumoca.LieGroups.SO3.Quat;
    input Real a[4], b[4], duration;
    output Real omega[3];
  algorithm
    omega := Q.log_map(Q.product(Q.inverse(a),b))/duration;
  end spin;

  function frame "Interpolate the new pose and difference it against the earlier sample"
    input Real a[43], b[43] "OmniRetarget frames with quaternion first";
    input Real previous[43] "Previous resampled pose for sign continuity";
    input Real first[43] "Other end of the velocity stencil in solver coordinates";
    input Real timeSpans[3] "Elapsed time in the source interval, its length and stencil duration";
    output Real q[43], v[41];
  protected
    Real raw[43], elapsed, period, duration;
  algorithm
    elapsed := timeSpans[1];
    period := timeSpans[2];
    duration := timeSpans[3];
    raw := a+(b-a)/period*elapsed;
    q[1:3] := raw[5:7];
    q[4:7] := orientation(a[1:4],b[1:4],previous[4:7],elapsed,period);
    q[8:36] := raw[8:36];
    q[37:39] := raw[41:43];
    q[40:43] := orientation(a[37:40],b[37:40],previous[40:43],elapsed,period);
    v[1:3] := (q[1:3]-first[1:3])/duration;
    v[4:6] := spin(first[4:7],q[4:7],duration);
    v[7:35] := (q[8:36]-first[8:36])/duration;
    v[36:38] := (q[37:39]-first[37:39])/duration;
    v[39:41] := spin(first[40:43],q[40:43],duration);
  end frame;
equation
  (pose,rate) = frame(left,right,preceding,earlier,timing);
end CarryMotion;
