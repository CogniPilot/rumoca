// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

model G1FootGuards "Evaluate foot capsule endpoint-plane gaps along a captured G1 interval"
  import K = Rumoca.MultiBodyLie.FusedKinematics;
  import E = Rumoca.DifferentialEquations.EventSensitivity;
  import Rig = HingeRig;

  function ends
    input Real x[84];
    output Real points[28,2];
  protected
    Real links[30,13], r[3], link[13];
    constant Integer foot[14]={6,7,8,9,10,11,12,17,18,19,20,21,22,23}
      "Capsules on the two ankle-roll links, in fixture order";
    Integer shape;
  algorithm
    links := G1CarryTask.bodies(x);
    for i in 1:14 loop
      shape := foot[i];
      link := links[Rig.body[shape],:];
      for j in 1:2 loop
        r := K.rotate(link[4:7],if j == 1 then Rig.endpointA[shape,:] else Rig.endpointB[shape,:]);
        points[2*i-2+j,:] := {link[3]+r[3]-Rig.radius[shape],link[13]+link[8]*r[2]-link[9]*r[1]};
      end for;
    end for;
  end ends;

  function sampled
    input Real x[2], y[2], h;
    output Real result[3];
  algorithm
    result := {h,if (x[1] < 0) <> (y[1] < 0) then 1.0 else 0.0, y[2]};
  end sampled;

  function crossing
    input Real x[2], y[2], h;
    output Real result[4];
  protected
    Real elapsed, rate;
    Boolean regular;
    Integer surface;
  algorithm
    // The recorded pose after a contact can include the response. These
    // roots describe interpolation error and provide no incoming-mode trace.
    (elapsed,surface,rate,regular) := E.firstCrossing(h,[x[1],y[1]],[x[2],y[2]],1e-7,1e-7,1e-5);
    result := {elapsed,if surface == 0 then 0.0 else 1.0,rate,if regular then 1.0 else 0.0};
  end crossing;

  function screened
    input Real x[2], y[2], h;
    output Real result[5];
  protected
    Boolean clear;
  algorithm
    clear := E.clearInterval(h,x[1],y[1],x[2],y[2],1e-7,5.960464477539063e-8);
    if clear then
      result := {h,0,0,0,1};
    else
      result := cat(1,crossing(x,y,h),{0.0});
    end if;
  end screened;

  input Real raw[84]=zeros(84), startPoint[2]=zeros(2), endPoint[2]=zeros(2), h=0.005;
  output Real endpoints[28,2], estimate[4], discreteResult[3], screenedResult[5];
equation
  endpoints = ends(raw);
  discreteResult = sampled(startPoint,endPoint,h);
  screenedResult = screened(startPoint,endPoint,h);
  estimate = crossing(startPoint,endPoint,h);
end G1FootGuards;
