// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within ;
package BouncingBall "Forward sensitivities through impacts"
  // J. Andersson and J. Goppert, American Modelica Conference 2024,
  // Sections 3.3 and 4.1, Figure 1. https://doi.org/10.3384/ecp20799
  model Flight "Free fall and a restitution law"
    parameter Real h0(unit="m") = 5;
    parameter Real v0(unit="m/s") = 0;
    parameter Real g(unit="m/s2") = 9.81;
    parameter Real e(min=0, max=1) = 0.8;
    Real h(unit="m", start=h0, fixed=true);
    Real v(unit="m/s", start=v0, fixed=true);
    Integer impacts(start=0, fixed=true);
  equation
    der(h) = v;
    der(v) = -g;
    when h < 0 then
      reinit(h, 0);
      reinit(v, -e*pre(v));
      impacts = pre(impacts) + 1;
    end when;
  end Flight;

  function impactTimeSlope "Derivative of h(T(p), p) = 0 at a transverse impact"
    input Real heightSlope "Fixed-time sensitivity just before impact";
    input Real incomingSpeed "Signed vertical velocity before impact";
    output Real slope;
  algorithm
    slope := -heightSlope/incomingSpeed;
  end impactTimeSlope;

  model Sensitivities "Columns of d(h,v)/d(h0,v0) at fixed observation time"
    extends Flight;
    Real dh_dh0(start=1, fixed=true);
    Real dv_dh0(unit="1/s", start=0, fixed=true);
    Real dh_dv0(unit="s", start=0, fixed=true);
    Real dv_dv0(start=1, fixed=true);
    discrete Real dT_dh0(unit="s/m", start=0, fixed=true);
    discrete Real dT_dv0(unit="s2/m", start=0, fixed=true);
  equation
    der(dh_dh0) = dv_dh0;
    der(dv_dh0) = 0;
    der(dh_dv0) = dv_dv0;
    der(dv_dv0) = 0;
    when h < 0 then
      dT_dh0 = impactTimeSlope(pre(dh_dh0), pre(v));
      dT_dv0 = impactTimeSlope(pre(dh_dv0), pre(v));
      // Move each column to the impact, apply the reset, then move
      // back to the same observation time as the nominal trajectory.
      reinit(dh_dh0, e*pre(v)*dT_dh0);
      reinit(dv_dh0, -e*pre(dv_dh0) + (1 + e)*g*dT_dh0);
      reinit(dh_dv0, e*pre(v)*dT_dv0);
      reinit(dv_dv0, -e*pre(dv_dv0) + (1 + e)*g*dT_dv0);
    end when;
    annotation(experiment(StopTime=7, Interval=0.01, Tolerance=1e-9));
  end Sensitivities;

  model Comparison "Finite differences of two independently perturbed flights"
    extends Sensitivities;
    parameter Real deltaH(unit="m", min=1e-12) = 0.1;
    parameter Real deltaV(unit="m/s", min=1e-12) = 0.1;
    Flight higher(h0=h0 + deltaH, v0=v0, g=g, e=e);
    Flight faster(h0=h0, v0=v0 + deltaV, g=g, e=e);
    Real fd_h_h0 = (higher.h - h)/deltaH;
    Real fd_v_h0 = (higher.v - v)/deltaH;
    Real fd_h_v0 = (faster.h - h)/deltaV;
    Real fd_v_v0 = (faster.v - v)/deltaV;
    annotation(experiment(StopTime=7, Interval=0.01, Tolerance=1e-9));
  end Comparison;
end BouncingBall;
