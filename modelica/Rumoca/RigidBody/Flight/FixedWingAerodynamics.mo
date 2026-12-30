within Rumoca.RigidBody.Flight;

// SPDX-License-Identifier: Apache-2.0
//
// Fixed-wing air loads and controls.
//
// Dynamics source:
// https://github.com/CogniPilot/cubs2/blob/main/cubs2_dynamics/cubs2_dynamics/sportcub.py
// Upstream license: Apache-2.0, Copyright CogniPilot Foundation -- the same
// license this file is under, so no additional condition attaches.
//
partial model FixedWingAerodynamics "Fixed-wing loads in forward-left-up body axes"
  parameter Real rho(unit = "kg/m3") = 1.225;
  parameter Real S(unit = "m2") = 0.055;
  parameter Real span(unit = "m") = 0.617;
  parameter Real cbar(unit = "m") = 0.09;
  parameter Real wing_incidence(unit = "rad") = 0.10471975511965977;
  parameter Real thr_max(unit = "N") = 0.30;

  parameter Real CL0 = 0.5;
  parameter Real CLa = 4.7;
  parameter Real CD0 = 0.06;
  parameter Real k_ind = 0.09;
  parameter Real CD0_fp = 0.30;
  parameter Real CY_fp = 0.50;
  parameter Real Cm0 = 0.0;
  parameter Real Cma = -0.8;
  parameter Real Cmq = -12.0;
  parameter Real Cmde = 0.3;

  parameter Real CYb = -0.50;
  parameter Real CYda = 0.004;
  parameter Real CYdr = -0.015;
  parameter Real CYp = -0.15;
  parameter Real CYr = 0.20;
  parameter Real Clb = -0.25;
  parameter Real Clp = -0.50;
  parameter Real Clr = 0.15;
  parameter Real Clda = 0.05;
  parameter Real Cldr = 0.006;
  parameter Real Cnb = 0.06;
  parameter Real Cnp = 0.010;
  parameter Real Cnr = -0.15;
  parameter Real Cndr = 0.015;
  parameter Real Cnda = 0.006;

  parameter Real alpha_stall(unit = "rad") = 0.3490658503988659;
  parameter Real blend_width(unit = "rad") = 0.08726646259971647;
  parameter Real max_defl_ail(unit = "rad") = 0.5235987755982988;
  parameter Real max_defl_elev(unit = "rad") = 0.41887902047863906;
  parameter Real max_defl_rud(unit = "rad") = 0.3490658503988659;

  parameter Real disable_aero = 0.0;
  parameter Real eps = 1e-6;

  input Real windENU[3](each unit="m/s")=zeros(3) "Ambient wind in world axes";
  input Real ail "Aileron command [-1, 1]";
  input Real elev "Elevator command [-1, 1]";
  input Real rud "Rudder command [-1, 1]";
  input Real thr "Throttle command [0, 1]";

  output Real airspeed(start = 0) "True airspeed [m/s]";
  output Real alpha_deg(start = 0) "Angle of attack [deg]";
  output Real beta_rad(start = 0) "Sideslip [rad]";
  output Real ail_rad(start = 0) "Aileron deflection [rad]";
  output Real elev_rad(start = 0) "Elevator deflection [rad]";
  output Real rud_rad(start = 0) "Rudder deflection [rad]";
  output Real thr_out(start = 0) "Throttle fraction [0, 1]";

protected
  Real U, V_frd, W_frd;
  Real Vt, Vxz, alpha_body, alpha, beta, qbar, sigma;
  Real P_frd, Q_frd, R_frd;
  Real wx1, wx2, wx3, wy1, wy2, wy3, wz1, wz2, wz3;
  Real chordwise "Fraction of dynamic pressure in the wing section plane";
  Real CL_lin, CL_fp, CL, CD_lin, CD_fp, CD, CY_lin, CY_flat, CY;
  Real Cl_aero, Cm_aero, Cn_aero;
  Real FA_frd[3], MA_frd[3];
  Real F_aero[3], F_thrust[3], M_aero[3];
  Real airVelocity[3] "Body velocity relative to the air, FLU";
  Real rates[3] "Body angular rates, FLU";

equation
  U = airVelocity[1];
  V_frd = -airVelocity[2];
  W_frd = -airVelocity[3];
  Vt = sqrt(U * U + V_frd * V_frd + W_frd * W_frd) + eps;
  Vxz = sqrt(U * U + W_frd * W_frd) + eps;
  alpha_body = noEvent(if U*U + W_frd*W_frd > 0 then atan2(W_frd, U) else 0);
  alpha = alpha_body + wing_incidence;
  beta = atan2(V_frd, Vxz);
  qbar = 0.5 * rho * Vt * Vt;

  P_frd = rates[1];
  Q_frd = -rates[2];
  R_frd = -rates[3];

  wx1 = U / Vt;
  wx2 = V_frd / Vt;
  wx3 = W_frd / Vt;
  // Keep lift in the body x-z plane as airflow crosses the wing.
  // Only the in-plane flow contributes section lift and pitching moment.
  chordwise = (U * U + W_frd * W_frd) / (Vt * Vt);
  wz1 = -W_frd / Vxz;
  wz2 = 0;
  wz3 = U / Vxz;
  wy1 = wz2 * wx3 - wz3 * wx2;
  wy2 = wz3 * wx1 - wz1 * wx3;
  wy3 = wz1 * wx2 - wz2 * wx1;

  ail_rad = MathUtilities.clip(max_defl_ail * ail, -max_defl_ail, max_defl_ail);
  elev_rad = MathUtilities.clip(max_defl_elev * elev, -max_defl_elev, max_defl_elev);
  rud_rad = MathUtilities.clip(-max_defl_rud * rud, -max_defl_rud, max_defl_rud);
  thr_out = MathUtilities.clip(thr, 0.0, 1.0);

  // With a tailwind at rest, atan2 crosses from -pi to pi. Blend
  // both sides of stall into periodic flat-plate coefficients.
  sigma = (1.0 + tanh((abs(alpha) - alpha_stall) / blend_width)) / 2.0;
  CL_lin = CL0 + CLa * alpha;
  CL_fp = 2.0 * sin(alpha) * cos(alpha);
  CL = chordwise * ((1.0 - sigma) * CL_lin + sigma * CL_fp);
  CD_lin = CD0 + k_ind * CL_lin * CL_lin;
  CD_fp = CD0_fp + 2.0 * sin(alpha) * sin(alpha);
  CD = chordwise * ((1.0 - sigma) * CD_lin + sigma * CD_fp) + (1.0 - chordwise) * CD0_fp;
  CY_lin = CYb * beta
           + CYda * ail_rad
           + CYdr * rud_rad
           + CYp * (span / (2.0 * Vt)) * P_frd
           + CYr * (span / (2.0 * Vt)) * R_frd;
  CY_flat = CY_fp * sin(beta) * cos(alpha);
  CY = chordwise * ((1.0 - sigma) * CY_lin + sigma * CY_flat);
  Cl_aero = Clda * ail_rad
            + Cldr * rud_rad
            + Clb * chordwise * (1.0 - sigma) * beta
            + Clp * (span / (2.0 * Vt)) * P_frd
            + Clr * (span / (2.0 * Vt)) * R_frd;
  Cm_aero = chordwise * (Cm0 + Cma * ((1.0 - sigma) * alpha + 0.5 * sigma * CL_fp) + Cmde * elev_rad)
            + Cmq * (cbar / (2.0 * Vt)) * Q_frd;
  Cn_aero = Cnb * chordwise * (1.0 - sigma) * beta
            + Cndr * rud_rad
            + Cnda * ail_rad
            + Cnp * (span / (2.0 * Vt)) * P_frd
            + Cnr * (span / (2.0 * Vt)) * R_frd;

  FA_frd[1] = qbar * S * (wx1 * (-CD) + wy1 * CY + wz1 * (-CL));
  FA_frd[2] = qbar * S * (wx2 * (-CD) + wy2 * CY + wz2 * (-CL));
  FA_frd[3] = qbar * S * (wx3 * (-CD) + wy3 * CY + wz3 * (-CL));
  MA_frd[1] = qbar * S * span * Cl_aero;
  MA_frd[2] = qbar * S * cbar * Cm_aero;
  MA_frd[3] = qbar * S * span * Cn_aero;

  F_aero = {FA_frd[1], -FA_frd[2], -FA_frd[3]};
  M_aero = {MA_frd[1], -MA_frd[2], -MA_frd[3]};
  F_thrust = {thr_max * thr_out, 0.0, 0.0};

  airspeed = Vt;
  alpha_deg = alpha * 57.29577951308232;
  beta_rad = beta;
end FixedWingAerodynamics;
