within Rumoca.RigidBody.Flight;

// SPDX-License-Identifier: Apache-2.0
//
// Parameterized fixed-wing 6-DOF plant.
//
// Wheel model from CogniPilot's sportcub.py. See FixedWingAerodynamics
// for the shared aerodynamic model and attribution.
model FixedWingPlant "Parameterized fixed-wing dynamics on RigidBody6DOF"
  parameter Real vehicle_mass(unit = "kg") = 0.065;
  parameter Real gravity(unit = "m/s2") = 9.81;
  parameter Real Jx(unit = "kg.m2") = 8.0e-4;
  parameter Real Jy(unit = "kg.m2") = 1.2e-3;
  parameter Real Jz(unit = "kg.m2") = 1.8e-3;
  parameter Real Jxz(unit = "kg.m2") = 1.0e-4;

  parameter Real launchSite[3](each unit="m") = zeros(3) "Ground reference in ENU";
  extends RigidBody.RigidBody6DOF(
    mass = vehicle_mass,
    g = gravity,
    ixx = Jx,
    iyy = Jy,
    izz = Jz,
    ixz = Jxz,
    p_start = launchSite + {0.0, 0.0, 0.1},
    v_b_start = {0.0, 0.0, 0.0},
    qnorm_gain = 1.0
  );

  extends FixedWingAerodynamics;
  parameter Real disable_gf = 0.0;
  parameter Real ground_wn(unit = "rad/s") = 350.0;
  parameter Real ground_zeta = 0.6;
  parameter Real ground_c_xy(unit = "N.s/m") = 0.05;
  parameter Real ground_mu = 0.15;
  parameter Real ground_max_force_per_wheel(unit = "N") = 20.0;
  parameter Real tailwheel_steer_gain = 0.03;

  parameter Real wheel_x[3] = {0.1, 0.1, -0.4};
  parameter Real wheel_y[3] = {0.1, -0.1, 0.0};
  parameter Real wheel_z[3] = {-0.1, -0.1, 0.0};

  input Real floorElevation(unit="m")=0;
  output Real position[3](start = p_start) "World position ENU [m]";
  output Real velocity[3](start = v_b_start) "World velocity ENU [m/s]";
  output Real quat[4](start = q_start) "Quaternion w,x,y,z";
  output Real gyro[3](start = {0, 0, 0}) "Body angular rate FLU [rad/s]";
  output Real up_body[3](start = {0, 0, 1}) "World up expressed in body FLU";

protected
  Real F_ground[3], M_ground[3];
  Real ground_k, ground_c_vert;
  Real wh_x_w[3], wh_y_w[3], wh_z_w[3];
  Real wh_vbx[3], wh_vby[3], wh_vbz[3];
  Real wh_vwx[3], wh_vwy[3], wh_vwz[3];
  Real wh_penetration[3], wh_normal_unclamped[3], wh_normal[3];
  Real wh_lateral_x[3], wh_lateral_y[3], wh_lateral_mag[3], wh_lateral_scale[3];
  Real wh_Fw[3, 3], wh_Fb[3, 3], wh_Mb[3, 3];
  Real tailwheel_rud_rad, tailwheel_speed_sq, tailwheel_moment_z;

equation
  airVelocity = v_b - transpose(R)*windENU;
  rates = omega;
  ground_k = vehicle_mass * ground_wn * ground_wn;
  ground_c_vert = 2.0 * ground_zeta * vehicle_mass * ground_wn;
  tailwheel_rud_rad = max_defl_rud * MathUtilities.clip(rud, -1.0, 1.0);

  for i in 1:3 loop
    wh_x_w[i] = R[1, 1] * wheel_x[i] + R[1, 2] * wheel_y[i] + R[1, 3] * wheel_z[i];
    wh_y_w[i] = R[2, 1] * wheel_x[i] + R[2, 2] * wheel_y[i] + R[2, 3] * wheel_z[i];
    wh_z_w[i] = R[3, 1] * wheel_x[i] + R[3, 2] * wheel_y[i] + R[3, 3] * wheel_z[i];

    wh_vbx[i] = v_b[1] + omega[2] * wheel_z[i] - omega[3] * wheel_y[i];
    wh_vby[i] = v_b[2] + omega[3] * wheel_x[i] - omega[1] * wheel_z[i];
    wh_vbz[i] = v_b[3] + omega[1] * wheel_y[i] - omega[2] * wheel_x[i];

    wh_vwx[i] = R[1, 1] * wh_vbx[i] + R[1, 2] * wh_vby[i] + R[1, 3] * wh_vbz[i];
    wh_vwy[i] = R[2, 1] * wh_vbx[i] + R[2, 2] * wh_vby[i] + R[2, 3] * wh_vbz[i];
    wh_vwz[i] = R[3, 1] * wh_vbx[i] + R[3, 2] * wh_vby[i] + R[3, 3] * wh_vbz[i];

    wh_penetration[i] = floorElevation-(p[3] + wh_z_w[i]);
    wh_normal_unclamped[i] =
      wh_penetration[i] * ground_k - wh_vwz[i] * ground_c_vert;
    wh_normal[i] =
      MathUtilities.clip(wh_normal_unclamped[i], 0.0, ground_max_force_per_wheel);

    wh_lateral_x[i] = -wh_vwx[i] * ground_c_xy;
    wh_lateral_y[i] = -wh_vwy[i] * ground_c_xy;
    wh_lateral_mag[i] =
      sqrt(wh_lateral_x[i] * wh_lateral_x[i]
           + wh_lateral_y[i] * wh_lateral_y[i]) + 1e-9;
    wh_lateral_scale[i] =
      min(1.0, ground_mu * wh_normal[i] / wh_lateral_mag[i]);

    wh_Fw[1, i] =
      if p[3] + wh_z_w[i] < floorElevation then wh_lateral_scale[i] * wh_lateral_x[i] else 0.0;
    wh_Fw[2, i] =
      if p[3] + wh_z_w[i] < floorElevation then wh_lateral_scale[i] * wh_lateral_y[i] else 0.0;
    wh_Fw[3, i] = if p[3] + wh_z_w[i] < floorElevation then wh_normal[i] else 0.0;

    wh_Fb[1, i] = R[1, 1] * wh_Fw[1, i] + R[2, 1] * wh_Fw[2, i] + R[3, 1] * wh_Fw[3, i];
    wh_Fb[2, i] = R[1, 2] * wh_Fw[1, i] + R[2, 2] * wh_Fw[2, i] + R[3, 2] * wh_Fw[3, i];
    wh_Fb[3, i] = R[1, 3] * wh_Fw[1, i] + R[2, 3] * wh_Fw[2, i] + R[3, 3] * wh_Fw[3, i];

    wh_Mb[1, i] = wheel_y[i] * wh_Fb[3, i] - wheel_z[i] * wh_Fb[2, i];
    wh_Mb[2, i] = wheel_z[i] * wh_Fb[1, i] - wheel_x[i] * wh_Fb[3, i];
    wh_Mb[3, i] = wheel_x[i] * wh_Fb[2, i] - wheel_y[i] * wh_Fb[1, i];
  end for;

  tailwheel_speed_sq = wh_vwx[3] * wh_vwx[3];
  tailwheel_moment_z =
    if p[3] + wh_z_w[3] < floorElevation then
      tailwheel_steer_gain * tailwheel_rud_rad * (sqrt(tailwheel_speed_sq + 1.0) - 1.0)
    else
      0.0;

  F_ground = {wh_Fb[1, 1] + wh_Fb[1, 2] + wh_Fb[1, 3],
              wh_Fb[2, 1] + wh_Fb[2, 2] + wh_Fb[2, 3],
              wh_Fb[3, 1] + wh_Fb[3, 2] + wh_Fb[3, 3]};
  M_ground = {wh_Mb[1, 1] + wh_Mb[1, 2] + wh_Mb[1, 3],
              wh_Mb[2, 1] + wh_Mb[2, 2] + wh_Mb[2, 3],
              wh_Mb[3, 1] + wh_Mb[3, 2] + wh_Mb[3, 3] + tailwheel_moment_z};

  F_b = (1.0 - disable_aero) * F_aero
        + (1.0 - disable_gf) * F_ground
        + F_thrust;
  M_b = (1.0 - disable_aero) * M_aero
        + (1.0 - disable_gf) * M_ground;

  gyro = omega;
  up_body = R[3, :];
  position = p;
  velocity = v_w;
  quat = q;
end FixedWingPlant;
