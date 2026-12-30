within Rumoca.RigidBody.Flight;

// Parameterized 6-DOF quadrotor plant model.
//
// Inputs:  4 motor angular velocities [rad/s]
// States:  rigid body pose/velocity plus motor speeds
//
// Internal frame uses local world Z Up and body axes Forward-Left-Up.
//
// Motor layout (ArduPilot Quad-X output order):
//   1: front-right  CCW   2: rear-left   CCW
//   3: front-left   CW    4: rear-right  CW

model QuadrotorPlant
  final parameter Quadrotor.Response defaults = Quadrotor.Response();
  parameter Real vehicle_mass = 2.0 "Total vehicle mass [kg]";
  parameter Real gravity = 9.80665 "Gravitational acceleration [m/s2]";
  parameter Real vehicle_ixx = 0.02166666666666667 "Body inertia xx [kg*m^2]";
  parameter Real vehicle_iyy = 0.02166666666666667 "Body inertia yy [kg*m^2]";
  parameter Real vehicle_izz = 0.04000000000000001 "Body inertia zz [kg*m^2]";

  parameter Real initialXY[2](each unit="m") = zeros(2) "Initial east and north coordinates";
  extends RigidBody.RigidBody6DOF(
    mass = vehicle_mass,
    g = gravity,
    ixx = vehicle_ixx,
    iyy = vehicle_iyy,
    izz = vehicle_izz,
    p_start = {initialXY[1], initialXY[2], ground_z - leg_z + initial_ground_clearance},
    qnorm_gain = 1.0
  );

  // Aerodynamic and actuator parameters
  parameter Real Ct = 8.54858e-6 "Thrust coefficient [N/(rad/s)^2]";
  parameter Real Cm = 0.016 "Rotor torque/thrust ratio [m]";
  parameter Real arm_length = 0.25 "Arm length [m]";
  parameter Real d = arm_length / sqrt(2.0) "Effective moment arm [m]";
  parameter Real Cl_p = defaults.damping[1] "Rolling moment coefficient per roll rate";
  parameter Real Cm_q = defaults.damping[2] "Pitching moment coefficient per pitch rate";
  parameter Real Cn_r = defaults.damping[3] "Yawing moment coefficient per yaw rate";
  parameter Real S = defaults.referenceArea "Reference area [m^2]";
  output Real drag_b[3] "Body drag force [N]";
  Real exposedFraction=1;
  Real contactMomentWorld[3]=zeros(3);
  Real fluidForceWorld[3]=zeros(3);
  Real windWorld[3] = zeros(3) "Ambient wind velocity ENU [m/s]";
  parameter Real CdA[3] = defaults.dragArea "Body-axis drag area [m^2]";
  parameter Real linear_drag[3] = defaults.linearDrag "Low-speed body-axis drag [N/(m/s)]";
  parameter Real rho = defaults.airDensity "Air density [kg/m^3]";
  parameter Real mag_world_enu[3] = {0.0, 0.21, -0.45}
    "Magnetic field in world ENU axes [Gauss]";

  parameter Boolean standalonePlane=true "Flat test fixture for a plant outside a world";
  Real contactWrenchBody[6]=zeros(6) "Body torque and force supplied by the world contact system";
  output Real freeAcceleration[6] "Body rates before contact, angular followed by translational";
  // Ground contact (spring-damper)
  parameter Real ground_k = defaults.stiffness "Ground stiffness per contact point [N/m]";
  parameter Real ground_c = defaults.normalDamping "Ground normal damping per contact point [N*s/m]";
  parameter Real ground_tangent_c = defaults.tangentDamping "Ground tangential damping per contact point [N*s/m]";
  input Real contactElevation(unit="m")=ground_z;
  parameter Real ground_z = 0.0 "World Z coordinate of the ground collision plane [m]";
  parameter Real initial_ground_clearance = 0.02 "Initial landing-leg clearance above the ground plane [m]";
  parameter Real leg_x = 0.17 "Landing contact X offset from CG [m]";
  parameter Real leg_y = 0.17 "Landing contact Y offset from CG [m]";
  parameter Real leg_z = -0.10 "Landing contact Z offset from CG [m]";

  // Motor first-order response
  parameter Real tau_up = defaults.spinUp "Motor spin-up time constant [s]";
  parameter Real tau_down = defaults.spinDown "Motor spin-down time constant [s]";
  parameter Real motor_tau_eps = defaults.transition "Smooth transition width for asymmetric motor lag [rad/s]";
  parameter Real motor_moment_map[3, 4] = [
    -d,   d,   d,  -d;
    -d,   d,  -d,   d;
   -Cm, -Cm,  Cm,  Cm
  ] "Motor thrust to body moment map";
  parameter Real rate_damping[3] = {
    4 * S * arm_length * Cl_p,
    4 * S * arm_length * Cm_q,
    4 * S * arm_length * Cn_r
  } "Body rate damping coefficients";

  model Motor
    parameter Real Ct = 8.54858e-6 "Thrust coefficient [N/(rad/s)^2]";
    parameter Real tau_up = 0.0125 "Motor spin-up time constant [s]";
    parameter Real tau_down = 0.025 "Motor spin-down time constant [s]";
    parameter Real tau_inv_mid = 0.5 * (1.0 / tau_up + 1.0 / tau_down) "Mean inverse motor lag [1/s]";
    parameter Real tau_inv_delta = 0.5 * (1.0 / tau_up - 1.0 / tau_down) "Signed inverse motor lag half-range [1/s]";
    parameter Real tau_eps = 1.0 "Smooth transition width for asymmetric lag [rad/s]";

    input Real omega_cmd(start = 0) "Commanded speed [rad/s]";
    output Real omega(start = 0, fixed = true) "Actual speed [rad/s]";
    output Real thrust "Motor thrust [N]";

  protected
    Real omega_error "Motor speed tracking error [rad/s]";

  equation
    omega_error = omega_cmd - omega;
    der(omega) = Quadrotor.motorRate(omega_error, tau_inv_mid, tau_inv_delta, tau_eps);
    thrust = Ct * omega * omega;
  end Motor;

  input Real omega_cmd[4](start = {0, 0, 0, 0}) "Motor commands [rad/s]";

  output Real position[3](start = p_start) "World position [m]";
  output Real velocity[3](start = v_b_start) "World velocity [m/s]";
  output Real quat[4](start = q_start) "Quaternion w,x,y,z";
  output Real omega_m[4](start = {0, 0, 0, 0}) "Motor actual speeds [rad/s]";
  output Real accel[3](start = {0, 0, 0})
    "Body FLU accelerometer [m/s^2] (specific force)";
  output Real gyro[3](start = {0, 0, 0}) "Body FLU gyroscope [rad/s]";
  output Real mag[3](start = {0, 0.21, -0.45})
    "Body FLU magnetometer [Gauss]";

protected
  Motor motor[4](each Ct = Ct, each tau_up = tau_up, each tau_down = tau_down, each tau_eps = motor_tau_eps);
  Real F_m[4] "Motor thrusts [N]";
  Real T "Total motor thrust [N]";
  Real M_rotor[3] "Rotor moment in body FLU [N*m]";
  Real M_rate[3] "Rate damping moment in body FLU [N*m]";
  Real V "Airspeed magnitude [m/s]";
  Real airVelocity_b[3] "Vehicle velocity relative to air in FLU [m/s]";
  Real leg_h_w[4] "Landing contact world Z positions [m]";
  parameter Real leg_r_b[3, 4] = transpose(Quadrotor.legOffsets(leg_x, leg_y, leg_z))
    "Landing contact offsets in body FLU [m]";
  Real leg_v_b[3, 4] "Landing contact velocities in body [m/s]";
  Real leg_f_w[3, 4] "Landing contact forces in world [N]";
  Real leg_f_b[3, 4] "Landing contact forces in body [N]";
  Real leg_m_b[3, 4] "Landing contact moments in body [N*m]";
  Real F_ground_b[3] "Total ground force in body FLU [N]";
  Real M_ground_b[3] "Total ground moment in body FLU [N*m]";

equation
  motor.omega_cmd = omega_cmd;
  omega_m = motor.omega;
  F_m = motor.thrust;
  T = F_m[1] + F_m[2] + F_m[3] + F_m[4];

  airVelocity_b = v_b - transpose(R)*windWorld;
  V = sqrt(airVelocity_b*airVelocity_b + 1e-12);
  drag_b = Rumoca.RigidBody.Aerodynamics.drag(-airVelocity_b,CdA,rho,linear_drag);

  M_rotor = motor_moment_map * F_m;
  M_rate = rate_damping .* omega;

  for i in 1:4 loop
    leg_v_b[:, i] = v_b + cross(omega, leg_r_b[:, i]);
    leg_h_w[i] = p[3] + R[3, :] * leg_r_b[:, i];
    leg_f_w[:, i] = if standalonePlane then noEvent(Quadrotor.footForce(
      contactElevation - leg_h_w[i], R * leg_v_b[:, i],
      ground_k, ground_c, ground_tangent_c)) else zeros(3);
    leg_m_b[:, i] = cross(leg_r_b[:, i], leg_f_b[:, i]);
  end for;

  leg_f_b = transpose(R) * leg_f_w;

  F_ground_b = leg_f_b * {1, 1, 1, 1};
  M_ground_b = leg_m_b * {1, 1, 1, 1};

  freeAcceleration[1:3]=((M_rotor+M_rate)-cross(omega,{vehicle_ixx,vehicle_iyy,vehicle_izz}.*omega))
    ./{vehicle_ixx,vehicle_iyy,vehicle_izz};
  freeAcceleration[4:6]=(exposedFraction*drag_b+{0,0,T}+transpose(R)*fluidForceWorld)/vehicle_mass
    -gravity*R[3,:]-cross(omega,v_b);
  M_b = M_rotor + M_rate + M_ground_b + transpose(R)*contactMomentWorld + contactWrenchBody[1:3];
  F_b = F_ground_b + exposedFraction*drag_b + transpose(R)*fluidForceWorld + {0, 0, T} + contactWrenchBody[4:6];

  accel = a_b;
  gyro = omega;
  mag = transpose(R) * mag_world_enu;

  position = p;
  velocity = v_w;
  quat = q;

end QuadrotorPlant;
