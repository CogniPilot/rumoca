within Rumoca.Control.Multirotor;

// SPDX-License-Identifier: Apache-2.0

package Manual "Stick-driven trajectory on SE_2(3)"
  record Settings "Physical limits and shaping of the pilot's reference"
    Real samplePeriod(unit = "s")
      "Release interval of the manual guidance task";
    Real stickDeadband(min = 0.0, max = 0.99)
      "Normalized dead band on every stick; PX4 MAN_DEADZONE";
    Real stickExpo(min = 0.0, max = 1.0)
      "Cubic fraction of the stick curve; the fixed expo in PX4 Sticks.hpp";
    Real horizontalSpeed_m_s(unit = "m/s", min = 0.0)
      "Reference speed at full horizontal stick; PX4 MPC_VEL_MANUAL";
    Real climbSpeed_m_s(unit = "m/s", min = 0.0)
      "Reference climb rate at full up throttle; PX4 MPC_Z_VEL_MAX_UP";
    Real descentSpeed_m_s(unit = "m/s", min = 0.0)
      "Reference sink rate at full down throttle; PX4 MPC_Z_VEL_MAX_DN";
    Real horizontalAcceleration_m_s2(unit = "m/s2", min = 0.0)
      "Horizontal acceleration bound of the reference; PX4 MPC_ACC_HOR";
    Real verticalAcceleration_m_s2(unit = "m/s2", min = 0.0)
      "Vertical acceleration bound of the reference; PX4 MPC_ACC_UP_MAX";
    Real jerk_m_s3(unit = "m/s3", min = 0.0)
      "Jerk bound of the reference; PX4 MPC_JERK_MAX";
    Real headingRate_rad_s(unit = "rad/s", min = 0.0)
      "Heading rate at full yaw stick; PX4 MPC_MAN_Y_MAX";
    Real headingRateTimeConstant_s(unit = "s", min = 0.0)
      "First-order lag on the heading rate; PX4 MPC_MAN_Y_TAU";
    Real horizontalLeash_m(unit = "m", min = 0.0)
      "Bound on the horizontal position block of the pose error log";
    Real verticalLeash_m(unit = "m", min = 0.0)
      "Bound on the vertical position block of the pose error log";
    Real horizontalSpeedLeash_m_s(unit = "m/s", min = 0.0)
      "Bound on the horizontal velocity block; ArduPilot loiter velocity
       correction limit";
    Real verticalSpeedLeash_m_s(unit = "m/s", min = 0.0)
      "Bound on the vertical velocity block of the pose error log";
    Real headingLeash_rad(unit = "rad", min = 0.0)
      "Bound on the rotation block of the pose error log, 30 degrees";
  end Settings;

  function targetVelocity "Shape a square stick gate into a circular velocity envelope"
    input Settings limits;
    input Real stick[3];
    input Real throttle;
    output Real targetBodyVelocity[3];
    output Real shapedYaw;
  protected
    Real shapedRoll, shapedPitch, shapedThrottle, verticalSpeedScale;
    Real stickDisc[2];
  algorithm
    shapedRoll := Rumoca.MathUtilities.expo(
      Rumoca.MathUtilities.deadzone(stick[1], limits.stickDeadband), limits.stickExpo);
    shapedPitch := Rumoca.MathUtilities.expo(
      Rumoca.MathUtilities.deadzone(stick[2], limits.stickDeadband), limits.stickExpo);
    shapedYaw := Rumoca.MathUtilities.expo(
      Rumoca.MathUtilities.deadzone(stick[3], limits.stickDeadband), limits.stickExpo);
    shapedThrottle := Rumoca.MathUtilities.expo(
      Rumoca.MathUtilities.deadzone(
        2.0 * Rumoca.MathUtilities.clip(throttle, 0.0, 1.0) - 1.0,
        limits.stickDeadband),
      limits.stickExpo);
    stickDisc := Rumoca.MathUtilities.limitNorm({shapedPitch, -shapedRoll}, 1.0);
    verticalSpeedScale := if shapedThrottle >= 0.0 then limits.climbSpeed_m_s
      else limits.descentSpeed_m_s;

    targetBodyVelocity := {
      limits.horizontalSpeed_m_s * stickDisc[1],
      limits.horizontalSpeed_m_s * stickDisc[2],
      shapedThrottle * verticalSpeedScale};
  end targetVelocity;

  function rateStep "Limit acceleration and jerk in the heading frame"
    input Settings limits;
    input Real targetBodyVelocity[3];
    input Real baseBodyVelocity[3];
    input Real baseAcceleration[3];
    output Real commandAcceleration[3];
  protected
    Real velocityError[3], horizontalRateTarget[2], verticalRateTarget;
    Real horizontalRateStep[2], verticalRateStep;
  algorithm
    velocityError := targetBodyVelocity - baseBodyVelocity;
    horizontalRateTarget := Rumoca.MathUtilities.limitNorm(
      velocityError[1:2] / limits.samplePeriod,
      min(limits.horizontalAcceleration_m_s2,
        Rumoca.MathUtilities.squareRootRamp(
          Rumoca.MathUtilities.norm(velocityError[1:2]),
          1.0 / limits.samplePeriod,
          limits.jerk_m_s3)));
    verticalRateTarget := Rumoca.MathUtilities.clip(
      Rumoca.MathUtilities.squareRootRamp(
        velocityError[3], 1.0 / limits.samplePeriod, limits.jerk_m_s3),
      -limits.verticalAcceleration_m_s2, limits.verticalAcceleration_m_s2);
    horizontalRateStep := Rumoca.MathUtilities.limitNorm(
      horizontalRateTarget - baseAcceleration[1:2], limits.jerk_m_s3 * limits.samplePeriod);
    verticalRateStep := Rumoca.MathUtilities.clip(
      verticalRateTarget - baseAcceleration[3],
      -limits.jerk_m_s3 * limits.samplePeriod, limits.jerk_m_s3 * limits.samplePeriod);
    commandAcceleration := cat(1,
      baseAcceleration[1:2] + horizontalRateStep,
      {baseAcceleration[3] + verticalRateStep});
  end rateStep;

  function leash "Limit the logarithm of the reference error in the vehicle frame"
    input Settings limits;
    input Real vehiclePose[10];
    input Real unleashedPose[10];
    output Real leashedPose[10];
  protected
    Real poseError[9], leashedError[9], leashedPoseRaw[10];
  algorithm
    poseError := Rumoca.LieGroups.SE23.Quat.log_map(
      Rumoca.LieGroups.SE23.Quat.product(
        Rumoca.LieGroups.SE23.Quat.inverse(vehiclePose), unleashedPose));
    leashedError := cat(1,
      Rumoca.MathUtilities.limitNorm(poseError[1:2], limits.horizontalLeash_m),
      {Rumoca.MathUtilities.clip(poseError[3], -limits.verticalLeash_m, limits.verticalLeash_m)},
      Rumoca.MathUtilities.limitNorm(poseError[4:5], limits.horizontalSpeedLeash_m_s),
      {Rumoca.MathUtilities.clip(
         poseError[6], -limits.verticalSpeedLeash_m_s, limits.verticalSpeedLeash_m_s),
       0.0,
       0.0,
       Rumoca.MathUtilities.clip(
         poseError[9], -limits.headingLeash_rad, limits.headingLeash_rad)});
    leashedPoseRaw := Rumoca.LieGroups.SE23.Quat.product(
      vehiclePose, Rumoca.LieGroups.SE23.Quat.exp_map(leashedError));
    leashedPose := cat(1,
      leashedPoseRaw[1:6],
      Rumoca.LieGroups.SO3.Quat.normalize(leashedPoseRaw[7:10]));
  end leash;

  function advance "Advance one guidance tick, entering at the measured pose and velocity"
    input Settings limits;
    input Real stick[3];
    input Real throttle;
    input Boolean engaged, wasEngaged;
    input Real positionWorldEnu_m[3], velocityWorldEnu_m_s[3], quaternionWorldBody[4];
    input Real previousPose[10], previousAcceleration[3], previousHeadingRate;
    output Real extendedPose[10];
    output Real bodyAcceleration_m_s2[3];
    output Real headingRateCommand_rad_s;
  protected
    Boolean continuing;
    Real vehicleEulerB321_rad[3], vehicleHeadingQuaternion[4], vehiclePose[10];
    Real basePose[10], baseAcceleration[3], baseHeadingRate, baseBodyVelocity[3];
    Real targetBodyVelocity[3], shapedYaw, commandAcceleration[3], commandHeadingRate;
    Real stepBodyIncrement[9], unleashedPose[10], leashedPose[10];
  algorithm
    vehicleEulerB321_rad := Rumoca.LieGroups.SO3.EulerB321.from_Quat(
      quaternionWorldBody);
    vehicleHeadingQuaternion := Rumoca.LieGroups.SO3.EulerB321.to_Quat({
      vehicleEulerB321_rad[1], 0.0, 0.0});
    vehiclePose := cat(1,
      positionWorldEnu_m,
      velocityWorldEnu_m_s,
      vehicleHeadingQuaternion);

    continuing := engaged and wasEngaged;
    basePose := if continuing then previousPose else vehiclePose;
    baseAcceleration := if continuing then previousAcceleration
      else zeros(3);
    baseHeadingRate := if continuing then previousHeadingRate
      else 0.0;
    baseBodyVelocity := Rumoca.LieGroups.SO3.Quat.rotate(
      Rumoca.LieGroups.SO3.Quat.inverse(basePose[7:10]), basePose[4:6]);
    (targetBodyVelocity, shapedYaw) := targetVelocity(limits, stick, throttle);
    commandAcceleration := rateStep(
      limits, targetBodyVelocity, baseBodyVelocity, baseAcceleration);
    commandHeadingRate := baseHeadingRate
      + limits.samplePeriod / (limits.headingRateTimeConstant_s + limits.samplePeriod)
        * (limits.headingRate_rad_s * shapedYaw - baseHeadingRate);

    stepBodyIncrement := cat(1,
      zeros(3),
      commandAcceleration * limits.samplePeriod,
      {0.0, 0.0, commandHeadingRate * limits.samplePeriod});
    unleashedPose := Rumoca.LieGroups.SE23.Quat.exp_mixed(
      basePose,
      stepBodyIncrement,
      zeros(9),
      [0.0, limits.samplePeriod; 0.0, 0.0]);
    leashedPose := leash(limits, vehiclePose, unleashedPose);
    extendedPose := if engaged then leashedPose else vehiclePose;
    bodyAcceleration_m_s2 := if engaged then commandAcceleration else zeros(3);
    headingRateCommand_rad_s := if engaged then commandHeadingRate else 0.0;
  end advance;
end Manual;
