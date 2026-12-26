within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

block ManualTrajectorySource
  "Trajectory reference the pilot pushes along SE_2(3) with the sticks"
  import Interfaces = RumPakStd.Entities.Rdd2.ControllerInterfaces;

  parameter Real samplePeriod(unit = "s") = defaults.samplePeriod;
  parameter Real stickDeadband(min = 0.0, max = 0.99) = defaults.stickDeadband;
  parameter Real stickExpo(min = 0.0, max = 1.0) = defaults.stickExpo;
  parameter Real horizontalSpeed_m_s(unit = "m/s", min = 0.0) = defaults.horizontalSpeed_m_s;
  parameter Real climbSpeed_m_s(unit = "m/s", min = 0.0) = defaults.climbSpeed_m_s;
  parameter Real descentSpeed_m_s(unit = "m/s", min = 0.0) = defaults.descentSpeed_m_s;
  parameter Real horizontalAcceleration_m_s2(unit = "m/s2", min = 0.0) = defaults.horizontalAcceleration_m_s2;
  parameter Real verticalAcceleration_m_s2(unit = "m/s2", min = 0.0) = defaults.verticalAcceleration_m_s2;
  parameter Real jerk_m_s3(unit = "m/s3", min = 0.0) = defaults.jerk_m_s3;
  parameter Real headingRate_rad_s(unit = "rad/s", min = 0.0) = defaults.headingRate_rad_s;
  parameter Real headingRateTimeConstant_s(unit = "s", min = 0.0) = defaults.headingRateTimeConstant_s;
  parameter Real horizontalLeash_m(unit = "m", min = 0.0) = defaults.horizontalLeash_m;
  parameter Real verticalLeash_m(unit = "m", min = 0.0) = defaults.verticalLeash_m;
  parameter Real horizontalSpeedLeash_m_s(unit = "m/s", min = 0.0) = defaults.horizontalSpeedLeash_m_s;
  parameter Real verticalSpeedLeash_m_s(unit = "m/s", min = 0.0) = defaults.verticalSpeedLeash_m_s;
  parameter Real headingLeash_rad(unit = "rad", min = 0.0) = defaults.headingLeash_rad;

  input Boolean engaged "The pilot has selected this guidance source";
  Interfaces.PilotInput pilot;
  Interfaces.GuidanceStateInput navigation;

  discrete output Real extendedPose[10](
    start = {0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0},
    each fixed = true)
    "Reference on SE_2(3): {position ENU, velocity ENU, heading quaternion}";
  discrete output Real positionWorldEnu_m[3](
    each unit = "m", each start = 0.0, each fixed = true);
  discrete output Real velocityWorldEnu_m_s[3](
    each unit = "m/s", each start = 0.0, each fixed = true);
  discrete output Real accelerationWorldEnu_m_s2[3](
    each unit = "m/s2", each start = 0.0, each fixed = true);
  discrete output Real headingQuaternionWorldBody[4](
    start = {1.0, 0.0, 0.0, 0.0}, each fixed = true);
  discrete output Real yaw_rad(unit = "rad", start = 0.0, fixed = true)
    "Heading of the reference pose, published for the message schema";
  discrete output Real headingRateCommand_rad_s(
    unit = "rad/s", start = 0.0, fixed = true);
  discrete output Real bodyAcceleration_m_s2[3](
    each unit = "m/s2", each start = 0.0, each fixed = true)
    "Commanded acceleration of the reference in its own heading frame";

protected
  discrete Boolean wasEngaged(start = false, fixed = true);
  final parameter ManualSettings defaults = ManualSettings();
  final parameter Rumoca.Control.Multirotor.Manual.Settings tuning(
    final samplePeriod = samplePeriod,
    final stickDeadband = stickDeadband,
    final stickExpo = stickExpo,
    final horizontalSpeed_m_s = horizontalSpeed_m_s,
    final climbSpeed_m_s = climbSpeed_m_s,
    final descentSpeed_m_s = descentSpeed_m_s,
    final horizontalAcceleration_m_s2 = horizontalAcceleration_m_s2,
    final verticalAcceleration_m_s2 = verticalAcceleration_m_s2,
    final jerk_m_s3 = jerk_m_s3,
    final headingRate_rad_s = headingRate_rad_s,
    final headingRateTimeConstant_s = headingRateTimeConstant_s,
    final horizontalLeash_m = horizontalLeash_m,
    final verticalLeash_m = verticalLeash_m,
    final horizontalSpeedLeash_m_s = horizontalSpeedLeash_m_s,
    final verticalSpeedLeash_m_s = verticalSpeedLeash_m_s,
    final headingLeash_rad = headingLeash_rad);
  discrete Real referenceEulerB321_rad[3](each start=0, each fixed=true);

equation
  assert(samplePeriod > 0.0,
    "ManualTrajectorySource sample period must be positive");
  assert(horizontalLeash_m > 0.0 and verticalLeash_m > 0.0
    and horizontalSpeedLeash_m_s > 0.0 and verticalSpeedLeash_m_s > 0.0
    and headingLeash_rad > 0.0,
    "ManualTrajectorySource leash bounds must be positive");
  assert(headingLeash_rad < 3.141592653589793,
    "ManualTrajectorySource heading leash must stay inside the principal
     logarithm domain");

algorithm
  when sample(0.0, samplePeriod) then
    (extendedPose, bodyAcceleration_m_s2, headingRateCommand_rad_s) :=
      Rumoca.Control.Multirotor.Manual.advance(
        tuning, pilot.stick, pilot.throttle, engaged, pre(wasEngaged),
        navigation.positionWorldEnu_m, navigation.velocityWorldEnu_m_s,
        navigation.quaternionWorldBody, pre(extendedPose), pre(bodyAcceleration_m_s2),
        pre(headingRateCommand_rad_s));
    positionWorldEnu_m := extendedPose[1:3];
    velocityWorldEnu_m_s := extendedPose[4:6];
    headingQuaternionWorldBody := extendedPose[7:10];
    accelerationWorldEnu_m_s2 := Rumoca.LieGroups.SO3.Quat.rotate(
      headingQuaternionWorldBody, bodyAcceleration_m_s2);
    referenceEulerB321_rad := Rumoca.LieGroups.SO3.EulerB321.from_Quat(
      headingQuaternionWorldBody);
    yaw_rad := referenceEulerB321_rad[1];

    wasEngaged := engaged;
  end when;

  annotation(Documentation(info = "<html>
    <h4>What the sticks command</h4>
    <p>The sticks command the motion of the trajectory reference, not of the
    vehicle. The reference is an extended pose that integrates the shaped
    command and the existing position cascade tracks it, so this block adds a
    setpoint source and no second controller.</p>
    <h4>The group, and why this one</h4>
    <p>The reference is an element of SE_2(3),
    <code>{position ENU, velocity ENU, heading quaternion}</code>, the same
    group and the same coordinate layout the tracking loop and the estimator
    already use. A carrot has intrinsic velocity state, because its command is
    acceleration limited and its velocity is the feed-forward the cascade
    consumes, so velocity belongs inside the group element rather than beside
    it. The reference then maps one to one onto the four reference inputs of
    <code>Rumoca.Control.Multirotor.LogLinear.Controller</code>: position, velocity,
    the heading quaternion, and the rotated body acceleration.</p>
    <p>Four things follow from the group formulation rather than being coded.
    The heading-frame stick mapping is just the fact that the command lives in
    the reference's own frame. One sample of the carrot's double integration,
    stick acceleration to velocity to position while the heading turns, is one
    exponential of one tangent vector. Bumpless entry is one assignment of the
    estimated extended pose, position, velocity, and heading together. And the
    update is left equivariant, so the same stick sequence flown from a rotated
    and translated initial pose produces the rotated and translated trajectory
    exactly.</p>
    <p>The rotation block is generated only by the world-vertical generator, so
    the reference quaternion is a pure heading rotation for all time and
    heading wrap-around is not representable rather than handled. There is no
    angle accumulation and no angle normalization in this block. The pilot
    commands no roll or pitch in this mode, which is why the reference attitude
    the guidance already expects is heading only.</p>
    <h4>One flow, shared with the estimator</h4>
    <p>A sample of reference motion is one call to
    <code>Rumoca.LieGroups.SE23.Quat.exp_mixed</code>, the exact flow of the
    time-extended SE_2(3) in which a world-frame term is a left factor, the
    body input a right factor, and the velocity-to-position coupling exact
    through a nilpotent time block. It is the same primitive, with the same
    argument order, that
    <code>Rumoca.Estimation.StrapdownINS.ESKF.predictNominal</code> propagates the
    nominal state with; the only difference is that a reference is not in free
    fall, so the world-frame increment is zero where the estimator passes
    gravity. The commanded acceleration and heading rate are the body
    increment, and the double integration a pushed reference needs falls out
    of the coupling block instead of being written by hand.</p>
    <h4>Error convention</h4>
    <p>The error is <code>log(vehiclePose^-1 * referencePose)</code> on
    SE_2(3), a left-invariant error read in the local frame, and the reference
    advances by right composition <code>X * exp(xi)</code>. This is the same
    convention as both neighbours:
    <code>Rumoca.Control.Multirotor.LogLinear.stateError</code> takes
    <code>log(actual^-1 * reference)</code> through
    <code>Rumoca.LieGroups.SE23.Quat</code>, and
    <code>Rumoca.Estimation.StrapdownINS.ESKF.inject</code> right-injects its local
    tangent correction as <code>X * exp(delta)</code>. Guidance, estimation,
    and this source therefore all read their tangents in the local frame, which
    is the mismatch that would otherwise stay invisible until it flew.</p>
    <h4>Why the reference is pushed rather than latched</h4>
    <p>The alternative, and what PX4's Position mode does, is to control
    velocity while the sticks are deflected and latch a position setpoint once
    the vehicle has stopped. That design carries a discrete lock state, a
    release detector, a braking phase, and a handoff whose two sides have to be
    made to agree. Pushing the reference has none of those: releasing the
    sticks is not a mode change, it is a zero commanded velocity, and the same
    equations decelerate the reference and then hold it. Position control and
    therefore wind rejection are active the whole time, and there is one fewer
    discrete state to reason about. This is ArduPilot's Loiter lineage, where
    the hold target is the running integral of the feed-forward velocity and
    stopping is the degenerate case of the same code path.</p>
    <h4>The three mechanisms a pushed reference needs</h4>
    <ul>
      <li>A leash on the error logarithm. Its position block bounds how far the
      reference may lead a vehicle that cannot keep up, so a release never
      commands a flight back to wherever the reference reached. Its velocity
      block bounds how much faster the reference may be travelling than the
      vehicle, which is the anti-windup of the velocity feed-forward.</li>
      <li>A shaped command: dead band and expo on the sticks, then an
      acceleration and jerk bounded approach to the commanded velocity, so the
      reference decelerates smoothly to rest on release instead of needing an
      explicit braking phase.</li>
      <li>Bumpless entry, which the anchoring above gives without a branch.</li>
    </ul>
    <h4>Known limits</h4>
    <p>Yawing while flying rotates the commanded direction with the heading, so
    the reference follows a curve; the acceleration bound is what limits how
    tight that curve can be, exactly as it limits a straight-line change of
    speed. A yaw rate whose implied centripetal acceleration exceeds the bound
    widens the turn rather than being refused.</p>
    <p><code>Rumoca.Planning.Interfaces.TrajectoryReferenceOutput</code> carries the
    heading as a scalar, so the reference quaternion is also published as
    <code>yaw_rad</code> and rebuilt by the guidance task. The projection is
    exact for a pure heading rotation and no angle is accumulated across
    samples, but carrying the quaternion in the message would remove the chart
    from the path entirely.</p>
    <h4>Conventions</h4>
    <p>Positions and velocities are world ENU. <code>pilot.stick</code> is
    normalized {roll, pitch, yaw} in body FLU, matching
    <code>Entities.Rdd2.CommandMapping</code>; <code>pilot.throttle</code> is
    normalized collective whose center commands level flight in this mode. The
    SE_2(3) tangent is ordered {position, velocity, rotation}, as in
    <code>Rumoca.LieGroups.SE23.Quat</code>.</p>
    <h4>Timing</h4>
    <p>One <code>sample</code> clock, every history reference an explicit
    <code>pre</code>. The block is a pure function of this sample's pilot and
    navigation inputs and the previous accepted reference.</p>
  </html>"));
end ManualTrajectorySource;
