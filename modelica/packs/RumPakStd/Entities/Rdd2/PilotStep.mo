within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

package PilotStep "Clocked manual flight using the same trajectory, guidance and rate loops as Flight"
  import Control = Rumoca.Control.Multirotor;
  import SO3 = Rumoca.LieGroups.SO3;
  import Quad = Rumoca.RigidBody.Flight.Quadrotor;
  import Bezier = Rumoca.Planning.Bezier;
  import Gains = RumPakStd.Entities.Rdd2.FlightControl;

  function initialState "Plant (21), position integral (3), pilot reference (15), charge (1)"
    input Real position[3];
    input Real orientation[4];
    output Real state[40];
  algorithm
    state := cat(1, position, zeros(3), orientation, zeros(7), Airframe.parkedAngles,
      zeros(3), position, zeros(3), orientation, zeros(5), {1.0});
  end initialState;

  function pilotRate "Apply the flatness feedforward to the desired thrust direction"
    input Real pose[10];
    input Real acceleration[3];
    input Real yaw;
    input Real yawRate;
    output Real omegaWorld[3];
  protected
    Bezier.MultirotorTrajectory path;
    Bezier.FlatReference target;
  algorithm
    path := Bezier.MultirotorTrajectory(pose[1:3], pose[4:6], acceleration,
      zeros(3), zeros(3), yaw, yawRate, 0);
    target := Bezier.flatReference(path, Airframe.mass, Gains.gravity, identity(3));
    omegaWorld := Rumoca.MathUtilities.limitNorm(
      target.bodyToWorld * target.angularVelocityBody, Gains.feedforwardLimit);
  end pilotRate;

  function guidanceCommand "Sample navigation and send a thrust and body-rate command"
    input Real state[21];
    input Real pose[10];
    input Real heading[4];
    input Real acceleration[3];
    input Real feedforward[3];
    input Real integral[3];
    output Real thrust;
    output Real bodyRate[3];
  protected
    Real attitude[4], rotation[3,3], error[9];
    Control.LogLinear.OuterLoopResult guidance;
  algorithm
    attitude := state[7:10];
    rotation := SO3.Quat.to_DCM(attitude);
    error := Control.LogLinear.stateError(state[1:3], rotation * state[4:6], attitude,
      pose[1:3], pose[4:6], heading);
    guidance := Control.LogLinear.outerLoop(error, acceleration, attitude, heading, integral,
      Gains.trim, Airframe.mass, Gains.gravity, Gains.positionGain, Gains.velocityGain);
    bodyRate := Control.LogLinear.attitudeControl(
      Gains.attitudeGain, attitude, guidance.attitudeSetpoint)
      + guidance.angularVelocityCorrection + transpose(rotation) * feedforward;
    thrust := guidance.thrust;
  end guidanceCommand;

  function constrainedRate "Couple the free dynamics to the sampled world contact planes"
    input Real state[21],targetSpeed[4],wind[3];
    input Quad.Setup plant;
    input Real planes[Airframe.probeCount,7],probes[Airframe.probeCount,3],inertia[6,6];
    input Real elapsed;
    output Real rate[21];
  protected
    Real acceleration[6];
  algorithm
    rate:=Quad.motionRate(state,targetSpeed,wind,plant);
    acceleration:=Rumoca.Simulation.Systems.CoupledSurfaceContacts.sampled(
      planes,probes,Airframe.radii,state[1:3],SO3.Quat.to_DCM(state[7:10]),inertia,
      cat(1,state[11:13],state[4:6]),cat(1,rate[11:13],rate[4:6]),elapsed,Gains.ratePeriod,
      Airframe.skidReference,Airframe.skidImpedance);
    rate[11:13]:=acceleration[1:3];
    rate[4:6]:=acceleration[4:6];
  end constrainedRate;

  function advance "One release contains whole pilot, position and body-rate periods"
    input Real beforeStep[40];
    input Boolean armed;
    input Real stick[3];
    input Real collective;
    input Real planes[Airframe.probeCount,7],probes[Airframe.probeCount,3],inertia[6,6];
    input Real wind[3];
    input Integer ticks;
    input ManualSettings limits;
    input Quad.Setup plant;
    input Real mixer[4,4];
    output Real finalState[40];
  protected
    constant Real h = Gains.ratePeriod;
    Real elapsed;
    Real state[21], integral[3], charge, pose[10], bodyAcceleration[3], yawRate;
    Real acceleration[3], euler[3], heading[4], feedforward[3], targetSpeed[4];
    Real thrust, bodyRate[3];
    Real slope[21], middle[21];
    Boolean wasArmed;
  algorithm
    state := beforeStep[1:21];
    integral := beforeStep[22:24];
    pose := beforeStep[25:34];
    bodyAcceleration := beforeStep[35:37];
    yawRate := beforeStep[38];
    wasArmed := beforeStep[39] > 0.5;
    charge := beforeStep[40];
    for i in 1:ticks loop
      (pose, bodyAcceleration, yawRate) := Control.Manual.advance(
        limits, stick, collective, armed, wasArmed, state[1:3],
        SO3.Quat.to_DCM(state[7:10]) * state[4:6], state[7:10], pose, bodyAcceleration, yawRate);
      wasArmed := armed;
      euler := SO3.EulerB321.from_Quat(pose[7:10]);
      heading := SO3.EulerB321.to_Quat({euler[1], 0, 0});
      acceleration := SO3.Quat.rotate(pose[7:10], bodyAcceleration);
      feedforward := pilotRate(pose, acceleration, euler[1], yawRate);
      for j in 1:Gains.guidancePerPilot loop
        integral := if armed then Control.LogLinear.integratePositionError(
          pose[1:3]-state[1:3], integral, Gains.guidancePeriod, Gains.gravity) else zeros(3);
        if armed then
          (thrust, bodyRate) := guidanceCommand(state, pose, heading, acceleration,
            feedforward, integral);
        else
          thrust := 0;
          bodyRate := zeros(3);
        end if;
        for k in 1:Gains.ratesPerGuidance loop
          targetSpeed := if armed then Airframe.maximumSpeed * Gains.allocate(
            bodyRate, state[11:13], thrust, mixer) else zeros(4);
          elapsed := (((i-1)*Gains.guidancePerPilot+j-1)*Gains.ratesPerGuidance+k-1)*h;
          slope := constrainedRate(state,targetSpeed,wind,plant,planes,probes,inertia,elapsed);
          middle := state + (h/2)*slope;
          state := state + h*constrainedRate(middle,targetSpeed,wind,plant,planes,probes,inertia,elapsed+h/2);
          state[7:10] := SO3.Quat.normalize(state[7:10]);
          charge := max(0, charge - h * Battery.currentDraw(
            middle[14:17]/Airframe.maximumSpeed) / (3600 * Battery.capacityAh));
        end for;
      end for;
    end for;
    finalState := cat(1, state, integral, pose, bodyAcceleration, {yawRate, if armed then 1.0 else 0.0, charge});
  end advance;
end PilotStep;
