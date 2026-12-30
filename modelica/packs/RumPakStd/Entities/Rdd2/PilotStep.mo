within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

package PilotStep "Clocked manual flight using the same trajectory, guidance and rate loops as Flight"
  import Control = Rumoca.Control.Multirotor;
  import SO3 = Rumoca.LieGroups.SO3;
  import Quad = Rumoca.RigidBody.Flight.Quadrotor;
  import Bezier = Rumoca.Planning.Bezier;
  import Gains = RumPakStd.Entities.Rdd2.FlightControl;

  constant Real maximumThrust = 4*Airframe.thrustCoefficient*Airframe.maximumSpeed^2;
  constant Real hoverFraction = Airframe.mass*Airframe.gravity/maximumThrust;

  constant Integer stateSize=42;
  function initialState "Plant (21), position integral (3), pilot reference (15), charge, throttle and skid contact"
    input Real position[3];
    input Real orientation[4];
    output Real state[stateSize];
  algorithm
    // Use the settled skid margin on the first support query. A ground
    // spawn starts slightly above the floor to avoid initial penetration.
    state := cat(1, position, zeros(3), orientation, zeros(7), Airframe.parkedAngles,
      zeros(3), position, zeros(3), orientation, zeros(5), {1.0,hoverFraction,1});
  end initialState;

  function manualRates "Auto level commands tilt at the current heading. Acro commands body rates"
    input Real attitude[4], stick[3], flightMode;
    output Real rates[3];
  protected
    constant Real tiltLimit = 0.72;
    constant Real maxBodyRate = 4.2;
    constant Real maxYawRate = 2.2;
    Real euler[3], target[4];
  algorithm
    if flightMode > 1.5 then
      rates := maxBodyRate*stick;
    else
      euler := SO3.EulerB321.from_Quat(attitude);
      target := SO3.EulerB321.to_Quat({euler[1],tiltLimit*stick[2],tiltLimit*stick[1]});
      rates := Control.LogLinear.attitudeControl(Gains.attitudeGain,attitude,target);
    end if;
    rates[3] := maxYawRate*stick[3];
  end manualRates;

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
    input Real wind[3] "World air velocity at this release";
    input Quad.Setup plant;
    output Real thrust;
    output Real bodyRate[3];
  protected
    Real attitude[4], rotation[3,3], error[9], drag[3];
    Control.LogLinear.OuterLoopResult guidance;
  algorithm
    attitude := state[7:10];
    rotation := SO3.Quat.to_DCM(attitude);
    error := Control.LogLinear.stateError(state[1:3], rotation * state[4:6], attitude,
      pose[1:3], pose[4:6], heading);
    // Compensate the same FLU drag as Quad.motionRate, including its vertical
    // component in tilted flight. Leave feedback authority for tracking error.
    drag := Rumoca.RigidBody.Aerodynamics.drag(transpose(rotation)*wind-state[4:6],
      plant.response.dragArea, plant.response.airDensity, plant.response.linearDrag);
    guidance := Control.LogLinear.outerLoop(error, acceleration-rotation*drag/plant.mass,
      attitude, heading, integral, plant.mass*plant.gravity, plant.mass, plant.gravity,
      Gains.positionGain, Gains.velocityGain);
    bodyRate := Control.LogLinear.attitudeControl(
      Gains.attitudeGain, attitude, guidance.attitudeSetpoint)
      + guidance.angularVelocityCorrection + transpose(rotation) * feedforward;
    thrust := min(guidance.thrust,maximumThrust);
  end guidanceCommand;

  function support "Number of skid contacts near an upward-facing support"
    input Real state[21],planes[Airframe.probeCount,7],probes[Airframe.probeCount,3];
    input Real margin=0.003;
    output Integer count;
  protected
    Real rotation[3,3],centre[3];
  algorithm
    count:=0;
    rotation:=SO3.Quat.to_DCM(state[7:10]);
    for foot in 1:4 loop
      centre:=state[1:3]+rotation*probes[foot,:];
      if planes[foot,4]>0.9 and centre*planes[foot,2:4]-planes[foot,1]<margin then
        count:=count+1;
      end if;
    end for;
  end support;

  function seatSkids "Low-speed inelastic touchdown on a common, stationary support"
    input Real state[21], planes[Airframe.probeCount,7], probes[Airframe.probeCount,3];
    output Real result[21];
  protected
    Real rotation[3,3], normal[3], q[4], heights[4], up[3], alignment;
  algorithm
    result := state;
    if state[4:6]*state[4:6] > 0.75^2 or state[11:13]*state[11:13] > 1.5^2
       or min(planes[1:4,4]) < 0.92 or sum(abs(planes[1:4,5:7])) > 1e-6 then
      return;
    end if;
    rotation := SO3.Quat.to_DCM(state[7:10]);
    up := rotation[:,3];
    normal := planes[1,2:4];
    alignment := up*normal;
    if alignment < 0.89 or normal*(rotation*state[4:6]) > 0.05 then
      return;
    end if;
    // Align the skid plane without changing heading about its normal.
    // Edges, stairs and moving decks retain the full multi-contact response.
    q := SO3.Quat.normalize(cat(1,{1+alignment},cross(up,normal)));
    q := SO3.Quat.product(q,state[7:10]);
    rotation := SO3.Quat.to_DCM(q);
    for i in 1:4 loop
      heights[i] := (planes[i,1]-(state[1:3]+rotation*probes[i,:])*planes[i,2:4])/planes[i,4];
    end for;
    if max(heights)-min(heights)<0.004 and abs(max(heights))<0.07 then
      result[3] := state[3]+max(heights);
      result[7:10] := q;
      result[4:6] := zeros(3);
      result[11:13] := zeros(3);
    end if;
  end seatSkids;

  function holdSkids "Static friction for a settled landing on fixed ground"
    input Real state[21],planes[Airframe.probeCount,7],probes[Airframe.probeCount,3];
    input Real wind[3];
    input Quad.Setup plant;
    output Real settled[21];
  protected
    Real rotation[3,3],free[21],force[3];
  algorithm
    settled:=state;
    if state[4:6]*state[4:6]<0.0016 and state[11:13]*state[11:13]<0.01
        and sum(abs(planes[1:4,5:7]))<1e-6 and support(state,planes,probes)>=3 then
      rotation:=SO3.Quat.to_DCM(state[7:10]);
      free:=Quad.motionRate(state,zeros(4),wind,plant);
      force:=rotation*free[4:6];
      if sqrt(force[1]^2+force[2]^2)<-0.6*force[3] then
        settled[4:6]:=zeros(3);
        settled[11:13]:=zeros(3);
      end if;
    end if;
  end holdSkids;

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

  function cruiseLimits "Scale vertical speed at the same cadence as horizontal movement"
    input ManualSettings normal;
    input Real collective, boost;
    input Real clearance(unit="m") "Height of the skids over the support below the aircraft";
    output ManualSettings adjusted;
  protected
    constant Real maximum = 10 "Cruise speed in either vertical direction, m/s";
    Real travel, gain, brakingSpeed;
  algorithm
    adjusted := normal;
    if boost > 0 then
      // Half stick is full keyboard deflection. Preserve fine analog control
      // around neutral and cap the resulting speed for larger deflections.
      travel := max(0.5,abs(2*collective-1));
      gain := (1-boost)*normal.climbSpeed_m_s + boost*2*maximum;
      adjusted.climbSpeed_m_s := min(gain,maximum/travel);
      // Leave room for jerk-limited braking and the ordinary landing flare.
      brakingSpeed := sqrt(2*(2/3)*normal.verticalAcceleration_m_s2*max(0,clearance-1.5));
      gain := (1-boost)*normal.descentSpeed_m_s + boost*2*maximum;
      adjusted.descentSpeed_m_s := min(gain,max(normal.descentSpeed_m_s,
        min(maximum,brakingSpeed)/travel));
    end if;
  end cruiseLimits;

  function advance "One release contains whole pilot, position and body-rate periods"
    input Real beforeStep[stateSize];
    input Boolean armed;
    input Real stick[3];
    input Real collective, flightMode;
    input Real planes[Airframe.probeCount,7],probes[Airframe.probeCount,3],inertia[6,6];
    input Real wind[3];
    input Integer ticks;
    input ManualSettings limits;
    input Quad.Setup plant;
    input Real mixer[4,4];
    input Real boost=0;
    output Real finalState[stateSize];
  protected
    constant Real h = Gains.ratePeriod;
    Real elapsed;
    Real state[21], integral[3], charge, pose[10], bodyAcceleration[3], yawRate;
    Real acceleration[3], euler[3], heading[4], feedforward[3], targetSpeed[4];
    Real thrust, bodyRate[3], throttle;
    Real slope[21], middle[21];
    Boolean holding, wasHolding, landed;
    Real command[3], anchor[21];
  algorithm
    state := beforeStep[1:21];
    integral := beforeStep[22:24];
    pose := beforeStep[25:34];
    bodyAcceleration := beforeStep[35:37];
    yawRate := beforeStep[38];
    // Manual modes always receive the original sticks. A half-travel digital
    // direction ramps from 2.5 to 20 m/s, bounded by the circular stick gate.
    command := cat(1,(0.25+1.75*boost)*stick[1:2],{stick[3]});
    wasHolding := beforeStep[39] > 0.5;
    charge := beforeStep[40];
    throttle := beforeStep[41];
    landed := beforeStep[42]>0.5;
    for i in 1:ticks loop
      // A skid can briefly unload as the other feet settle. Stay at idle
      // through a bounce, but release immediately for a climb command.
      landed := collective<=0.5 and
        support(state,planes,probes,if landed then 0.08 else 0.003)>0;
      if landed and support(state,planes,probes)>0 then
        state := seatSkids(state,planes,probes);
      end if;
      holding := armed and flightMode<0.5 and not landed;
      (pose, bodyAcceleration, yawRate) := Control.Manual.advance(
        limits, command, collective, holding, wasHolding, state[1:3],
        SO3.Quat.to_DCM(state[7:10]) * state[4:6], state[7:10], pose, bodyAcceleration, yawRate);
      wasHolding := holding;
      euler := SO3.EulerB321.from_Quat(pose[7:10]);
      heading := SO3.EulerB321.to_Quat({euler[1], 0, 0});
      acceleration := SO3.Quat.rotate(pose[7:10], bodyAcceleration);
      feedforward := pilotRate(pose, acceleration, euler[1], yawRate);
      for j in 1:Gains.guidancePerPilot loop
        integral := if holding then Control.LogLinear.integratePositionError(
          pose[1:3]-state[1:3], integral, Gains.guidancePeriod, Gains.gravity) else zeros(3);
        if holding then
          (thrust, bodyRate) := guidanceCommand(state, pose, heading, acceleration,
            feedforward, integral, wind, plant);
          // Track the controller's collective so switching to manual retains lift.
          throttle := throttle + Gains.guidancePeriod*8*(min(1,max(0,thrust/maximumThrust))-throttle);
        elseif armed and not landed then
          throttle := min(1,max(0,throttle+Gains.guidancePeriod*0.45*(2*collective-1)));
          thrust := maximumThrust*throttle;
          bodyRate := manualRates(state[7:10],stick,flightMode);
        else
          throttle := hoverFraction;
          thrust := 0;
          bodyRate := zeros(3);
        end if;
        for k in 1:Gains.ratesPerGuidance loop
          targetSpeed := if not armed or charge <= 0 then zeros(4)
            elseif landed then fill(Airframe.armedIdleSpeed,4)
            else Airframe.maximumSpeed * Gains.allocate(bodyRate, state[11:13], thrust, mixer,
              minimumSpeed=Airframe.armedIdleSpeed);
          elapsed := (((i-1)*Gains.guidancePerPilot+j-1)*Gains.ratesPerGuidance+k-1)*h;
          anchor := state;
          slope := constrainedRate(state,targetSpeed,wind,plant,planes,probes,inertia,elapsed);
          middle := state + (h/2)*slope;
          state := state + h*constrainedRate(middle,targetSpeed,wind,plant,planes,probes,inertia,elapsed+h/2);
          state[7:10] := SO3.Quat.normalize(state[7:10]);
          if not armed or landed then
            state := holdSkids(state,planes,probes,wind,plant);
            if state[4:6]*state[4:6]<1e-16 then
              state[1:3] := anchor[1:3];
              state[7:10] := anchor[7:10];
            end if;
          end if;
          charge := max(0, charge - h * Battery.currentDraw(
            middle[14:17]/Airframe.maximumSpeed) / (3600 * Battery.capacityAh));
        end for;
      end for;
    end for;
    finalState := cat(1, state, integral, pose, bodyAcceleration,
      {yawRate, if holding then 1.0 else 0.0, charge, throttle, if landed then 1.0 else 0.0});
  end advance;
end PilotStep;
