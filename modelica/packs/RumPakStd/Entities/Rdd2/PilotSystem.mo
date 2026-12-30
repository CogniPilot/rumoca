within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

model PilotSystem "Fixed-step manual flight with continuously sampled rotor links"
  import Ode = Rumoca.DifferentialEquations;
  import Quat = Rumoca.LieGroups.SO3.Quat;
  import Quad = Rumoca.RigidBody.Flight.Quadrotor;
  import Allocation = Rumoca.Control.Multirotor.Allocation;
  extends AirVehicle(hubs=geometry.positionBodyFlu_m, surface(lookAhead=.12));

  parameter Real initialGroundClearance_m(unit="m") = 0.02;
  input Real stick[3], collective, flightMode;
  input Boolean armed;
  input Real cruise;
  output Real rotorSpeed[4];
  output Real charge;
protected
  discrete Real boost(start=0,fixed=true);
  final parameter Integer ticks = 4 "Pilot releases per exchange with the environment";
  final parameter ManualSettings pilot = ManualSettings(stickDeadband=0,stickExpo=0,horizontalSpeed_m_s=20)
    "The shared input panel already shapes analog sticks. Keep digital half travel linear";
  final parameter Real period = ticks * pilot.samplePeriod;
  final parameter RotorGeometry geometry = RotorGeometry();
  final parameter Quad.Setup setup(mass=Airframe.mass, gravity=Airframe.gravity,
    inertia=Airframe.inertia, arm=geometry.armLength_m,
    thrustCoefficient=Airframe.thrustCoefficient, spin=geometry.spinDirection,
    effectiveness=Allocation.rotorEffectiveness(geometry.positionBodyFlu_m, geometry.yawMomentPerThrust_m),
    response=Quad.Response());
  final parameter Real mixer[4,4] = Allocation.quadrotorWrenchToThrust(
    geometry.positionBodyFlu_m, geometry.yawMomentPerThrust_m);
  final parameter Real seed[PilotStep.stateSize] = PilotStep.initialState(
    spawn.positionENU + {0,0,Airframe.skidDrop+initialGroundClearance_m}, spawn.orientation);
  discrete Real first[PilotStep.stateSize](start=seed, each fixed=true);
  discrete Real last[PilotStep.stateSize](start=seed, each fixed=true);
  discrete Real release(start=0, fixed=true);
  Real fraction=noEvent(min(1,max(0,(time-release)/period)));
  Real attitude[4] = first[7:10]+fraction*(last[7:10]-first[7:10]);
  Real shaftRate[4];
  Real planes[Airframe.probeCount,7];
  Real startVelocity[3] = Quat.to_DCM(first[7:10])*first[4:6];
  Real endVelocity[3] = Quat.to_DCM(last[7:10])*last[4:6];
initial equation
  assert(abs(pilot.samplePeriod - FlightControl.guidancePerPilot*FlightControl.guidancePeriod) < 1e-12,
    "Each manual reference must cover two guidance releases");
algorithm
  when sample(0,period) then
    first := pre(last);
    release := time;
    boost := if armed and flightMode<0.5 and cruise>0.5 then min(1,pre(boost)+period/3) else 0;
    last := PilotStep.advance(first, armed, stick, collective, flightMode,
      pre(planes), probes, inertia, pre(air[1,:]), ticks,
      PilotStep.cruiseLimits(pilot,collective,boost,first[3]-Airframe.skidDrop-pre(supportHeight)),
      setup, mixer, boost);
  end when;
equation
  (sites[1,:], velocity) = Ode.hermiteSample(first[1:3], last[1:3],
    startVelocity, endVelocity, period, fraction);
  rendered.pose.q = Quat.normalize(attitude);
  angularVelocity = rotation*(first[11:13]+fraction*(last[11:13]-first[11:13]));
  for i in 1:Airframe.probeCount loop
    planes[i,:] = cat(1,{surface.centres[i,:]*surface.witnesses[i,2:4]-surface.gap[i]},
      surface.witnesses[i,2:4],surface.supportVelocity[i,:]);
  end for;
  (bladeAngle, shaftRate) = Ode.hermiteSample(first[18:21], last[18:21],
    geometry.spinDirection .* first[14:17], geometry.spinDirection .* last[14:17], period, fraction);
  rotorSpeed = geometry.spinDirection .* shaftRate;
  charge = first[40] + fraction*(last[40]-first[40]);
end PilotSystem;
