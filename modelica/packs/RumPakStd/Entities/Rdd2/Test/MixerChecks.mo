within RumPakStd.Entities.Rdd2.Test;

// SPDX-License-Identifier: Apache-2.0

model MixerChecks "Check achieved body moments independently of how the mixer desaturates"
  import Allocation = Rumoca.Control.Multirotor.Allocation;
  final parameter RotorGeometry geometry = RotorGeometry();
  final parameter Real mixer[4,4] = Allocation.quadrotorWrenchToThrust(
    geometry.positionBodyFlu_m, geometry.yawMomentPerThrust_m);
  final parameter Real effect[4,4] = Allocation.rotorEffectiveness(
    geometry.positionBodyFlu_m, geometry.yawMomentPerThrust_m);
  final parameter Real limit = Airframe.thrustCoefficient*Airframe.maximumSpeed^2;
  final parameter Real requested[3] = {0.27,-0.41,0.09};
  final parameter Real rates[3] = requested ./ (Airframe.inertia .* FlightControl.rateGain);
  final parameter Real idle = Airframe.armedIdleSpeed / Airframe.maximumSpeed;
  Real steering[4] = FlightControl.allocate(rates,zeros(3),4*limit,mixer,minimumSpeed=Airframe.armedIdleSpeed);
  Real level[4] = FlightControl.allocate(zeros(3),zeros(3),4*limit,mixer,minimumSpeed=Airframe.armedIdleSpeed);
  Real hover[4] = FlightControl.allocate(rates,zeros(3),FlightControl.trim,mixer,minimumSpeed=Airframe.armedIdleSpeed);
  Real saturated[4] = FlightControl.mixCommands(4*limit,{2,0,1.4},mixer,limit,idle);
  Real coasting[4] = FlightControl.allocate(rates,zeros(3),0,mixer,minimumSpeed=Airframe.armedIdleSpeed);
  Real stopped[4] = FlightControl.allocate(rates,zeros(3),0,mixer);
  output Real fullWrench[4] = effect*(limit*(steering .* steering));
  output Real hoverWrench[4] = effect*(limit*(hover .* hover));
  output Real saturatedWrench[4] = effect*(limit*(saturated .* saturated));
equation
  assert(min(level) > 1-1e-8, "Pure collective must allow full thrust");
  assert(max(steering) > 1-1e-8 and max(steering) <= 1 and fullWrench[1] < 4*limit,
    "Only reduce collective until the most loaded rotor reaches its limit");
  assert(max(abs(fullWrench[2:4]-requested)) < 1e-8,
    "Full throttle must retain roll, pitch and yaw authority");
  assert(max(abs(hoverWrench[2:4]-requested)) < 1e-8 and abs(hoverWrench[1]-FlightControl.trim) < 1e-8,
    "Unsaturated commands must preserve both lift and moments");
  assert(abs(saturatedWrench[2]-2) < 1e-8 and abs(saturatedWrench[3]) < 1e-8 and
    saturatedWrench[4] > 0 and saturatedWrench[4] < 1.4,
    "Infeasible yaw must yield to feasible roll and pitch");
  assert(max(stopped) < 1e-7, "Steering alone must not spin up stopped motors");
  assert(min(saturated) >= idle-1e-8 and max(abs(coasting-fill(idle,4))) < 1e-7,
    "Saturated yaw and zero collective must respect the armed speed floor");
end MixerChecks;
