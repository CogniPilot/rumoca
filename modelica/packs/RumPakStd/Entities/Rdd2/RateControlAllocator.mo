within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

block RateControlAllocator
  "Sampled body-rate control and motor allocation task"
  import Interfaces = RumPakStd.Entities.Rdd2.ControllerInterfaces;

  parameter Real samplePeriod(unit = "s") = FlightControl.ratePeriod;
  parameter Real inertia[3] = Airframe.inertia;
  parameter Real rateGain[3] = FlightControl.rateGain;
  parameter Real maximumBodyMoment_Nm[3] = FlightControl.momentLimit
    "Conservative requested-moment bounds before allocation";
  parameter Real thrustCoefficient = Airframe.thrustCoefficient
    "Rotor thrust coefficient [N/(rad/s)^2]";
  parameter Real maxMotorSpeed(unit = "rad/s") = Airframe.maximumSpeed;
  parameter Entities.Rdd2.RotorGeometry rotorGeometry =
    Entities.Rdd2.RotorGeometry()
    "Airframe geometry, fixed at code generation; geometry changes recompile
     through calibration rather than tuning the allocation at runtime"
    annotation(Evaluate = true);
  parameter Real wrenchToRotorThrust[4, 4] =
    Rumoca.Control.Multirotor.Allocation.quadrotorWrenchToThrust(
      rotorGeometry.positionBodyFlu_m,
      rotorGeometry.yawMomentPerThrust_m);

  Interfaces.RateControlInput inputSignal;
  Interfaces.MotorCommands commands;

protected
  discrete Real allocatedMotorCommand[4](each start = 0.0, each fixed = true);

equation
  commands.motor = if inputSignal.armed then
      allocatedMotorCommand
    else
      zeros(4);

initial algorithm
  assert(inertia[1] > 0.0 and inertia[2] > 0.0 and inertia[3] > 0.0,
    "Every body inertia must be positive");
  assert(rateGain[1] >= 0.0 and rateGain[2] >= 0.0 and rateGain[3] >= 0.0,
    "Every body-rate gain must be nonnegative");
  assert(thrustCoefficient > 0.0,
    "Every rotor thrust coefficient must be positive");
  assert(maxMotorSpeed > 0.0,
    "Every maximum rotor speed must be positive");

algorithm
  when sample(0.0, samplePeriod) then
    allocatedMotorCommand := FlightControl.allocate(
      inputSignal.angularVelocityCommandFlu_rad_s,
      inputSignal.angularVelocityMeasuredFlu_rad_s, inputSignal.thrust_N,
      wrenchToRotorThrust, inertia, rateGain, maximumBodyMoment_Nm,
      thrustCoefficient, maxMotorSpeed, Airframe.armedIdleSpeed);
  end when;

  annotation(Documentation(info = "<html>
    <p>This block owns the fast RTOS task boundary. It samples the outer-loop
    body-rate and thrust command, computes body moment in the shared FLU
    convention, and allocates the result to the four motors.</p>
    <p>The model intentionally retains vector and matrix equations. Rumoca
    lowers those equations to bounded scalar Production Code; the source model
    remains compact and auditable.</p>
  </html>"));
end RateControlAllocator;
