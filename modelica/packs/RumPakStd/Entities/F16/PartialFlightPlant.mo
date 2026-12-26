within RumPakStd.Entities.F16;
partial model PartialFlightPlant "Common F-16 loads, controls, and compatibility outputs"
  constant Boolean useSI;
  final parameter Real foot=if useSI then metresPerFoot else 1;
  final parameter Real poundForce=if useSI then newtonsPerPoundForce else 1;
  final parameter Real degree=if useSI then radiansPerDegree else 1;
  parameter Dynamics.Airframe airframe(final foot=foot,final poundForce=poundForce,final degree=degree);
  parameter Real initialState[16]=Dynamics.launchState(zeros(3),0,502*foot,0.03691,0.03691,0.1385,degree)
    "Initial state in this plant's units";

  input Real throttle(min=0,max=1);
  input Real propulsionFraction(min=0,max=1)=1 "Zero during a simulated engine cutoff";
  input Real aileronCommand(unit=surfaceUnit,min=-21.5*degree,max=21.5*degree);
  input Real elevatorCommand(unit=surfaceUnit,min=-25*degree,max=25*degree);
  input Real rudderCommand(unit=surfaceUnit,min=-30*degree,max=30*degree);
  input Real actuatorAuthority[3](each min=0,each max=1)=ones(3)
    "Aileron, elevator and rudder actuator rate fractions. Zero holds the realized deflection";
  input Real surfaceDamage[5](each min=0,each max=1)=zeros(5) "Wings, stabilators and fin";
  input Real speedBrakeDeflection(unit="rad")=0;
  input Real gearDeployment(min=0,max=1)=0;
  input Real flapDeployment(min=0,max=1)=0;
  input Real gearLoad[6]=zeros(6) "External gear forces and moments in body-forward-right-down axes";

  output Real state[16](start=initialState)
    "Airspeed, alpha, beta, roll, pitch, yaw, p, q, r, north, east, altitude, power, aileron, elevator, rudder";
  output Real bodyForce[3](each unit=if useSI then "N" else "lbf") "Forward, right, down, including weight";
  output Real bodyMoment[3](each unit=if useSI then "N.m" else "lbf.ft") "Roll, pitch, yaw";
  output Real velocityBody[3];
  output Real orientationNED[4] "Scalar-first body-FRD to north-east-down quaternion";
  output Real velocityNED[3] "North-east-down navigation velocity";

protected
  final constant String surfaceUnit=if useSI then "rad" else "deg";
end PartialFlightPlant;
