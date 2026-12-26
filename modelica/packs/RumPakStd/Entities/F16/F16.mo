within RumPakStd.Entities.F16;
// SPDX-License-Identifier: Apache-2.0
model F16 "One free MultiBodyLie rigid body with the Stevens-Lewis loads"
  import Quat=Rumoca.LieGroups.SO3.Quat;
  import Euler=Rumoca.LieGroups.SO3.EulerB321;
  import Mechanics=Rumoca.MultiBodyLie;
  extends PartialFlightPlant(final useSI=true,velocityNED(start=initialNavigation[4:6]));

  parameter Real initialNavigation[10]=cat(1,
    {initialState[10],initialState[11],-initialState[12]},
    Quat.rotate(Euler.to_Quat({initialState[6],initialState[5],initialState[4]}),
      initialState[1]*{cos(initialState[2])*cos(initialState[3]),sin(initialState[3]),
        sin(initialState[2])*cos(initialState[3])}),
    Euler.to_Quat({initialState[6],initialState[5],initialState[4]}))
    "Initial extended pose, north-east-down position and velocity followed by body-to-NED quaternion";

  output Real navigation[10] "SE_2(3) element ordered as {position, velocity, quaternion}";
  output Real bodyRates[3](start=initialState[7:9]) "Forward-right-down angular velocity";
  output Real actuatorState[4](start=initialState[13:16]) "Turbine power and realized aileron, elevator, and rudder";

protected
  final parameter Real mass=airframe.weight/airframe.gravity;
  final parameter Real inertia[1,6,6]={Mechanics.Math.spatialInertia(mass,zeros(3),
    [airframe.inertiaX,0,-airframe.inertiaXZ;
      0,airframe.inertiaY,0;
      -airframe.inertiaXZ,0,airframe.inertiaZ])};
  Real positionNED[3](start=initialNavigation[1:3]);
  Real q[4](start=Quat.normalize(initialNavigation[7:10]));
  Real attitude[4],rotation[3,3];
  Real euler[3],gravityBody[3],appliedWrench[6],velocityDerivative[6];
  Real speed,alpha,beta;

initial equation
  positionNED=initialNavigation[1:3];
  velocityNED=initialNavigation[4:6];
  q=Quat.normalize(initialNavigation[7:10]);
  bodyRates=initialState[7:9];
  actuatorState=initialState[13:16];

equation
  attitude=Quat.normalize(q);
  orientationNED=attitude;
  rotation=Quat.to_DCM(attitude);
  navigation=cat(1,positionNED,velocityNED,attitude);
  velocityBody=transpose(rotation)*velocityNED;
  der(positionNED)=velocityNED;
  der(q)=Quat.kinematics(q,bodyRates);
  der(bodyRates)=velocityDerivative[1:3];
  der(velocityNED)=rotation*(velocityDerivative[4:6]+cross(bodyRates,velocityBody));
  der(actuatorState)=Dynamics.actuatorRates(actuatorState,
    {throttle,aileronCommand,elevatorCommand,rudderCommand},airframe,actuatorAuthority);

  speed=sqrt(velocityBody*velocityBody);
  alpha=noEvent(if speed>0 then atan2(velocityBody[3],velocityBody[1]) else 0);
  beta=noEvent(if speed>0 then atan2(velocityBody[2],
    sqrt(velocityBody[1]^2+velocityBody[3]^2)) else 0);
  euler=Euler.from_Quat(attitude);
  state=cat(1,{speed,alpha,beta,euler[3],euler[2],euler[1]},bodyRates,
    {positionNED[1],positionNED[2],-positionNED[3]},actuatorState);
  appliedWrench=Dynamics.flightLoads(state,airframe,propulsionFraction,false,
    surfaceDamage,gearDeployment,flapDeployment,speedBrakeDeflection)+gearLoad;
  gravityBody=transpose(rotation)*{0,0,airframe.gravity};
  bodyForce=appliedWrench[1:3]+mass*gravityBody;
  bodyMoment=appliedWrench[4:6];
  velocityDerivative=Mechanics.ArticulatedBody.acceleration({0},zeros(0,3),
    zeros(0,3,3),zeros(0,3),zeros(0),cat(1,bodyRates,velocityBody),inertia,
    zeros(0),gravityBody,cat(1,appliedWrench[4:6],appliedWrench[1:3]));

  annotation(Documentation(info="<html><p>The aerodynamic model still returns the total body force and moment. MultiBodyLie integrates a free rigid body at the centre of mass. Position and velocity are north-east-down and the normalized quaternion rotates body vectors into that frame. The legacy state output uses Euler angles for comparison with the reference model. Euler angles are not integrated and do not enter gravity or the rigid-body equations.</p></html>"));
end F16;
