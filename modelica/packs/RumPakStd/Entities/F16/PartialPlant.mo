within RumPakStd.Entities.F16;
partial model PartialPlant "Six-degree-of-freedom aircraft and actuator plant"
  extends PartialFlightPlant;
  parameter Boolean useBodyVelocity=false "Integrate Cartesian velocity for motion through zero airspeed"
    annotation(Evaluate=true);

protected
  Real flightLoad[6]=Dynamics.flightLoads(state,airframe,propulsionFraction,true,
    surfaceDamage,gearDeployment,flapDeployment,speedBrakeDeflection);
  Real load[6]=if useBodyVelocity then flightLoad+gearLoad else flightLoad;
  Real bodyState[13];
  Real alpha,beta,speed;
  Real bodyDerivative[16];
initial equation
  if useBodyVelocity then
    velocityBody=initialState[1]*{cos(initialState[2])*cos(initialState[3]),
      sin(initialState[3]),sin(initialState[2])*cos(initialState[3])};
    bodyState=initialState[4:16];
  else
    state=initialState;
  end if;
equation
  orientationNED=Rumoca.LieGroups.SO3.EulerB321.to_Quat({state[6],state[5],state[4]});
  velocityNED=Rumoca.LieGroups.SO3.Quat.rotate(orientationNED,velocityBody);
  bodyForce=load[1:3];
  bodyMoment=load[4:6];
  if useBodyVelocity then
    speed=sqrt(velocityBody*velocityBody);
    alpha=if speed>0 then atan2(velocityBody[3],velocityBody[1]) else 0;
    beta=if speed>0 then atan2(velocityBody[2],
      sqrt(velocityBody[1]^2+velocityBody[3]^2)) else 0;
    state=cat(1,{speed,alpha,beta},bodyState);
    bodyDerivative=Dynamics.bodyRates(state,velocityBody,
      {throttle,aileronCommand,elevatorCommand,rudderCommand},load,airframe,actuatorAuthority);
    der(velocityBody)=bodyDerivative[1:3];
    der(bodyState)=bodyDerivative[4:16];
  else
    speed=state[1];
    alpha=state[2];
    beta=state[3];
    bodyState=state[4:16];
    velocityBody=state[1]*{cos(state[2])*cos(state[3]),sin(state[3]),sin(state[2])*cos(state[3])};
    bodyDerivative=zeros(16);
    der(state)=Dynamics.rates(state,{throttle,aileronCommand,elevatorCommand,rudderCommand},load,airframe,actuatorAuthority);
  end if;
end PartialPlant;
