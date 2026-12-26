within RumPakStd.Tests;
model F16LieParity "Compare the F-16 flight plants and exercise a jam and vertical attitude"
  import F16=RumPakStd.Entities.F16;
  parameter Real start[16]={152,0.043,0.012,-0.15,0.07,0.4,0.12,0.04,-0.033,
    500,300,2400,9,0,-0.015,0};
  Real authority[3]={1,if time<1 then 1 else 0,1};
  Real throttle=0.13+0.015*sin(time);
  Real aileron=0.016*sin(0.7*time);
  Real elevator=-0.015+0.01*sin(0.8*time);
  Real rudder=0.009*sin(0.5*time);
  F16.F16Euler euler(useBodyVelocity=true,initialState=start,throttle=throttle,
    aileronCommand=aileron,elevatorCommand=elevator,rudderCommand=rudder,actuatorAuthority=authority);
  F16.F16 lie(initialState=start,throttle=throttle,aileronCommand=aileron,
    elevatorCommand=elevator,rudderCommand=rudder,actuatorAuthority=authority);
  F16.F16 vertical(initialState={70,0,0,0,Modelica.Constants.pi/2,0,0,0.3,0,
    0,0,5000,0,0,0,0},throttle=0.2,aileronCommand=0,elevatorCommand=0,rudderCommand=0);
  parameter Real delta[16]=0.0001*{i for i in 1:16};
  Real lieState[17]=cat(1,lie.navigation,lie.bodyRates,lie.actuatorState);
  Real tangentError[16]=F16.LieState.difference(lieState,F16.LieState.retract(lieState,delta))-delta;
  discrete Real jamAngle(start=start[15],fixed=true);
equation
  when time>=1 then
    jamAngle=lie.state[15];
  end when;
  assert(noEvent(max(abs(lie.state-euler.state))<2e-5),"F-16 trajectories disagree in the common Euler output chart");
  assert(noEvent(max(abs(lie.bodyForce-euler.bodyForce))<0.05),"F-16 body forces disagree");
  assert(noEvent(max(abs(lie.bodyMoment-euler.bodyMoment))<0.05),"F-16 body moments disagree");
  assert(noEvent(max(abs(tangentError))<1e-9),"SE_2(3) tangent round trip failed");
  assert(noEvent(abs(vertical.navigation[7:10]*vertical.navigation[7:10]-1)<1e-10),"Vertical attitude lost its unit norm");
  assert(noEvent(time<1.01 or abs(lie.state[15]-jamAngle)<1e-8),"Jammed elevator did not hold position");
  annotation(experiment(StopTime=3,Interval=0.025,Tolerance=1e-9));
end F16LieParity;
