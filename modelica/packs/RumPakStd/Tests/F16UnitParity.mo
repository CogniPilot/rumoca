within RumPakStd.Tests;
model F16UnitParity "Compare English and SI flight under identical commands"
  import RumPakStd.Entities.F16;
  parameter Real englishStart[16]=
    {540,0.041,-0.013,0.08,0.052,0.23,0.02,-0.012,0.01,1000,-500,10000,43,0.3,-1.2,-0.4};
  final parameter Real stateScale[16]={
    F16.metresPerFoot,1,1,1,1,1,1,1,1,F16.metresPerFoot,F16.metresPerFoot,F16.metresPerFoot,1,
    F16.radiansPerDegree,F16.radiansPerDegree,F16.radiansPerDegree};
  F16.English english(initialState=englishStart);
  F16.SI metric(initialState=englishStart.*stateScale);
  Real controls[4];
  output Real positionError_m;
  output Real stateRelativeError;
  output Real forceRelativeError;
  output Real momentRelativeError;
equation
  controls={
    0.60+0.06*sin(time),
    2.0*sin(0.7*time),
    -1.2+0.8*sin(1.2*time),
    0.6*sin(0.9*time)};
  english.throttle=controls[1];
  english.aileronCommand=controls[2];
  english.elevatorCommand=controls[3];
  english.rudderCommand=controls[4];
  metric.throttle=controls[1];
  metric.aileronCommand=F16.radiansPerDegree*controls[2];
  metric.elevatorCommand=F16.radiansPerDegree*controls[3];
  metric.rudderCommand=F16.radiansPerDegree*controls[4];

  positionError_m=max(abs(metric.state[10:12]-F16.metresPerFoot*english.state[10:12]));
  stateRelativeError=max(abs(metric.state-english.state.*stateScale)./(ones(16)+abs(metric.state)));
  forceRelativeError=max(abs(metric.bodyForce-F16.newtonsPerPoundForce*english.bodyForce))
    /(1+max(abs(metric.bodyForce)));
  momentRelativeError=max(abs(metric.bodyMoment-F16.newtonsPerPoundForce*F16.metresPerFoot*english.bodyMoment))
    /(1+max(abs(metric.bodyMoment)));

  when sample(0,0.05) then
    assert(positionError_m<1e-3,"English and SI F-16 position differs");
    assert(stateRelativeError<1e-5,"English and SI F-16 state differs");
    assert(forceRelativeError<1e-5 and momentRelativeError<1e-5,"English and SI F-16 body loads differ");
  end when;

  annotation(experiment(StartTime=0,StopTime=12,Tolerance=1e-9,Interval=0.01));
end F16UnitParity;
