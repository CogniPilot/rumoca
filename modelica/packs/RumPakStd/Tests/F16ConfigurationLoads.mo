within RumPakStd.Tests;
model F16ConfigurationLoads "Check drag and lift increments separately at a common flight state"
  import F16=RumPakStd.Entities.F16;
  parameter F16.Dynamics.Airframe p(foot=F16.metresPerFoot,
    poundForce=F16.newtonsPerPoundForce,degree=F16.radiansPerDegree);
  parameter Real alpha=7*F16.radiansPerDegree;
  Real speed(start=110,fixed=true);
  Real state[16]={speed,alpha,0,0,0,0,0,0,0,0,0,0,0,0,0,0};
  Real clean[6]=F16.Dynamics.flightLoads(state,p);
  Real extended[6]=F16.Dynamics.flightLoads(state,p,gear=1);
  Real configured[6]=F16.Dynamics.flightLoads(state,p,gear=1,flap=1);
  Real qs=0.5*(2.377e-3*p.poundForce/p.foot^4)*speed^2*p.area;
  Real along[3]={cos(alpha),0,sin(alpha)};
  Real up[3]={sin(alpha),0,-cos(alpha)};
  Real gearDrag=(clean[1:3]-extended[1:3])*along;
  Real flapDrag=(extended[1:3]-configured[1:3])*along;
  Real flapLift=(configured[1:3]-extended[1:3])*up;
equation
  der(speed)=10;
  when terminal() then
    assert(abs(gearDrag/qs-0.018)<1e-8,"Gear alone must add drag along the flight path");
    assert(abs(flapDrag/qs-0.012)<1e-8,"Flaps must add drag independently of gear");
    assert(abs(flapLift/qs-0.12)<1e-8,"Flaps must add lift normal to the flight path");
  end when;
  annotation(experiment(StopTime=1,Interval=0.02));
end F16ConfigurationLoads;
