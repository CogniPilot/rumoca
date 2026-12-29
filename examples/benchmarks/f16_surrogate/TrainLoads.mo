partial model SampleLoads "Sample aerodynamic loads alone for the game surrogate"
  import Air = RumPakStd.Entities.F16;
  constant Boolean reduced;
  input Real x[16] "SI flight state";
  output Real load[6]=Air.Dynamics.flightLoads(x,Air.Dynamics.Airframe(
    foot=Air.metresPerFoot,poundForce=Air.newtonsPerPoundForce,degree=Air.radiansPerDegree,
    windmillingDragCoefficient=0,engineMomentum=0),0,false,{0,0,0,0,0},0,0,0,reduced);
end SampleLoads;

model TrainLoads
  extends SampleLoads(reduced=false);
end TrainLoads;

model CheckLoads
  extends SampleLoads(reduced=true);
end CheckLoads;
