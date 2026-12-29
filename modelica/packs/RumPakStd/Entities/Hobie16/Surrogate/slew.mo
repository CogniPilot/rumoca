within RumPakStd.Entities.Hobie16.Surrogate;
function slew "Rate-limited first order motion with a possible transition during a step"
  input Real x,target,limit,tau;
  output Real y;
protected
  Real d,ramp;
algorithm
  d:=target-x;
  ramp:=max(0,min(dt,abs(d)/limit-tau));
  y:=target-(d-sign(d)*limit*ramp)*exp((ramp-dt)/tau);
end slew;
