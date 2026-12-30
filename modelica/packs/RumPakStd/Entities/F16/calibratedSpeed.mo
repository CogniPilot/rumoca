within RumPakStd.Entities.F16;
function calibratedSpeed "Ideal pitot airspeed for the simulated atmosphere"
  input Real mach;
  input Real altitude(unit="m");
  output Real speed(unit="m/s");
protected
  constant Real a0(unit="m/s")=340.294;
  constant Real sonic=1.2^3.5;
  Real m2;
  Real delta;
  Real pressure;
  Real ratio;
  Real s;
  Real estimate;
algorithm
  m2:=max(0,mach)^2;
  delta:=if altitude<=11000 then (1-0.0065*altitude/288.15)^5.25588
         else 0.223361*exp((11000-altitude)/6341.62);
  // Isentropic below Mach 1, Rayleigh pitot relation across a normal shock above.
  pressure:=if m2<=1 then (1+0.2*m2)^3.5 else (1.2*m2)^3.5/((7*m2-1)/6)^2.5;
  ratio:=1+delta*(pressure-1);
  if ratio<=sonic then
    s:=5*(ratio^(2/7)-1);
  else
    // Invert the same pressure law at sea level in squared Mach space.
    s:=ratio/1.28756;
    for i in 1:3 loop
      estimate:=(1.2*s)^3.5/((7*s-1)/6)^2.5;
      s:=s-(estimate-ratio)*s*(7*s-1)/(estimate*(7*s-3.5));
    end for;
  end if;
  speed:=a0*sqrt(max(0,s));
end calibratedSpeed;
