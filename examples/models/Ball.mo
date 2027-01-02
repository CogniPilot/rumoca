model Ball
  Real x(start=10);
  Real v(start=1);
  parameter Real g = 9.81;
equation
  der(x) = v;
  der(v) = -g;
  when x < 0 then
    // Use the incoming velocity before the impact changes its sign.
    reinit(v, -0.8*pre(v));
  end when;
  annotation(Documentation(info="<html><p>Height x is in metres and velocity v is positive upward in metres per second. With the given start values and gravity of 9.81 m/s², the first bounce occurs near 1.533 s. Each impact reverses velocity and retains 80% of its magnitude.</p></html>"));
end Ball;
