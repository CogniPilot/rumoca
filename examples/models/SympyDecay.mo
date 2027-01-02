model SympyDecay
  Real x(start=1);
  parameter Real k = 0.5;
equation
  der(x) = -k*x;
  annotation(Documentation(info="<html><p>The rate k is in inverse seconds. For a starting value of one, x equals exp(-k t) after t seconds. At the default rate, check for about 0.36788 at 2 s when comparing a simulation with generated equations.</p></html>"));
end SympyDecay;
