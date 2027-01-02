model MixedRead
  Real x(start=1, fixed=true);
  output Real z;
  output Real d;
equation
  z + 0.01*z^3 = x + time;
  der(x) = -z/(1-time);
  d = 2*z;
end MixedRead;
