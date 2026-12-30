model StandIn "A state that decays toward an input, with an array output"
  input Real u = 0 "Level the state decays toward";
  output Real x(start = 1, fixed = true) "Decaying state";
  output Real xs[8] = {k * x for k in 1:8} "Multiples of the state";
equation
  der(x) = -x + u;
end StandIn;
