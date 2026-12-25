// A rotating inertia slides backward against Coulomb friction until it stops.
// The friction element follows Modelica.Mechanics.Rotational's PartialFriction
// and BearingFriction: start conditions judged under pre(mode), a locked
// branch, and the sliding branches of the path parameter sa. Each branch of
// J * a = T - tau is solved here by hand, so the model has no algebraic loop
// and every executor runs it. With the small inertia the sliding branches move
// sa past the opposite breakaway limit, so a judgement made from the
// coordinate solved under the previous pre(mode) starts forward and backward
// sliding in turn.
model FrictionStop
  parameter Real J = 0.01;
  parameter Real T = 0.5 "Applied torque, below the breakaway torque";
  parameter Real tau0_max = 1 "Breakaway friction torque";
  parameter Real tau0 = 1 "Sliding friction torque";
  constant Integer Forward = 1;
  constant Integer Stuck = 0;
  constant Integer Backward = -1;
  Real phi(start = 0, fixed = true);
  Real w(start = -1, fixed = true);
  Real a;
  Real tau "Friction torque";
  Real sa "Path parameter of the friction characteristic";
  Boolean startForward(start = false, fixed = true);
  Boolean startBackward(start = false, fixed = true);
  Boolean locked(start = false);
  Integer mode(start = Backward, fixed = true);
equation
  der(phi) = w;
  der(w) = a;
  startForward = pre(mode) == Stuck and (sa > tau0_max or pre(startForward) and sa > tau0);
  startBackward = pre(mode) == Stuck and (sa < -tau0_max or pre(startBackward) and sa < -tau0);
  locked = not (pre(mode) == Forward or startForward or pre(mode) == Backward or startBackward);
  tau = if locked then T else if startForward or not startBackward and pre(mode) == Forward then tau0 else -tau0;
  a = (T - tau) / J;
  sa = if locked then T else if startForward or not startBackward and pre(mode) == Forward then a + tau0_max else a - tau0_max;
  mode = if (pre(mode) == Forward or startForward) and w > 0 then Forward else if (pre(mode) == Backward or startBackward) and w < 0 then Backward else Stuck;
end FrictionStop;

// The applied torque exceeds the breakaway torque: the element must start
// forward at the very event where it stops.
model FrictionBreakaway
  extends FrictionStop(T = 2);
end FrictionBreakaway;
