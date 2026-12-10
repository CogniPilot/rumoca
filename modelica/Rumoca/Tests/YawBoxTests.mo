within Rumoca.Tests;
model YawBoxTests "Plan-view separation of Collision box rows, axis-aligned and turned"
  import Rumoca.Collision.{yawBoxSeparation, yawBoxDeepest, yawBoxRotation};
  constant Real pi = Modelica.Constants.pi;
  constant Real tolerance = 1e-12;
  constant Real wall[7] = {0, 10, 0, 20, 1, 5, 0} "Wall from y = 9 to 11";
  Real d1, n1[2], d2, n2[2], d3, n3[2], d4, n4[2], toBox[3,3];
equation
  // A 4 m by 2 m box turned north (long side along y) centred at y = 7.5 reaches y = 9.5: 0.5 m in, push south.
  (d1, n1) = yawBoxSeparation({0, 7.5, 0, 2, 1, 1, pi/2}, wall);
  // The same box facing east (short side along y) centred at y = 8.5 reaches y = 9.5: 0.5 m in.
  (d2, n2) = yawBoxSeparation({0, 8.5, 0, 2, 1, 1, 0}, wall);
  // Facing east at y = 7 it reaches y = 8, 1 m clear: the overlap is -1.
  (d3, n3) = yawBoxSeparation({0, 7, 0, 2, 1, 1, 0}, wall);
  (d4, n4) = yawBoxDeepest({0, 7.5, 0, 2, 1, 1, pi/2}, {{50, 50, 0, 1, 1, 1, 0}, wall});
  toBox = yawBoxRotation({0, 0, 0, 1, 1, 1, pi/2});
  assert(abs(d1 - 0.5) < tolerance and max(abs(n1 - {0, -1})) < tolerance, "a turned box is pushed out along the wall normal");
  assert(abs(d2 - 0.5) < tolerance and max(abs(n2 - {0, -1})) < tolerance, "an axis-aligned box is pushed out along the wall normal");
  assert(abs(d3 + 1) < tolerance, "separate boxes have negative overlap");
  assert(abs(d4 - 0.5) < tolerance and max(abs(n4 - {0, -1})) < tolerance, "the deepest of several boxes decides, and a far box adds nothing");
  assert(max(abs(toBox[1, 1:2] - {0, 1})) < tolerance, "yaw pi/2 turns the box x axis from east to north");
end YawBoxTests;
