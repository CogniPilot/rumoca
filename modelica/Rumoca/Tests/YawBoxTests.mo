within Rumoca.Tests;
model YawBoxTests "Plan-view separation of Collision box rows, axis-aligned and turned"
  import Rumoca.Collision.{yawBoxSeparation, yawBoxDeepest, yawBoxRotation};
  constant Real pi = Modelica.Constants.pi;
  constant Real tolerance = 1e-12;
  constant Real wall[7] = {0, 10, 0, 20, 1, 5, 0} "Wall from y = 9 to 11";
  Real above, aboveNormal[2], beside, besideNormal[2], touching, touchingNormal[2];
  Real d1, n1[2], d2, n2[2], d3, n3[2], d4, n4[2], d5, n5[2], d6, n6[2], d7, n7[2], d8, n8[2], d9, n9[2], d10, n10[2], d11, n11[2], d12, n12[2], d13, n13[2], d14, n14[2], toBox[3,3];
equation
  // A 4 m by 2 m box turned north (long side along y) centred at y = 7.5 reaches y = 9.5: 0.5 m in, push south.
  (d1, n1) = yawBoxSeparation({0, 7.5, 0, 2, 1, 1, pi/2}, wall);
  // The same box facing east (short side along y) centred at y = 8.5 reaches y = 9.5: 0.5 m in.
  (d2, n2) = yawBoxSeparation({0, 8.5, 0, 2, 1, 1, 0}, wall);
  // Facing east at y = 7 it reaches y = 8, 1 m clear: the overlap is -1.
  (d3, n3) = yawBoxSeparation({0, 7, 0, 2, 1, 1, 0}, wall);
  (d4, n4) = yawBoxDeepest({0, 7.5, 0, 2, 1, 1, pi/2}, {{50, 50, 0, 1, 1, 1, 0}, wall});
  // A row of zero extent is no box, even with the moving box right over it; a row with only one extent is none either.
  (d5, n5) = yawBoxSeparation({0, 0, 0, 2, 1, 1, 0}, zeros(7));
  (d6, n6) = yawBoxDeepest({0, 0, 0, 2, 1, 1, 0}, {zeros(7), {0, 0, 0, 3, 0, 1, 0}});
  // Two moving 4 m by 2 m boxes facing east. Lined up 1 m apart along x: y cannot decide, x does (3 m, toward -x).
  (d7, n7) = yawBoxSeparation({-0.5, 0, 0, 2, 1, 1, 0}, {0.5, 0, 0, 2, 1, 1, 0}, -1);
  // Against a fixed box the same pair is pushed out the short way, along y.
  (d8, n8) = yawBoxSeparation({-0.5, 0, 0, 2, 1, 1, 0}, {0.5, 0, 0, 2, 1, 1, 0});
  // Centred on each other: the first backs out along its length and the second goes forward, 4 m apart in all.
  (d9, n9) = yawBoxSeparation({0, 0, 0, 2, 1, 1, 0}, {0, 0, 0, 2, 1, 1, 0}, -1);
  (d10, n10) = yawBoxSeparation({0, 0, 0, 2, 1, 1, 0}, {0, 0, 0, 2, 1, 1, 0}, 1);
  // Centred and facing each other (the second turned by pi): both still part along the first one's length.
  (d11, n11) = yawBoxSeparation({0, 0, 0, 2, 1, 1, 0}, {0, 0, 0, 2, 1, 1, pi}, -1);
  (d12, n12) = yawBoxSeparation({0, 0, 0, 2, 1, 1, pi}, {0, 0, 0, 2, 1, 1, 0}, 1);
  // Centred and at right angles: along the first one's length, 2 m of its half length and 1 m of the other's half width.
  (d13, n13) = yawBoxSeparation({0, 0, 0, 2, 1, 1, 0}, {0, 0, 0, 2, 1, 1, pi/2}, -1);
  (d14, n14) = yawBoxSeparation({0, 0, 0, 2, 1, 1, pi/2}, {0, 0, 0, 2, 1, 1, 0}, 1);
  (above, aboveNormal) = yawBoxDeepest({0, 7.5, 7, 2, 1, 1, pi/2}, {wall}, checkHeight=true);
  (beside, besideNormal) = yawBoxDeepest({0, 7.5, 4.5, 2, 1, 1, pi/2}, {wall}, checkHeight=true);
  (touching, touchingNormal) = yawBoxDeepest({0, 7.5, 6, 2, 1, 1, pi/2}, {wall}, checkHeight=true);
  assert(above == 0 and touching == 0 and max(abs(aboveNormal))+max(abs(touchingNormal)) == 0,
    "A wall below the chassis, even when it touches the chassis floor, does not block it horizontally");
  assert(abs(beside - .5) < tolerance and max(abs(besideNormal - {0,-1})) < tolerance,
    "A wall that reaches into the moving box's height still stops the box");
  toBox = yawBoxRotation({0, 0, 0, 1, 1, 1, pi/2});
  assert(abs(d1 - 0.5) < tolerance and max(abs(n1 - {0, -1})) < tolerance, "a turned box is pushed out along the wall normal");
  assert(abs(d2 - 0.5) < tolerance and max(abs(n2 - {0, -1})) < tolerance, "an axis-aligned box is pushed out along the wall normal");
  assert(abs(d3 + 1) < tolerance, "separate boxes have negative overlap");
  assert(abs(d4 - 0.5) < tolerance and max(abs(n4 - {0, -1})) < tolerance, "the deepest of several boxes decides, and a far box adds nothing");
  assert(d5 == 0 and d6 == 0, "a row of zero extent overlaps nothing");
  assert(abs(d7 - 3) < tolerance and max(abs(n7 - {-1, 0})) < tolerance, "two moving boxes part along the axis their centres differ on");
  assert(abs(d8 - 2) < tolerance and max(abs(n8 - {0, 1})) < tolerance, "a moving box leaves a fixed one the short way");
  assert(abs(d9 - 4) < tolerance and max(abs(n9 - {-1, 0})) < tolerance and abs(d10 - 4) < tolerance and max(abs(n10 - {1, 0})) < tolerance,
    "two moving boxes centred on each other part by their order, along their length");
  assert(abs(d11 - 4) < tolerance and abs(d12 - 4) < tolerance and max(abs(n11 - {-1, 0})) < tolerance and max(abs(n11 + n12)) < tolerance,
    "facing each other they leave in opposite directions, by the same depth");
  assert(abs(d13 - 3) < tolerance and abs(d14 - 3) < tolerance and max(abs(n13 - {-1, 0})) < tolerance and max(abs(n13 + n14)) < tolerance,
    "at right angles they leave in opposite directions, by the same depth");
  assert(max(abs(toBox[1, 1:2] - {0, 1})) < tolerance, "yaw pi/2 turns the box x axis from east to north");
end YawBoxTests;
