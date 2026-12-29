// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model BodyOrientationTests "Right increments, world axes, sign invariance and invalid domains"
  import O = Rumoca.DifferentialEquations.BodyOrientation;
  function check
    input Real tol;
    output Boolean ok[4];
  protected
    constant Real c = sqrt(0.5);
    constant Real pi = 3.141592653589793;
    constant Real half[4] = {0,1,0,0};
    constant Real startQ[4] = {c,c,0,0};
    constant Real identity[4] = {1,0,0,0};
    constant Real omega[3] = {0.3,-0.4,0.5};
    Real q[4], turn[4], still[4], a[4], b[4], retained[4], refused[4];
    Real z[3], x[3], rotated[3], va[3], vb[3];
    Boolean advanced, turnedZ, turnedX, halfTurn, rested, rotatedHalf;
    Boolean plusStep, minusStep, plusVector, minusVector, badRadius, badStep;
  algorithm
    (q,advanced) := O.advance(startQ,{0,0,pi/2},1);
    (z,turnedZ) := O.bodyVectorToWorld(startQ,{0,0,1});
    (x,turnedX) := O.bodyVectorToWorld(q,{1,0,0});
    ok[1] := advanced and turnedZ and turnedX and max(abs(q-{0.5,0.5,-0.5,0.5})) < tol and
      max(abs(z-{0,-1,0})) < tol and max(abs(x-{0,0,1})) < tol;
    (turn,halfTurn) := O.advance(identity,{0,0,pi},1);
    (still,rested) := O.advance(identity,zeros(3),0.005);
    ok[2] := halfTurn and rested and max(abs(turn-{0,0,0,1})) < tol and
      max(abs(still-identity)) < tol;
    (rotated,rotatedHalf) := O.bodyVectorToWorld(half,{1,2,3});
    (a,plusStep) := O.advance(half,omega,0.005);
    (b,minusStep) := O.advance(-half,omega,0.005);
    (va,plusVector) := O.bodyVectorToWorld(a,{1,2,3});
    (vb,minusVector) := O.bodyVectorToWorld(b,{1,2,3});
    ok[3] := rotatedHalf and plusStep and minusStep and plusVector and minusVector and
      max(abs(rotated-{1,-2,-3})) < tol and max(abs(a+b)) < tol and max(abs(va-vb)) < tol;
    (retained,badRadius) := O.advance(2*identity,omega,1);
    (refused,badStep) := O.advance(identity,omega,0);
    ok[4] := not O.unit(zeros(4)) and not O.unit((1+1e-8)*identity) and
      not badRadius and not badStep and max(abs(retained-2*identity)) < tol and
      max(abs(refused-identity)) < tol;
  end check;

  Boolean valid[4] = check(2e-14);
equation
  assert(valid[1], "The updated body increment must multiply the original rotation on the right");
  assert(valid[2], "Exponential integration of half and zero turns");
  assert(valid[3], "Opposite signs must represent the same rotation");
  assert(valid[4], "Refuse a bad radius or step and preserve the input");
end BodyOrientationTests;
