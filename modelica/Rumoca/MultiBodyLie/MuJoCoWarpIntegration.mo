// SPDX-License-Identifier: Apache-2.0
// Derived from MuJoCo Warp 4.1.0, Copyright 2025 The Newton Developers.
within Rumoca.MultiBodyLie;
package MuJoCoWarpIntegration "Quaternion propagation in MuJoCo Warp arithmetic order"
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function integrateQuaternion "Advance a scalar-first quaternion using local angular velocity"
    input Real q[4] "Scalar-first quaternion";
    input Real angularVelocity[3];
    input Real stepSize;
    output Real next[4];
  protected
    Real speed;
    Real axis[3];
    Real halfAngle;
    Real sine;
    Real increment[4];
    Real unit[4];
    Real product[4];
  algorithm
    speed := sqrt(fusedMultiplyAdd(angularVelocity[3], angularVelocity[3],
      fusedMultiplyAdd(angularVelocity[1], angularVelocity[1], angularVelocity[2]*angularVelocity[2])));
    axis := zeros(3);
    if speed > 0 then
      for i in 1:3 loop
        axis[i] := angularVelocity[i]/speed;
      end for;
    end if;
    halfAngle := (stepSize*speed)*0.5;
    sine := sin(halfAngle);
    increment := {cos(halfAngle), axis[1]*sine, axis[2]*sine, axis[3]*sine};
    unit := normalizeQuaternion(q);
    product := multiplyQuaternion(unit, increment);
    next := normalizeQuaternion(product);
  end integrateQuaternion;

protected
  function normalizeQuaternion "Normalize by one reciprocal of the fused norm"
    input Real q[4];
    output Real unit[4];
  protected
    Real squares;
    Real length;
  algorithm
    squares := fusedMultiplyAdd(q[1], q[1], q[2]*q[2]);
    squares := fusedMultiplyAdd(q[3], q[3], squares);
    squares := fusedMultiplyAdd(q[4], q[4], squares);
    length := sqrt(squares);
    unit := if length > 0 then q*(1/length) else {0, 0, 0, 1};
  end normalizeQuaternion;

  function multiplyQuaternion "Multiply scalar-first quaternions with explicit fusion"
    input Real a[4];
    input Real b[4];
    output Real product[4];
  algorithm
    product[1] := fusedMultiplyAdd(-a[4], b[4], fusedMultiplyAdd(-a[3], b[3],
      fusedMultiplyAdd(a[1], b[1], (-a[2])*b[2])));
    product[2] := fusedMultiplyAdd(-a[4], b[3], fusedMultiplyAdd(a[3], b[4],
      fusedMultiplyAdd(a[1], b[2], a[2]*b[1])));
    product[3] := fusedMultiplyAdd(a[4], b[2], fusedMultiplyAdd(a[3], b[1],
      fusedMultiplyAdd(a[1], b[3], (-a[2])*b[4])));
    product[4] := fusedMultiplyAdd(a[4], b[1], fusedMultiplyAdd(-a[3], b[2],
      fusedMultiplyAdd(a[1], b[4], a[2]*b[3])));
  end multiplyQuaternion;

  annotation(Documentation(info = "<html>
<p>The product and reduction order encodes the fused Float32 CUDA path
of MuJoCo Warp's quaternion integration. Select binary32 arithmetic
for this typed function when matching that execution path.</p>
<p>The quaternion vector layout is scalar-first. The zero-length quaternion
case follows the four-component fallback returned by Warp normalization.</p>
</html>"));
end MuJoCoWarpIntegration;
