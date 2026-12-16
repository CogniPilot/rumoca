// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package Quaternion "Scalar-first quaternion arithmetic for the native CPU reference"
  constant Real minimumNorm = 1e-15 "MuJoCo's normalization threshold";

  function normalize "Normalize using the native pairwise norm and near-unit shortcut"
    input Real q[4];
    output Real unitQuaternion[4];
  protected
    Real length;
  algorithm
    length := sqrt((q[1]*q[1] + q[2]*q[2]) + (q[3]*q[3] + q[4]*q[4]));
    if length < minimumNorm then
      unitQuaternion := {1, 0, 0, 0};
    elseif abs(length - 1) > minimumNorm then
      unitQuaternion := q*(1/length);
    else
      unitQuaternion := q;
    end if;
  end normalize;

  function compose "Multiply scalar-first quaternions in pairs"
    input Real left[4];
    input Real right[4];
    output Real q[4];
  algorithm
    q[1] := (left[1]*right[1] - left[2]*right[2]) + (-left[3]*right[3] - left[4]*right[4]);
    q[2] := (left[1]*right[2] + left[2]*right[1]) + (left[3]*right[4] - left[4]*right[3]);
    q[3] := (left[1]*right[3] - left[2]*right[4]) + (left[3]*right[1] + left[4]*right[2]);
    q[4] := (left[1]*right[4] + left[2]*right[3]) + (-left[3]*right[2] + left[4]*right[1]);
  end compose;

  function axisAngle "Form a unit rotation about the supplied unit axis"
    input Real axis[3];
    input Real angle(unit = "rad");
    output Real q[4];
  algorithm
    if angle == 0 then
      q := {1, 0, 0, 0};
    else
      q[1] := cos(0.5*angle);
      q[2:4] := axis*sin(0.5*angle);
    end if;
  end axisAngle;

  function rotate "Apply a quaternion using the native cross-product expansion"
    input Real q[4];
    input Real v[3];
    output Real rotated[3];
  protected
    Real t[3];
  algorithm
    t := {q[1]*v[1] + q[3]*v[3] - q[4]*v[2],
      q[1]*v[2] + q[4]*v[1] - q[2]*v[3],
      q[1]*v[3] + q[2]*v[2] - q[3]*v[1]};
    rotated := v + 2*{q[3]*t[3] - q[4]*t[2],
      q[4]*t[1] - q[2]*t[3], q[2]*t[2] - q[3]*t[1]};
  end rotate;

  function rotationMatrix "Form the local-to-world matrix in native operation order"
    input Real q[4];
    output Real rotation[3, 3];
  protected
    Real square[4];
    Real evenDifference;
    Real oddDifference;
  algorithm
    square := q .* q;
    evenDifference := square[1] - square[3];
    oddDifference := square[2] - square[4];
    rotation := [evenDifference + oddDifference, 2*(q[2]*q[3] - q[1]*q[4]), 2*(q[2]*q[4] + q[1]*q[3]);
      2*(q[2]*q[3] + q[1]*q[4]), (square[1] + square[3]) - (square[2] + square[4]), 2*(q[3]*q[4] - q[1]*q[2]);
      2*(q[2]*q[4] - q[1]*q[3]), 2*(q[3]*q[4] + q[1]*q[2]), evenDifference - oddDifference];
  end rotationMatrix;

  annotation(Documentation(info = "<html>
<p>Preserves the native quaternion arithmetic of
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_inline.h\">MuJoCo 4.1.0</a>.
Rotations use scalar-first quaternions. Matrix diagonals and quaternion
products preserve the pairing of separately rounded products.</p>
</html>"));
end Quaternion;
