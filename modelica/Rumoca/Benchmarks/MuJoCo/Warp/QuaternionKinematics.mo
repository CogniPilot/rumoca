// SPDX-License-Identifier: Apache-2.0
// Portions Copyright 2025 The Newton Developers
within Rumoca.Benchmarks.MuJoCo.Warp;
package QuaternionKinematics "Kinematics of a free root with one revolute joint per child"
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function treePose "Evaluate body and joint frames in parent-first order"
    input Integer parent[:] "Parent of each body, starting with zero for the free root";
    input Real mountPosition[size(parent, 1) - 1, 3](each unit = "m");
    input Real mountOrientation[size(parent, 1) - 1, 4] "Scalar-first mount quaternions";
    input Real hingePosition[size(parent, 1) - 1, 3](each unit = "m") "Joint anchors in the child mount frame";
    input Real hingeAxis[size(parent, 1) - 1, 3] "Unit joint axes in the child mount frame";
    input Real angle[size(parent, 1) - 1](each unit = "rad");
    input Real referenceAngle[size(parent, 1) - 1](each unit = "rad");
    input Real rootPosition[3](each unit = "m");
    input Real rootOrientation[4] "Scalar-first root quaternion";
    output Real position[size(parent, 1), 3](each unit = "m") "World positions of the body origins";
    output Real orientation[size(parent, 1), 4] "Scalar-first world orientations";
    output Real anchor[size(parent, 1) - 1, 3](each unit = "m") "World joint anchors";
    output Real axis[size(parent, 1) - 1, 3] "World joint axes";
  protected
    Integer child;
    Integer ancestor;
    Real mount[4];
    Real rotated[4];
    Real halfAngle(unit = "rad");
  algorithm
    assert(size(parent, 1) >= 1, "Expected one free root");
    assert(parent[1] == 0, "The first body must be the free root");
    position := zeros(size(parent, 1), 3);
    orientation := zeros(size(parent, 1), 4);
    position[1, :] := rootPosition;
    orientation[1, :] := normalize(rootOrientation);
    for joint in 1:size(parent, 1) - 1 loop
      child := joint + 1;
      ancestor := parent[child];
      assert(ancestor >= 1 and ancestor < child, "Each parent must precede its child");
      position[child, :] := rotate(orientation[ancestor, :], mountPosition[joint, :])
        + position[ancestor, :];
      mount := compose(orientation[ancestor, :], mountOrientation[joint, :]);
      anchor[joint, :] := rotate(mount, hingePosition[joint, :]) + position[child, :];
      axis[joint, :] := rotate(mount, hingeAxis[joint, :]);
      halfAngle := (angle[joint] - referenceAngle[joint]) * 0.5;
      rotated := compose(mount, cat(1, {cos(halfAngle)}, hingeAxis[joint, :] * sin(halfAngle)));
      position[child, :] := anchor[joint, :] - rotate(rotated, hingePosition[joint, :]);
      orientation[child, :] := normalize(rotated);
    end for;
    annotation(Documentation(info = "<html>
<p>The first body has one free joint. Each remaining body has one hinge,
with an optional offset between the body origin and the hinge anchor.
Body orientations map local vectors into world coordinates.</p>
<p>The operations follow the free and hinge branches of
<a href=\"https://github.com/google-deepmind/mujoco_warp/blob/v4.1.0/mujoco_warp/_src/smooth.py\">MuJoCo Warp 4.1.0 kinematics</a>.
The inherited quaternion operation order is retained for floating-point
comparison with that implementation.</p>
</html>"));
  end treePose;

  function rotationMatrix "Convert a scalar-first quaternion in Warp CUDA operation order"
    input Real orientation[4];
    output Real rotation[3, 3];
  protected
    Real w;
    Real x;
    Real y;
    Real z;
    Real wx;
    Real wy;
    Real wz;
    Real wMinusX;
  algorithm
    w := orientation[1];
    x := orientation[2];
    y := orientation[3];
    z := orientation[4];
    wx := w*x;
    wy := w*y;
    wz := w*z;
    wMinusX := fusedMultiplyAdd(w, w, -x*x);
    rotation[1, 1] := fusedMultiplyAdd(-z, z, fusedMultiplyAdd(-y, y, fusedMultiplyAdd(w, w, x*x)));
    rotation[1, 2] := 2*fusedMultiplyAdd(x, y, -wz);
    rotation[1, 3] := 2*fusedMultiplyAdd(x, z, wy);
    rotation[2, 1] := 2*fusedMultiplyAdd(x, y, wz);
    rotation[2, 2] := fusedMultiplyAdd(-z, z, fusedMultiplyAdd(y, y, wMinusX));
    rotation[2, 3] := 2*fusedMultiplyAdd(y, z, -wx);
    rotation[3, 1] := 2*fusedMultiplyAdd(x, z, -wy);
    rotation[3, 2] := 2*fusedMultiplyAdd(y, z, wx);
    rotation[3, 3] := fusedMultiplyAdd(z, z, fusedMultiplyAdd(-y, y, wMinusX));
  end rotationMatrix;

protected
  function compose "Compose two scalar-first quaternions in the reference operation order"
    input Real left[4];
    input Real right[4];
    output Real result[4];
  algorithm
    result[1] := left[1]*right[1] - left[2]*right[2] - left[3]*right[3] - left[4]*right[4];
    result[2] := left[1]*right[2] + left[2]*right[1] + left[3]*right[4] - left[4]*right[3];
    result[3] := left[1]*right[3] - left[2]*right[4] + left[3]*right[1] + left[4]*right[2];
    result[4] := left[1]*right[4] + left[2]*right[3] - left[3]*right[2] + left[4]*right[1];
  end compose;

  function normalize "Normalize with one reciprocal and the reference zero-length rule"
    input Real orientation[4];
    output Real unitOrientation[4];
  protected
    Real length;
  algorithm
    length := sqrt(orientation[1]*orientation[1] + orientation[2]*orientation[2]
      + orientation[3]*orientation[3] + orientation[4]*orientation[4]);
    unitOrientation := if length > 0 then orientation * (1/length) else {0, 0, 0, 1};
  end normalize;

  function rotate "Apply the reference quaternion-vector formula"
    input Real orientation[4];
    input Real vector[3];
    output Real rotated[3];
  protected
    Real scalar;
    Real imaginary[3];
    Real squaredLength;
    Real projection;
  algorithm
    scalar := orientation[1];
    imaginary := orientation[2:4];
    squaredLength := imaginary[1]*imaginary[1] + imaginary[2]*imaginary[2] + imaginary[3]*imaginary[3];
    projection := imaginary[1]*vector[1] + imaginary[2]*vector[2] + imaginary[3]*vector[3];
    rotated := 2 * (projection * imaginary) + (scalar*scalar - squaredLength) * vector;
    rotated := rotated + (2*scalar) * cross(imaginary, vector);
  end rotate;
end QuaternionKinematics;
