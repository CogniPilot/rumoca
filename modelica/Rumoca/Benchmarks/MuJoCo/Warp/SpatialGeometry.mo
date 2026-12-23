// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo Warp 4.1.0, Copyright 2025 The Newton Developers.
within Rumoca.Benchmarks.MuJoCo.Warp;
package SpatialGeometry "Spatial inertias and motion axes at the root subtree centers"
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function ancestorAxes "Mark which motion axes reach each body"
    input Integer parent[:] "Body 1 is the world, each child follows its parent";
    input Integer axisBody[:];
    output Boolean affects[size(parent, 1), size(axisBody, 1)];
  algorithm
    affects := fill(false, size(parent, 1), size(axisBody, 1));
    for body in 2:size(parent, 1) loop
      for axis in 1:size(axisBody, 1) loop
        affects[body, axis] := axisBody[axis] == body or affects[parent[body], axis];
      end for;
    end for;
  end ancestorAxes;

  function subtreeCenters "Sum mass-weighted positions in Warp body order"
    input Real inertialPosition[:, 3] "World positions of the body centers of mass";
    input Real mass[size(inertialPosition, 1)];
    input Real subtreeMass[size(mass, 1)];
    input Integer subtreeSize[size(mass, 1)] "Cardinality including the subtree root";
    output Real center[size(mass, 1), 3];
  protected
    Integer nBody = size(mass, 1);
    Integer member;
    Integer root;
    Real moment[3];
  algorithm
    assert(nBody >= 1, "The world body is required");
    center := zeros(nBody, 3);
    for body in 2:nBody loop
      moment := zeros(3);
      for offset in 0:nBody - 1 loop
        if offset >= subtreeSize[body] then
          break;
        end if;
        member := body + offset;
        for component in 1:3 loop
          moment[component] := fusedMultiplyAdd(inertialPosition[member, component],
            mass[member], moment[component]);
        end for;
      end for;
      center[body, :] := centerFromMoment(moment, subtreeMass[body], inertialPosition[body, :]);
    end for;

    moment := inertialPosition[1, :] * mass[1];
    root := 2;
    for tree in 2:nBody loop
      if root > nBody then
        break;
      end if;
      for component in 1:3 loop
        moment[component] := fusedMultiplyAdd(center[root, component], subtreeMass[root], moment[component]);
      end for;
      root := root + subtreeSize[root];
    end for;
    center[1, :] := centerFromMoment(moment, subtreeMass[1], inertialPosition[1, :]);
  end subtreeCenters;

  function bodyInertias "Rotate and translate each principal inertia to the root center"
    input Real inertialPosition[:, 3];
    input Real inertialOrientation[size(inertialPosition, 1), 4] "Scalar-first world quaternions";
    input Real mass[size(inertialPosition, 1)];
    input Real principal[size(mass, 1), 3];
    input Real center[size(mass, 1), 3];
    input Integer bodyRoot[size(mass, 1)] "One-based root of the body's kinematic tree";
    output Real inertia[size(mass, 1), 10] "Diagonal, off-diagonal, first moments and mass";
  algorithm
    for body in 1:size(mass, 1) loop
      inertia[body, :] := bodyInertia(inertialPosition[body, :], inertialOrientation[body, :],
        mass[body], principal[body, :], center[bodyRoot[body], :]);
    end for;
  end bodyInertias;

  function bodyInertia "Express one principal inertia at its root center"
    input Real position[3], orientation[4];
    input Real mass;
    input Real principal[3], rootCenter[3];
    output Real inertia[10];
  algorithm
    inertia := shiftInertia(mass, principal, QuaternionKinematics.rotationMatrix(orientation),
      position - rootCenter);
  end bodyInertia;

  function motionAxes "Express joint motion at the root center"
    input Real bodyOrientation[:, 4] "Scalar-first world quaternions";
    input Real jointAnchor[:, 3];
    input Real jointAxis[size(jointAnchor, 1), 3];
    input Real center[size(bodyOrientation, 1), 3];
    input Integer bodyRoot[size(bodyOrientation, 1)];
    input Integer jointBody[size(jointAnchor, 1)];
    input Integer jointKind[size(jointAnchor, 1)] "Free, ball, slide and hinge are 0 through 3";
    input Integer firstAxis[size(jointAnchor, 1)] "One-based first axis of each joint";
    input Integer nAxis "Number of generalized velocity components";
    output Real axes[nAxis, 6] "Angular components followed by linear components";
  protected
    Integer body;
    Integer first;
    Integer angularStart;
    Integer kind;
    Real offset[3];
    Real rotationAxes[3, 6];
  algorithm
    axes := zeros(nAxis, 6);
    for joint in 1:size(jointAnchor, 1) loop
      body := jointBody[joint];
      first := firstAxis[joint];
      kind := jointKind[joint];
      offset := center[bodyRoot[body], :] - jointAnchor[joint, :];
      if kind == 0 or kind == 1 then
        angularStart := first;
        if kind == 0 then
          for direction in 1:3 loop
            axes[first + direction - 1, direction + 3] := 1;
          end for;
          angularStart := first + 3;
        end if;
        rotationAxes := rotationalAxes(bodyOrientation[body, :], offset);
        for direction in 1:3 loop
          axes[angularStart + direction - 1, :] := rotationAxes[direction, :];
        end for;
      elseif kind == 2 then
        axes[first, 4:6] := jointAxis[joint, :];
      else
        assert(kind == 3, "Invalid Warp joint type");
        axes[first, :] := angularAxis(jointAxis[joint, :], offset);
      end if;
    end for;
  end motionAxes;

  function rotationalAxes "Express free or ball joint rotation axes at their root center"
    input Real bodyOrientation[4], offset[3];
    output Real axes[3, 6];
  protected
    Real rotation[3, 3];
  algorithm
    rotation := QuaternionKinematics.rotationMatrix(bodyOrientation);
    for direction in 1:3 loop
      axes[direction, :] := angularAxis(rotation[:, direction], offset);
    end for;
  end rotationalAxes;

  function crossProduct "Cross product with Warp's contracted difference of products"
    input Real a[3];
    input Real b[3];
    output Real c[3];
  algorithm
    c := {fusedMultiplyAdd(a[2], b[3], -(a[3]*b[2])),
      fusedMultiplyAdd(a[3], b[1], -(a[1]*b[3])),
      fusedMultiplyAdd(a[1], b[2], -(a[2]*b[1]))};
  end crossProduct;

  function centerFromMoment "Divide the first moment by mass or use the local center"
    input Real moment[3];
    input Real mass;
    input Real fallback[3];
    output Real center[3];
  algorithm
    for component in 1:3 loop
      center[component] := if mass < 1e-15 then fallback[component] else moment[component] / mass;
    end for;
  end centerFromMoment;

  function angularAxis "Shift an angular motion axis to a displaced origin"
    input Real direction[3];
    input Real offset[3];
    output Real axis[6];
  algorithm
    axis[1:3] := direction;
    axis[4:6] := crossProduct(direction, offset);
  end angularAxis;

protected
  function shiftInertia
    input Real mass;
    input Real principal[3];
    input Real rotation[3, 3];
    input Real offset[3];
    output Real inertia[10];
  protected
    Real weighted[3, 3];
    Real moment[3];
    Real x;
    Real y;
    Real z;
  algorithm
    for row in 1:3 loop
      weighted[row, :] := rotation[row, :] .* principal;
    end for;
    x := offset[1];
    y := offset[2];
    z := offset[3];
    moment := mass * offset;
    inertia[1] := fusedMultiplyAdd(mass, y*y + z*z, inertiaDot(weighted[1, :], rotation[1, :]));
    inertia[2] := fusedMultiplyAdd(mass, fusedMultiplyAdd(x, x, z*z), inertiaDot(weighted[2, :], rotation[2, :]));
    inertia[3] := fusedMultiplyAdd(mass, fusedMultiplyAdd(x, x, y*y), inertiaDot(weighted[3, :], rotation[3, :]));
    inertia[4] := fusedMultiplyAdd(-moment[1], y, inertiaDot(weighted[1, :], rotation[2, :]));
    inertia[5] := fusedMultiplyAdd(-moment[1], z, inertiaDot(weighted[1, :], rotation[3, :]));
    inertia[6] := fusedMultiplyAdd(-moment[2], z, inertiaDot(weighted[2, :], rotation[3, :]));
    inertia[7:9] := moment;
    inertia[10] := mass;
  end shiftInertia;

  function inertiaDot "Contract the rotated inertia dot product in y, x, z order"
    input Real a[3];
    input Real b[3];
    output Real product;
  algorithm
    product := fusedMultiplyAdd(a[3], b[3], fusedMultiplyAdd(a[1], b[1], a[2]*b[2]));
  end inertiaDot;

  annotation(Documentation(info = "<html>
<p>Consumes world body and joint frames, then constructs the spatial
inputs to the smooth rigid-body dynamics. Body 1 is the world. Each
subtree occupies a contiguous interval starting at its own body.
The world center is computed from the centers of its immediate children.
Massless subtrees use their body inertial position.</p>
<p>The Float32 operation order follows the CUDA kernels for
<a href=\"https://github.com/google-deepmind/mujoco_warp/blob/v4.1.0/mujoco_warp/_src/smooth.py#L1088\">MuJoCo Warp's COM position stage</a>.
The moment accumulation and rotated inertia use explicit fused operations.
The center divides each moment component by the subtree mass.</p>
</html>"));
end SpatialGeometry;
