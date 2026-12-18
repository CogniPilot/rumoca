// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package SpatialGeometry "Native rigid-body quantities at root subtree centers"
  function subtreeCenters "Accumulate subtree moments from children to parents"
    input Real inertialPosition[:, 3];
    input Real mass[size(inertialPosition, 1)];
    input Real subtreeMass[size(mass, 1)];
    input Integer parent[size(mass, 1)] "Body 1 is the world";
    output Real center[size(mass, 1), 3];
  protected
    Integer nBody = size(mass, 1);
    Real moment[size(mass, 1), 3];
    Integer ancestor;
  algorithm
    for body in 1:nBody loop
      moment[body, :] := inertialPosition[body, :] * mass[body];
    end for;
    for body in nBody:-1:2 loop
      ancestor := parent[body];
      moment[ancestor, :] := moment[ancestor, :] + moment[body, :];
    end for;
    for body in 1:nBody loop
      center[body, :] := if subtreeMass[body] < 1e-15 then inertialPosition[body, :]
        else moment[body, :] * (1/subtreeMass[body]);
    end for;
  end subtreeCenters;

  function bodyInertias "Express each body inertia in its root's subtree frame"
    input Real inertialPosition[:, 3];
    input Real inertialRotation[size(inertialPosition, 1), 3, 3];
    input Real principal[size(inertialPosition, 1), 3];
    input Real mass[size(inertialPosition, 1)];
    input Real center[size(mass, 1), 3];
    input Integer root[size(mass, 1)];
    output Real inertia[size(mass, 1), 10] "Diagonal, off-diagonal, first moments and mass";
  algorithm
    inertia := zeros(size(mass, 1), 10);
    for body in 2:size(mass, 1) loop
      inertia[body, :] := shiftInertia(inertialRotation[body, :, :], principal[body, :],
        inertialPosition[body, :] - center[root[body], :], mass[body]);
    end for;
  end bodyInertias;

  function motionAxes "Express each generalized velocity at its root's subtree center"
    input Real rotation[:, 3, 3];
    input Real center[size(rotation, 1), 3];
    input Integer root[size(rotation, 1)];
    input Real anchor[:, 3];
    input Real axis[size(anchor, 1), 3];
    input Integer jointBody[size(anchor, 1)];
    input Integer jointType[size(anchor, 1)];
    input Integer firstAxis[size(anchor, 1)];
    input Integer axisCount;
    output Real axes[axisCount, 6] "Angular components followed by linear components";
  protected
    Integer body;
    Integer first;
    Integer firstRotation;
    Real offset[3];
  algorithm
    axes := zeros(axisCount, 6);
    for joint in 1:size(anchor, 1) loop
      body := jointBody[joint];
      first := firstAxis[joint];
      offset := center[root[body], :] - anchor[joint, :];
      if jointType[joint] == 0 or jointType[joint] == 1 then
        firstRotation := first;
        if jointType[joint] == 0 then
          for coordinate in 1:3 loop
            axes[first + coordinate - 1, coordinate + 3] := 1;
          end for;
          firstRotation := first + 3;
        end if;
        for coordinate in 1:3 loop
          axes[firstRotation + coordinate - 1, :] := angularAxis(rotation[body, :, coordinate], offset);
        end for;
      elseif jointType[joint] == 2 then
        axes[first, 4:6] := axis[joint, :];
      else
        assert(jointType[joint] == 3, "Invalid native joint type");
        axes[first, :] := angularAxis(axis[joint, :], offset);
      end if;
    end for;
  end motionAxes;

  function crossProduct "Compute the native rounded difference of products"
    input Real a[3];
    input Real b[3];
    output Real result[3];
  algorithm
    result := {a[2]*b[3] - a[3]*b[2], a[3]*b[1] - a[1]*b[3], a[1]*b[2] - a[2]*b[1]};
  end crossProduct;

protected
  function angularAxis
    input Real axis[3];
    input Real offset[3];
    output Real result[6];
  algorithm
    result[1:3] := axis;
    result[4:6] := crossProduct(axis, offset);
  end angularAxis;

  function shiftInertia
    input Real rotation[3, 3];
    input Real principal[3];
    input Real offset[3];
    input Real mass;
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
    moment := mass*offset;
    inertia[1] := BLAS.dot3(rotation[1, :], weighted[1, :]) + mass*(y*y + z*z);
    inertia[2] := BLAS.dot3(rotation[2, :], weighted[2, :]) + mass*(x*x + z*z);
    inertia[3] := BLAS.dot3(rotation[3, :], weighted[3, :]) + mass*(x*x + y*y);
    inertia[4] := BLAS.dot3(rotation[1, :], weighted[2, :]) - moment[1]*y;
    inertia[5] := BLAS.dot3(rotation[1, :], weighted[3, :]) - moment[1]*z;
    inertia[6] := BLAS.dot3(rotation[2, :], weighted[3, :]) - moment[2]*z;
    inertia[7:9] := moment;
    inertia[10] := mass;
  end shiftInertia;

  annotation(Documentation(info = "<html>
<p>Transforms an awake rigid-body tree using the order of
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_core_smooth.c#L253\">the native MuJoCo center-of-mass pass</a>.
Subtree moments accumulate in descending body order. Each center scales
all components by one rounded reciprocal. Body 1 has zero inertia.</p>
</html>"));
end SpatialGeometry;
