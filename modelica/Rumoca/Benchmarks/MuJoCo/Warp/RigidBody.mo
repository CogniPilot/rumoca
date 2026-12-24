// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo Warp 4.1.0, Copyright 2025 The Newton Developers.
within Rumoca.Benchmarks.MuJoCo.Warp;
package RigidBody "Smooth dynamics of an awake rigid-body tree in Warp arithmetic order"
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  import Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry.crossProduct;

  function velocityKinematics "Propagate body velocities and differentiate the motion axes"
    input Real axes[:, 6] "Angular components followed by linear components";
    input Real rates[size(axes, 1)];
    input Integer parent[:] "Body 1 is the world and precedes its descendants";
    input Integer firstJoint[size(parent, 1)];
    input Integer jointCount[size(parent, 1)];
    input Integer jointType[:] "Free, ball, slide and hinge are 0 through 3";
    input Integer firstAxis[size(jointType, 1)];
    output Real velocity[size(parent, 1), 6];
    output Real axisRate[size(axes, 1), 6];
  protected
    Real current[6];
    Integer joint;
    Integer first;
    Integer width;
  algorithm
    velocity := zeros(size(parent, 1), 6);
    axisRate := zeros(size(axes, 1), 6);
    for body in 2:size(parent, 1) loop
      current := velocity[parent[body], :];
      for offset in 0:size(jointType, 1) - 1 loop
        if offset >= jointCount[body] then
          break;
        end if;
        joint := firstJoint[body] + offset;
        first := firstAxis[joint];
        if jointType[joint] == 0 then
          for axis in 0:2 loop
            current := addVelocity(current, axes[first + axis, :], rates[first + axis]);
          end for;
          first := first + 3;
        end if;
        width := if jointType[joint] <= 1 then 3 else 1;
        for axis in 0:2 loop
          if axis >= width then
            break;
          end if;
          axisRate[first + axis, :] := motionCross(current, axes[first + axis, :]);
        end for;
        for axis in 0:2 loop
          if axis >= width then
            break;
          end if;
          current := addVelocity(current, axes[first + axis, :], rates[first + axis]);
        end for;
      end for;
      velocity[body, :] := current;
    end for;
  end velocityKinematics;

  function bodyBiasAcceleration "Accumulate gravity and differentiated motion axes"
    input Real axisRate[:, 6];
    input Real rates[size(axisRate, 1)];
    input Integer parent[:];
    input Integer firstAxis[size(parent, 1)];
    input Integer axisCount[size(parent, 1)];
    input Real gravity[3];
    output Real acceleration[size(parent, 1), 6];
  protected
    Real current[6];
    Integer axis;
  algorithm
    acceleration := zeros(size(parent, 1), 6);
    acceleration[1, 4:6] := -gravity;
    for body in 2:size(parent, 1) loop
      current := acceleration[parent[body], :];
      for offset in 0:size(axisRate, 1) - 1 loop
        if offset >= axisCount[body] then
          break;
        end if;
        axis := firstAxis[body] + offset;
        current := addVelocity(current, axisRate[axis, :], rates[axis]);
      end for;
      acceleration[body, :] := current;
    end for;
  end bodyBiasAcceleration;

  function bodyBiasWrench "Evaluate each body's Newton–Euler bias wrench"
    input Real inertia[:, 10];
    input Real velocity[size(inertia, 1), 6];
    input Real acceleration[size(inertia, 1), 6];
    output Real wrench[size(inertia, 1), 6];
  algorithm
    wrench := zeros(size(inertia, 1), 6);
    for body in 2:size(inertia, 1) loop
      wrench[body, :] := bodyWrench(inertia[body, :], velocity[body, :], acceleration[body, :], zeros(6), false);
    end for;
  end bodyBiasWrench;

  function bodyWrench "Compute the Newton–Euler wrench for one body"
    input Real inertia[10], velocity[6], acceleration[6], externalWrench[6];
    input Boolean subtractExternal;
    output Real wrench[6];
  algorithm
    wrench := inertiaProduct(inertia, acceleration, true)
      + forceCross(velocity, inertiaProduct(inertia, velocity, false));
    if subtractExternal then
      wrench := wrench - externalWrench;
    end if;
  end bodyWrench;

  function generalizedBias "Project ordered subtree wrenches onto their body's motion axes"
    input Real wrench[:, 6];
    input Integer subtreeSize[size(wrench, 1)];
    input Real axes[:, 6];
    input Integer axisBody[size(axes, 1)];
    output Real force[size(axes, 1)];
  protected
    Real composite[size(wrench, 1), 6];
  algorithm
    composite := sumSubtrees(wrench, subtreeSize);
    for axis in 1:size(axes, 1) loop
      force[axis] := spatialDot(axes[axis, :], composite[axisBody[axis], :]);
    end for;
  end generalizedBias;

  function packedInertia "Form the packed lower-triangle inertia in Warp CSR order"
    input Real inertia[:, 10];
    input Integer subtreeSize[size(inertia, 1)];
    input Real axes[:, 6];
    input Integer axisBody[size(axes, 1)];
    input Real armature[size(axes, 1)];
    input Integer rowStart[size(axes, 1) + 1] "One-based CSR offsets, including the end";
    input Integer column[:];
    output Real mass[size(column, 1)];
  protected
    Real composite[size(inertia, 1), 10];
    Real momentum[6];
    Integer entry;
  algorithm
    composite := sumSubtrees(inertia, subtreeSize);
    mass := zeros(size(column, 1));
    for axis in 1:size(axes, 1) loop
      momentum := inertiaProduct(composite[axisBody[axis], :], axes[axis, :], true);
      for offset in 0:size(column, 1) - 1 loop
        entry := rowStart[axis] + offset;
        if entry >= rowStart[axis + 1] - 1 then
          break;
        end if;
        mass[entry] := spatialDot(axes[column[entry], :], momentum);
      end for;
      mass[rowStart[axis + 1] - 1] := armature[axis] + spatialDot(axes[axis, :], momentum);
    end for;
  end packedInertia;

  function upperInertia "Gather a packed symmetric inertia matrix into upper storage"
    input Real mass[:];
    input Integer row[size(mass, 1)];
    input Integer column[size(mass, 1)];
    input Integer axes;
    output Real upper[axes, axes];
  algorithm
    upper := zeros(axes, axes);
    for entry in 1:size(mass, 1) loop
      upper[column[entry], row[entry]] := mass[entry];
    end for;
  end upperInertia;

  function linearDamping "Evaluate the passive contribution of linear joint damping"
    input Real velocity[:];
    input Real damping[size(velocity, 1)];
    output Real passive[size(velocity, 1)];
  algorithm
    for axis in 1:size(velocity, 1) loop
      passive[axis] := 0 - velocity[axis]*damping[axis];
    end for;
  end linearDamping;

  function smoothForce "Combine generalized forces before adding any applied body wrenches"
    input Real passive[:];
    input Real bias[size(passive, 1)];
    input Real actuator[size(passive, 1)];
    input Real applied[size(passive, 1)];
    output Real force[size(passive, 1)];
  algorithm
    for axis in 1:size(passive, 1) loop
      force[axis] := ((passive[axis] - bias[axis]) + actuator[axis]) + applied[axis];
    end for;
  end smoothForce;

  function addVelocity
    input Real prior[6];
    input Real axis[6];
    input Real rate;
    output Real next[6];
  algorithm
    for i in 1:6 loop
      next[i] := fusedMultiplyAdd(axis[i], rate, prior[i]);
    end for;
  end addVelocity;

  function spatialDot
    input Real a[6];
    input Real b[6];
    output Real value;
  algorithm
    value := 0;
    for i in 1:6 loop
      value := fusedMultiplyAdd(a[i], b[i], value);
    end for;
  end spatialDot;

  function motionCross
    input Real a[6];
    input Real b[6];
    output Real c[6];
  algorithm
    c[1:3] := crossProduct(a[1:3], b[1:3]);
    c[4:6] := crossProduct(a[4:6], b[1:3]) + crossProduct(a[1:3], b[4:6]);
  end motionCross;

protected
  function sumSubtrees "Sum the individual body values in their original body order"
    input Real value[:, :];
    input Integer subtreeSize[size(value, 1)];
    output Real composite[size(value, 1), size(value, 2)];
  protected
    Real current[size(value, 2)];
  algorithm
    composite := value;
    for body in 2:size(value, 1) loop
      current := value[body, :];
      for descendant in body + 1:size(value, 1) loop
        if descendant >= body + subtreeSize[body] then
          break;
        end if;
        current := current + value[descendant, :];
      end for;
      composite[body, :] := current;
    end for;
  end sumSubtrees;

  function inertiaProduct "Multiply compact spatial inertia by a motion"
    input Real i[10];
    input Real v[6];
    input Boolean roundFirstAngularYProduct "The acceleration and composite-inertia kernels round this product first";
    output Real p[6];
  protected
    Real angularY;
  algorithm
    angularY := if roundFirstAngularYProduct then fusedMultiplyAdd(i[2], v[2], i[4]*v[1])
      else fusedMultiplyAdd(i[4], v[1], i[2]*v[2]);
    p[1] := fusedMultiplyAdd(i[8], v[6], fusedMultiplyAdd(-i[9], v[5],
      fusedMultiplyAdd(i[5], v[3], fusedMultiplyAdd(i[1], v[1], i[4]*v[2]))));
    p[2] := fusedMultiplyAdd(-i[7], v[6], fusedMultiplyAdd(i[9], v[4],
      fusedMultiplyAdd(i[6], v[3], angularY)));
    p[3] := fusedMultiplyAdd(i[7], v[5], fusedMultiplyAdd(-i[8], v[4],
      fusedMultiplyAdd(i[3], v[3], fusedMultiplyAdd(i[5], v[1], i[6]*v[2]))));
    p[4] := fusedMultiplyAdd(i[10], v[4], fusedMultiplyAdd(i[9], v[2], -(i[8]*v[3])));
    p[5] := fusedMultiplyAdd(i[10], v[5], fusedMultiplyAdd(i[7], v[3], -(i[9]*v[1])));
    p[6] := fusedMultiplyAdd(i[10], v[6], fusedMultiplyAdd(i[8], v[1], -(i[7]*v[2])));
  end inertiaProduct;

  function forceCross
    input Real v[6];
    input Real p[6];
    output Real result[6];
  algorithm
    result[1:3] := crossProduct(v[1:3], p[1:3]) + crossProduct(v[4:6], p[4:6]);
    result[4:6] := crossProduct(v[1:3], p[4:6]);
  end forceCross;

  annotation(Documentation(info = "<html>
<p>These functions use center-of-mass spatial data in MuJoCo Warp 4.1
order. Body 1 is the world. Bodies are parent-first with contiguous
subtrees. Joint, body and packed inertia indices are one-based. Each
packed inertia row is nonempty and ends in the diagonal entry.</p>
<p>The inertia product, cross products and spatial projections retain
the contraction order of the NVIDIA Binary32 kernels. The caller supplies
spatial kinematics, armature and any forces beyond linear joint damping.</p>
</html>"));
end RigidBody;
