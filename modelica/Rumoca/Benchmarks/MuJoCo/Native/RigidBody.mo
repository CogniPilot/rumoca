// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package RigidBody "Native composite-rigid-body inertia and recursive Newton-Euler bias"
  import Rumoca.MultiBodyLie.TreeInertia;
  import Rumoca.Benchmarks.MuJoCo.Native.SpatialGeometry.crossProduct;

  function packedInertia "Accumulate composite inertias and form the packed mass matrix"
    input Real inertia[:, 10];
    input Integer parent[size(inertia, 1)];
    input Real axes[:, 6];
    input Integer axisBody[size(axes, 1)];
    input Real armature[size(axes, 1)];
    input Integer rowStart[size(axes, 1) + 1];
    input Integer column[:];
    output Real composite[size(inertia, 1), 10];
    output Real mass[size(column, 1)];
  protected
    Integer ancestor;
    Integer entry;
    Real product[6];
  algorithm
    composite := inertia;
    for body in size(inertia, 1):-1:2 loop
      ancestor := parent[body];
      if ancestor > 1 then
        composite[ancestor, :] := composite[ancestor, :] + composite[body, :];
      end if;
    end for;
    mass := zeros(size(column, 1));
    for row in 1:size(axes, 1) loop
      mass[rowStart[row + 1] - 1] := armature[row];
      product := inertiaProduct(composite[axisBody[row], :], axes[row, :]);
      for offset in 0:size(axes, 1) - 1 loop
        entry := rowStart[row] + offset;
        if entry >= rowStart[row + 1] then
          break;
        end if;
        mass[entry] := mass[entry] + BLAS.dot6(axes[column[entry], :], product);
      end for;
    end for;
  end packedInertia;

  function velocityKinematics "Propagate body velocities and differentiate motion axes"
    input Real axes[:, 6];
    input Real rates[size(axes, 1)];
    input Integer parent[:];
    input Integer firstJoint[size(parent, 1)];
    input Integer jointCount[size(parent, 1)];
    input Integer jointType[:];
    input Integer firstAxis[size(jointType, 1)];
    output Real velocity[size(parent, 1), 6];
    output Real axisRate[size(axes, 1), 6];
  protected
    Integer j;
    Integer first;
    Integer count;
    Real v[6];
    Real motion[6];
  algorithm
    velocity := zeros(size(parent, 1), 6);
    axisRate := zeros(size(axes, 1), 6);
    for body in 2:size(parent, 1) loop
      v := velocity[parent[body], :];
      for offset in 0:size(jointType, 1) - 1 loop
        if offset >= jointCount[body] then
          break;
        end if;
        j := firstJoint[body] + offset;
        first := firstAxis[j];
        count := if jointType[j] == 0 or jointType[j] == 1 then 3 else 1;
        if jointType[j] == 0 then
          v := v + sumMotion(axes, rates, first, 3);
          first := first + 3;
        end if;
        for coordinate in 0:2 loop
          if coordinate >= count then
            break;
          end if;
          motion := axes[first + coordinate, :];
          axisRate[first + coordinate, 1:3] := crossProduct(v[1:3], motion[1:3]);
          axisRate[first + coordinate, 4:6] := crossProduct(v[1:3], motion[4:6])
            + crossProduct(v[4:6], motion[1:3]);
        end for;
        v := v + sumMotion(axes, rates, first, count);
      end for;
      velocity[body, :] := v;
    end for;
  end velocityKinematics;

  function biasForce "Evaluate the native recursive Newton-Euler bias"
    input Real inertia[:, 10];
    input Real axes[:, 6];
    input Real rates[size(axes, 1)];
    input Real axisRate[size(axes, 1), 6];
    input Real velocity[size(inertia, 1), 6];
    input Integer parent[size(inertia, 1)];
    input Integer firstAxis[size(parent, 1)];
    input Integer axisCount[size(parent, 1)];
    input Integer axisBody[size(axes, 1)];
    input Real gravity[3];
    output Real bias[size(axes, 1)];
  protected
    Real acceleration[size(parent, 1), 6];
    Real wrench[size(parent, 1), 6];
  algorithm
    acceleration := biasAcceleration(axisRate, rates, parent, firstAxis, axisCount, gravity);
    wrench := biasWrench(inertia, velocity, acceleration);
    bias := generalizedBias(wrench, parent, axes, axisBody);
  end biasForce;

  function biasAcceleration "Propagate acceleration from gravity and motion-axis derivatives"
    input Real axisRate[:, 6];
    input Real rates[size(axisRate, 1)];
    input Integer parent[:];
    input Integer firstAxis[size(parent, 1)];
    input Integer axisCount[size(parent, 1)];
    input Real gravity[3];
    output Real acceleration[size(parent, 1), 6];
  algorithm
    acceleration := zeros(size(parent, 1), 6);
    acceleration[1, 4:6] := -gravity;
    for body in 2:size(parent, 1) loop
      acceleration[body, :] := acceleration[parent[body], :]
        + sumMotion(axisRate, rates, firstAxis[body], axisCount[body]);
    end for;
  end biasAcceleration;

  function biasWrench "Evaluate each body's inertia and velocity-cross-force terms"
    input Real inertia[:, 10];
    input Real velocity[size(inertia, 1), 6];
    input Real acceleration[size(inertia, 1), 6];
    output Real force[size(inertia, 1), 6];
  protected
    Real linear[3];
    Real angular[3];
    Real momentum[6];
    Real v[6];
  algorithm
    force := zeros(size(inertia, 1), 6);
    for body in 2:size(inertia, 1) loop
      v := velocity[body, :];
      momentum := inertiaProduct(inertia[body, :], v);
      angular := crossProduct(v[1:3], momentum[1:3]) + crossProduct(v[4:6], momentum[4:6]);
      linear := crossProduct(v[1:3], momentum[4:6]);
      force[body, :] := inertiaProduct(inertia[body, :], acceleration[body, :]) + cat(1, angular, linear);
    end for;
  end biasWrench;

  function generalizedBias "Accumulate body forces toward the root and project onto motion axes"
    input Real localForce[:, 6];
    input Integer parent[size(localForce, 1)];
    input Real axes[:, 6];
    input Integer axisBody[size(axes, 1)];
    output Real bias[size(axes, 1)];
  protected
    Real force[size(localForce, 1), 6];
    Integer ancestor;
  algorithm
    force := localForce;
    for body in size(parent, 1):-1:2 loop
      ancestor := parent[body];
      if ancestor > 1 then
        force[ancestor, :] := force[ancestor, :] + force[body, :];
      end if;
    end for;
    for coordinate in 1:size(axes, 1) loop
      bias[coordinate] := BLAS.dot6(axes[coordinate, :], force[axisBody[coordinate], :]);
    end for;
  end generalizedBias;

  function smoothAcceleration "Factor and solve the native packed mass matrix"
    input Real mass[:];
    input Integer rowStart[:];
    input Integer column[size(mass, 1)];
    input Real smoothForce[size(rowStart, 1) - 1];
    output Real factor[size(mass, 1)];
    output Real inverseDiagonal[size(smoothForce, 1)];
    output Real acceleration[size(smoothForce, 1)];
  protected
    Boolean ok;
  algorithm
    (factor, inverseDiagonal, ok) := TreeInertia.factor(mass, rowStart, column);
    assert(ok, "The smooth dynamics require a positive-definite inertia");
    acceleration := BLAS.solveLD(factor, column, rowStart[2:size(rowStart, 1)] - fill(1, size(smoothForce, 1)),
      inverseDiagonal, smoothForce);
  end smoothAcceleration;

protected
  function sumMotion "Multiply a contiguous group of motion axes by its rates"
    input Real axes[:, 6];
    input Real rates[size(axes, 1)];
    input Integer first;
    input Integer count;
    output Real sum[6];
  protected
    Integer coordinate;
  algorithm
    if count == 1 then
      sum := axes[first, :]*rates[first];
    else
      sum := zeros(6);
      for k in 0:size(axes, 1) - 1 loop
        if k >= count then
          break;
        end if;
        coordinate := first + k;
        if rates[coordinate] <> 0 then
          sum := sum + axes[coordinate, :]*rates[coordinate];
        end if;
      end for;
    end if;
  end sumMotion;

  function inertiaProduct "Multiply the ten-entry compact inertia by one motion vector"
    input Real i[10];
    input Real v[6];
    output Real p[6];
  algorithm
    p[1] := i[1]*v[1] + i[4]*v[2] + i[5]*v[3] - i[9]*v[5] + i[8]*v[6];
    p[2] := i[4]*v[1] + i[2]*v[2] + i[6]*v[3] + i[9]*v[4] - i[7]*v[6];
    p[3] := i[5]*v[1] + i[6]*v[2] + i[3]*v[3] - i[8]*v[4] + i[7]*v[5];
    p[4] := i[9]*v[2] - i[8]*v[3] + i[10]*v[4];
    p[5] := i[7]*v[3] - i[9]*v[1] + i[10]*v[5];
    p[6] := i[8]*v[1] - i[7]*v[2] + i[10]*v[6];
  end inertiaProduct;

  annotation(Documentation(info = "<html>
<p>Native MuJoCo arithmetic for awake rigid-body islands with
configuration-dependent motion axes. Composite inertia and child
wrenches accumulate toward parents in descending body order.
The mass product visits the stored ancestor coordinates.</p>
<p>Uses the spatial operation order of
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_core_smooth.c\">MuJoCo 4.1.0</a>
with rounding between multiplications and additions.</p>
</html>"));
end RigidBody;
