// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package PlaneSphere "Native plane-sphere narrow phase"
  function query "Find a rigid contact and complete its frame"
    input Real planePosition[3];
    input Real planeRotation[3, 3];
    input Real sphereCenter[3];
    input Real radius;
    input Real margin;
    input Real gap;
    output Integer contactCount;
    output Real distance;
    output Real point[3];
    output Real frame[3, 3];
  protected
    Real normal[3];
    Real height;
    Real shift;
  algorithm
    normal := planeRotation[:, 3];
    height := BLAS.dot3(sphereCenter - planePosition, normal);
    if height > (margin + gap) + radius then
      contactCount := 0;
      distance := 0;
      point := zeros(3);
      frame := zeros(3, 3);
    else
      contactCount := 1;
      distance := height - radius;
      shift := -distance/2 - radius;
      point := sphereCenter + normal*shift;
      frame := contactFrame(normal);
    end if;
  end query;

  function contactFrame "Construct the native orthonormal frame for an absent tangent"
    input Real direction[3] "Third column of the plane rotation";
    output Real frame[3, 3];
  protected
    Real normal[3];
    Real tangent[3];
    Real seed[3];
    Real scale;
  algorithm
    scale := 1/sqrt(BLAS.dot3(direction, direction));
    normal := direction*scale;
    seed := if abs(normal[2]) < 0.5 then {0, 1, 0} else {0, 0, 1};
    tangent := SpatialGeometry.crossProduct(SpatialGeometry.crossProduct(normal, seed), normal);
    scale := 1/sqrt(BLAS.dot3(tangent, tangent));
    tangent := tangent*scale;
    frame := {normal, tangent, SpatialGeometry.crossProduct(normal, tangent)};
  end contactFrame;

  function pyramidalRows "Pack detected contacts and active plane-sphere rows in pair order"
    input Real planePosition[3], planeRotation[3, 3];
    input Real sphereCenters[:, 3];
    input Real radius[size(sphereCenters, 1)], margin[size(sphereCenters, 1)], gap[size(sphereCenters, 1)];
    input Real axes[:, 6], velocity[size(axes, 1)];
    input Boolean sphereAffects[size(sphereCenters, 1), size(axes, 1)];
    input Real sphereRootCenter[size(sphereCenters, 1), 3];
    input Real inverseWeight[size(sphereCenters, 1)];
    input Integer dimension;
    input Real friction[size(sphereCenters, 1), 5], solref[size(sphereCenters, 1), 2];
    input Real solimp[size(sphereCenters, 1), 5], impedanceRatio, stepSize;
    input Boolean referenceSafe, collisionEnabled;
    output Real distance[size(sphereCenters, 1)], point[size(sphereCenters, 1), 3];
    output Real frame[size(sphereCenters, 1), 3, 3];
    output Integer contactCount, activeRows;
    output Real jacobian[size(sphereCenters, 1)*ContactRows.rowCount(dimension), size(axes, 1)];
    output Real rowVelocity[size(jacobian, 1)], referenceAcceleration[size(jacobian, 1)];
    output Real inverseRegularization[size(jacobian, 1)], regularization[size(jacobian, 1)];
  protected
    Integer blockRows = ContactRows.rowCount(dimension);
    Integer detected, nextRow;
    Real pairDistance, pairPoint[3], pairFrame[3, 3];
    Real pairJacobian[blockRows, size(axes, 1)], pairVelocity[blockRows], pairReference[blockRows];
    Real pairInverseRegularization[blockRows], pairRegularization[blockRows];
  algorithm
    contactCount := 0;
    activeRows := 0;
    distance := zeros(size(sphereCenters, 1));
    point := zeros(size(sphereCenters, 1), 3);
    frame := zeros(size(sphereCenters, 1), 3, 3);
    jacobian := zeros(size(jacobian, 1), size(axes, 1));
    rowVelocity := zeros(size(jacobian, 1));
    referenceAcceleration := zeros(size(jacobian, 1));
    inverseRegularization := zeros(size(jacobian, 1));
    regularization := zeros(size(jacobian, 1));
    if collisionEnabled then
      for pair in 1:size(sphereCenters, 1) loop
        (detected, pairDistance, pairPoint, pairFrame) := query(planePosition, planeRotation,
          sphereCenters[pair, :], radius[pair], margin[pair], gap[pair]);
        if detected > 0 then
          contactCount := contactCount + 1;
          distance[contactCount] := pairDistance;
          point[contactCount, :] := pairPoint;
          frame[contactCount, :, :] := pairFrame;
          if pairDistance < margin[pair] then
            (pairJacobian, pairVelocity, pairReference, pairInverseRegularization, pairRegularization,,) :=
              ContactRows.assemble(axes, velocity, fill(false, size(axes, 1)), sphereAffects[pair, :],
                zeros(3), sphereRootCenter[pair, :], pairPoint, pairFrame, pairDistance, margin[pair],
                friction[pair, :], solref[pair, :], solimp[pair, :], impedanceRatio, 0, inverseWeight[pair],
                stepSize, referenceSafe, dimension);
            for row in 1:blockRows loop
              nextRow := activeRows + row;
              jacobian[nextRow, :] := pairJacobian[row, :];
              rowVelocity[nextRow] := pairVelocity[row];
              referenceAcceleration[nextRow] := pairReference[row];
              inverseRegularization[nextRow] := pairInverseRegularization[row];
              regularization[nextRow] := pairRegularization[row];
            end for;
            activeRows := activeRows + blockRows;
          end if;
        end if;
      end for;
    end if;
  end pyramidalRows;

  annotation(Documentation(info = "<html>
<p>Follows the native non-speculative
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_collision_primitive.c\">plane-sphere query</a>.
A contact within the gap is reported but generates no constraint rows.
For multiple configured spheres, supply pairs in native collision order.
The detected contacts and active solver rows occupy separate compact prefixes.
The frame uses the double cross product in <code>mju_makeFrame</code>.
For a unit normal the perpendicular length is at least one half with
either selected seed, so the native fallback for a parallel tangent
cannot occur.</p>
</html>"));
end PlaneSphere;
