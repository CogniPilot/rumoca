// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation
// Arithmetic order derived from MuJoCo Warp 4.1.0, Copyright 2025 The Newton Developers.
within Rumoca.Benchmarks.MuJoCo.Warp;
package ContactRows "Dense rigid contact rows in Warp CUDA arithmetic order"
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function floatWordKey "Map a Float32 encoding to a total-order key"
    input Integer word "Raw Float32 word interpreted as a signed 32-bit integer";
    output Integer key "Ordered key interpreted as an unsigned 32-bit integer by the caller";
  algorithm
    key := if word < 0 then -1 - word else word - 2147483648;
  end floatWordKey;

  function rowsWithinCapacity "Suppress canonical ordering when the row buffer overflows"
    input Integer rows;
    input Integer used;
    input Integer capacity;
    output Integer validRows;
  algorithm
    validRows := if used > capacity then 0 else rows;
  end rowsWithinCapacity;

  function pyramidalRowCount "Frictionless row or two rows for each tangent"
    input Integer dimension;
    output Integer rows;
  algorithm
    rows := max(1, 2*(dimension - 1));
  end pyramidalRowCount;

  function previousGroupRow "Previous zero-based row while walking a contiguous group"
    input Integer row;
    input Integer preceding;
    output Integer previous;
  algorithm
    previous := row - preceding - 1;
  end previousGroupRow;

  function assemble "Pack penetrating rigid contacts in the supplied contact order"
    input Real center[:, 3] "Subtree centers for the current configuration";
    input Integer bodyRoot[size(center, 1)];
    input Real axes[:, 6] "Angular then linear motion at the root center";
    input Boolean affects[size(center, 1), size(axes, 1)];
    input Real velocity[size(axes, 1)];
    input Real inverseWeight[size(center, 1)] "Translational reference inverse weights";
    input Integer bodyPair[:, 2] "One-based body indices in contact frame order";
    input Boolean eligible[size(bodyPair, 1)] "Contact participates in constraints";
    input Integer dimension[size(bodyPair, 1)] "Contact dimension 1, 3, 4, or 6";
    input Real point[size(bodyPair, 1), 3];
    input Real frame[size(bodyPair, 1), 3, 3] "Normal followed by two tangents";
    input Real distance[size(bodyPair, 1)];
    input Real margin[size(bodyPair, 1)];
    input Real friction[size(bodyPair, 1), 5];
    input Real solref[size(bodyPair, 1), 2];
    input Real solimp[size(bodyPair, 1), 5];
    input Real inverseSqrtRatio "Inverse square root of the impedance ratio";
    input Real stepSize;
    input Boolean referenceSafe;
    input Integer rowCapacity;
    input Integer paddedColumns;
    input Boolean elliptic = false "Use one row per contact dimension";
    input Real solrefFriction[size(bodyPair, 1), 2] = zeros(size(bodyPair, 1), 2)
      "Optional reference parameters for elliptic tangent rows";
    output Real jacobian[rowCapacity, paddedColumns];
    output Real rowVelocity[rowCapacity];
    output Real referenceAcceleration[rowCapacity];
    output Real inverseRegularization[rowCapacity];
    output Integer activeRows;
    output Integer coneWidth[rowCapacity] "Elliptic block width at its normal row";
    output Real coneFriction[rowCapacity, 5] "Friction coefficients at the normal row";
  protected
    Integer n = size(axes, 1);
    Integer body1;
    Integer body2;
    Integer d;
    Integer rowCount;
    Integer row;
    Integer tangent;
    Real signedFriction;
    Real gap;
    Real weight;
    Real mu;
    Real parameters[3];
    Real contactRegularization;
    Real spring;
    Real tangentDamping;
    Real tangentReference[3];
    Real weightScale;
    Real basis[paddedColumns, 6];
    Real paddedVelocity[paddedColumns];
    Real products[Reduction.lanes, 1];
    Real total[1];
    Real rowValue;
  algorithm
    assert(paddedColumns >= n and paddedColumns <= Reduction.lanes,
      "Dense contact reduction requires a padded width within one warp");
    jacobian := zeros(rowCapacity, paddedColumns);
    rowVelocity := zeros(rowCapacity);
    referenceAcceleration := zeros(rowCapacity);
    inverseRegularization := zeros(rowCapacity);
    coneWidth := fill(0, rowCapacity);
    coneFriction := zeros(rowCapacity, 5);
    activeRows := 0;
    paddedVelocity := cat(1, velocity, zeros(paddedColumns - n));

    for contact in 1:size(bodyPair, 1) loop
      gap := distance[contact] - margin[contact];
      if eligible[contact] and gap < 0 then
        body1 := bodyPair[contact, 1];
        body2 := bodyPair[contact, 2];
        d := dimension[contact];
        assert(d == 1 or d == 3 or d == 4 or d == 6, "Invalid rigid contact dimension");
        rowCount := if elliptic then d else pyramidalRowCount(d);
        assert(activeRows + rowCount <= rowCapacity, "Contact block exceeds row capacity");
        basis := contactBasis(axes, affects[body1, :], affects[body2, :],
          point[contact, :] - center[bodyRoot[body1], :],
          point[contact, :] - center[bodyRoot[body2], :], frame[contact, :, :], paddedColumns);
        weight := inverseWeight[body1] + inverseWeight[body2];
        if not elliptic and d > 1 then
          mu := friction[contact, 1];
          weight := pyramidalInverseWeight(weight, mu, inverseSqrtRatio);
        end if;
        parameters := stiffnessDampingImpedance(solref[contact, :], solimp[contact, :],
          gap, stepSize, referenceSafe);
        contactRegularization := 1/max(weight*(1 - parameters[3])/parameters[3], minimumValue);
        spring := -parameters[1]*parameters[3];
        tangentDamping := parameters[2];
        if elliptic and d > 1 then
          coneWidth[activeRows + 1] := d;
          coneFriction[activeRows + 1, :] := friction[contact, :];
          if solrefFriction[contact, 1] <> 0 or solrefFriction[contact, 2] <> 0 then
            tangentReference := stiffnessDampingImpedance(solrefFriction[contact, :], solimp[contact, :],
              gap, stepSize, referenceSafe);
            tangentDamping := tangentReference[2];
          end if;
        end if;
        for edge in 1:10 loop
          if edge > rowCount then
            break;
          end if;
          row := activeRows + edge;
          tangent := 2 + div(edge - 1, 2);
          signedFriction := friction[contact, tangent - 1] * (if mod(edge, 2) == 1 then 1 else -1);
          products := zeros(Reduction.lanes, 1);
          for column in 1:paddedColumns loop
            rowValue := if elliptic then basis[column, edge]
              elseif d == 1 then basis[column, 1]
              else fusedMultiplyAdd(basis[column, tangent], signedFriction, basis[column, 1]);
            jacobian[row, column] := rowValue;
            products[column, 1] := rowValue*paddedVelocity[column];
          end for;
          total := Reduction.sumLanes(products, paddedColumns);
          rowVelocity[row] := total[1];
          if elliptic and edge > 1 then
            weightScale := inverseSqrtRatio*inverseSqrtRatio;
            if edge > 2 then
              weightScale := weightScale*((friction[contact, 1]*friction[contact, 1])/
                (friction[contact, edge - 1]*friction[contact, edge - 1]));
            end if;
            inverseRegularization[row] := contactRegularization/weightScale;
            referenceAcceleration[row] := -tangentDamping*total[1];
          else
            inverseRegularization[row] := contactRegularization;
            referenceAcceleration[row] := fusedMultiplyAdd(spring, gap, -parameters[2]*total[1]);
          end if;
        end for;
        activeRows := activeRows + rowCount;
      end if;
    end for;
  end assemble;

protected
  constant Real minimumValue = 1e-15;
  constant Real minimumImpedance = 0.0001;
  constant Real maximumImpedance = 0.9999;

  function contactBasis
    input Real axes[:, 6];
    input Boolean affects1[size(axes, 1)];
    input Boolean affects2[size(axes, 1)];
    input Real offset1[3];
    input Real offset2[3];
    input Real frame[3, 3];
    input Integer paddedColumns;
    output Real basis[paddedColumns, 6];
  protected
    Real spatial[6];
  algorithm
    for column in 1:paddedColumns loop
      spatial := zeros(6);
      if column <= size(axes, 1) then
        spatial := pointAxis(axes[column, :], offset2, affects2[column])
          - pointAxis(axes[column, :], offset1, affects1[column]);
      end if;
      for direction in 1:3 loop
        basis[column, direction] := project(spatial[4:6], frame[direction, :]);
        basis[column, direction + 3] := project(spatial[1:3], frame[direction, :]);
      end for;
    end for;
  end contactBasis;

  function pointAxis
    input Real axis[6];
    input Real offset[3];
    input Boolean affects;
    output Real spatial[6];
  algorithm
    spatial := zeros(6);
    if affects then
      spatial[1:3] := axis[1:3];
      spatial[4:6] := axis[4:6] + SpatialGeometry.crossProduct(axis[1:3], offset);
    end if;
  end pointAxis;

  function project "Contract the contact-frame dot product in y, x, z order"
    input Real motion[3];
    input Real direction[3];
    output Real component;
  algorithm
    component := fusedMultiplyAdd(motion[3], direction[3],
      fusedMultiplyAdd(motion[1], direction[1], motion[2]*direction[2]));
  end project;

public
  function pyramidalInverseWeight "Scale the translational inverse weight of a pyramidal row"
    input Real inverseWeight, friction, inverseSqrtRatio;
    output Real weight;
  algorithm
    weight := fusedMultiplyAdd(friction*friction, inverseWeight, inverseWeight);
    weight := weight*2*friction*friction*inverseSqrtRatio*inverseSqrtRatio;
  end pyramidalInverseWeight;

  function stiffnessDampingImpedance
    input Real solref[2];
    input Real solimp[5];
    input Real gap;
    input Real stepSize;
    input Boolean referenceSafe;
    output Real parameters[3];
  protected
    Real timeConstant;
    Real stiffness;
    Real damping;
    Real minimum;
    Real maximum;
    Real width;
    Real midpoint;
    Real exponent;
    Real x;
    Real curve;
    Real impedance;
  algorithm
    timeConstant := if referenceSafe then max(solref[1], 2*stepSize) else solref[1];
    minimum := min(max(solimp[1], minimumImpedance), maximumImpedance);
    maximum := min(max(solimp[2], minimumImpedance), maximumImpedance);
    width := max(minimumValue, solimp[3]);
    midpoint := min(max(solimp[4], minimumImpedance), maximumImpedance);
    exponent := max(1, solimp[5]);
    stiffness := if solref[1] <= 0 then -solref[1]/max(minimumValue, maximum*maximum)
      else 1/max(minimumValue, maximum*maximum*timeConstant*timeConstant*solref[2]*solref[2]);
    damping := if solref[2] <= 0 then -solref[2]/max(minimumValue, maximum)
      else 2/max(minimumValue, maximum*timeConstant);
    x := abs(gap)/width;
    if minimum == maximum or solimp[3] <= minimumValue then
      impedance := 0.5*(minimum + maximum);
    elseif x <= 0 then
      impedance := minimum;
    elseif x >= 1 then
      impedance := maximum;
    elseif exponent == 1 then
      impedance := fusedMultiplyAdd(x, maximum - minimum, minimum);
    else
      curve := if x <= midpoint then (1/midpoint^(exponent - 1))*x^exponent
        else fusedMultiplyAdd(-1/(1 - midpoint)^(exponent - 1), (1 - x)^exponent, 1);
      impedance := min(max(fusedMultiplyAdd(curve, maximum - minimum, minimum), minimum), maximum);
    end if;
    parameters := {stiffness, damping, impedance};
  end stiffnessDampingImpedance;

  annotation(Documentation(info = "<html>
<p>Assembles the continuous-time rigid-contact rows of
<a href=\"https://github.com/google-deepmind/mujoco_warp/blob/v4.1.0/mujoco_warp/_src/constraint.py\">MuJoCo Warp's dense rigid contact route</a>.
The caller supplies individual geometric contacts and enough rows for their
active blocks. Contacts are packed in input order. Tangential directions
produce paired unilateral edges for pyramidal cones and separate linear or
angular rows for elliptic cones. The row velocity uses one warp's reduction
order over the padded Jacobian width. Zero motion in padded columns goes
through the same projection and cone arithmetic to preserve signed zeros.</p>
</html>"));
end ContactRows;
