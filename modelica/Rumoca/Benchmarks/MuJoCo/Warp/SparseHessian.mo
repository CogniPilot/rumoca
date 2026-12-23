// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo Warp 4.1.0, Copyright 2025 The Newton Developers.
within Rumoca.Benchmarks.MuJoCo.Warp;
package SparseHessian "Deterministic grouped sparse Newton Hessian in Warp order"
  import Rumoca.Benchmarks.MuJoCo.ConstraintState;
  import Rumoca.Benchmarks.MuJoCo.Warp.BinnedSum;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function quadraticMember "Accumulate a quadratic row using the Warp group multiply order"
    input Real left, right, inverseRegularization, sumSoFar;
    output Real value;
  algorithm
    value := fusedMultiplyAdd(left*inverseRegularization, right, sumSoFar);
  end quadraticMember;

  function assemble "Add the reduced constraint contributions to the padded upper inertia"
    input Real inertia[:, size(inertia, 1)] "Upper inertia including identity padding";
    input Real jacobian[:] "Packed sparse rows in reference column order";
    input Integer columns[size(jacobian, 1)] "One-based coordinate at each packed entry";
    input Integer rowAddress[:], rowWidth[size(rowAddress, 1)];
    input Integer groupFirst[:], groupRows[size(groupFirst, 1)];
    input Integer activeRows, activeGroups, coordinates;
    input Integer dofFrictionRow[size(inertia, 1)] "One-based unit friction row per axis, or zero";
    input Real inverseRegularization[size(rowAddress, 1)], residual[size(rowAddress, 1)];
    input Integer state[size(rowAddress, 1)];
    input Real coneFriction[size(groupFirst, 1), 5] "Tangent coefficients of a cone group";
    input Real muScale = 1 "Reciprocal square root of the impedance ratio";
    output Real H[size(inertia, 1), size(inertia, 1)];
  protected
    Integer groups = size(groupFirst, 1);
    Integer positions[groups, size(inertia, 1)], groupRow, unitRow, count, left, right;
    Real contributions[groups], coneData[groups, 9], term;
  algorithm
    positions := checkedPositions(jacobian, columns, rowAddress, rowWidth, groupFirst, groupRows, activeRows, activeGroups,
      coordinates, dofFrictionRow);
    coneData := zeros(groups, 9);
    for group in 1:groups loop
      if group > activeGroups then
        break;
      end if;
      groupRow := groupFirst[group];
      if state[groupRow] == ConstraintState.Cone then
        coneData[group, :] := curvature(residual, groupRow, groupRows[group], inverseRegularization[groupRow],
          coneFriction[group, :], muScale);
      end if;
    end for;
    H := inertia;
    for row in 1:size(inertia, 1) loop
      if row > coordinates then
        break;
      end if;
      unitRow := dofFrictionRow[row];
      if unitRow > 0 then
        if state[unitRow] == ConstraintState.Quadratic then
          H[row, row] := H[row, row] + inverseRegularization[unitRow];
        end if;
      end if;
      for column in row:size(inertia, 1) loop
        if column > coordinates then
          break;
        end if;
        count := 0;
        contributions := zeros(groups);
        for group in 1:groups loop
          if group > activeGroups then
            break;
          end if;
          left := min(positions[group, row], positions[group, column]);
          right := max(positions[group, row], positions[group, column]);
          if left > 0 then
            term := groupEntry(jacobian, rowAddress, inverseRegularization, state, groupFirst[group], groupRows[group],
              left, right, coneData[group, :], coneFriction[group, :]);
            if term <> 0 then
              count := count + 1;
              contributions[count] := term;
            end if;
          end if;
        end for;
        if count > 0 then
          H[row, column] := H[row, column] + BinnedSum.sum(contributions, count);
        end if;
      end for;
    end for;
  end assemble;

protected
  function checkedPositions "Validate the active block partition and index each block's support"
    input Real jacobian[:];
    input Integer columns[size(jacobian, 1)];
    input Integer rowAddress[:], rowWidth[size(rowAddress, 1)];
    input Integer groupFirst[:], groupRows[size(groupFirst, 1)];
    input Integer activeRows, activeGroups, coordinates;
    input Integer dofFrictionRow[:];
    output Integer positions[size(groupFirst, 1), size(dofFrictionRow, 1)];
  protected
    Boolean used[size(rowAddress, 1)];
    Integer head, width, address, row, axis;
  algorithm
    assert(activeRows >= 0 and activeRows <= size(rowAddress, 1)
      and activeGroups >= 0 and activeGroups <= size(groupFirst, 1)
      and coordinates >= 0 and coordinates <= size(dofFrictionRow, 1), "Invalid sparse Hessian dimensions");
    positions := fill(0, size(groupFirst, 1), size(dofFrictionRow, 1));
    used := fill(false, size(rowAddress, 1));
    for dof in 1:size(dofFrictionRow, 1) loop
      row := dofFrictionRow[dof];
      if row <> 0 then
        assert(dof <= coordinates and row >= 1 and row <= activeRows, "Invalid DOF friction row");
        address := rowAddress[row];
        assert(not used[row] and rowWidth[row] == 1 and address >= 1 and address <= size(columns, 1),
          "A DOF friction row must have exactly one packed entry");
        assert(columns[address] == dof and jacobian[address] == 1, "Invalid unit Jacobian for DOF friction");
        used[row] := true;
      end if;
    end for;
    for group in 1:size(groupFirst, 1) loop
      if group > activeGroups then
        break;
      end if;
      head := groupFirst[group];
      assert(head >= 1 and head <= activeRows and groupRows[group] >= 1 and groupRows[group] <= activeRows - head + 1,
        "Invalid sparse constraint group");
      width := rowWidth[head];
      address := rowAddress[head];
      assert(width >= 0 and width <= coordinates and address >= 1
        and groupRows[group]*width <= size(columns, 1) - address + 1, "Invalid packed sparse support");
      for entry in 1:size(dofFrictionRow, 1) loop
        if entry > width then
          break;
        end if;
        axis := columns[address + entry - 1];
        assert(axis >= 1 and axis <= coordinates, "Sparse column is outside the active coordinates");
        assert(positions[group, axis] == 0, "Sparse support contains a duplicate column");
        positions[group, axis] := entry;
      end for;
      for member in 1:size(rowAddress, 1) loop
        if member > groupRows[group] then
          break;
        end if;
        row := head + member - 1;
        assert(not used[row] and rowWidth[row] == width and rowAddress[row] == address + (member - 1)*width,
          "Sparse group rows must be disjoint and consecutively packed");
        for entry in 1:size(dofFrictionRow, 1) loop
          if entry > width then
            break;
          end if;
          assert(columns[rowAddress[row] + entry - 1] == columns[address + entry - 1],
            "Rows in a sparse group must share column order");
        end for;
        used[row] := true;
      end for;
    end for;
    for row in 1:size(rowAddress, 1) loop
      if row > activeRows then
        break;
      end if;
      assert(used[row], "An active constraint is missing from the sparse partition");
    end for;
  end checkedPositions;

  function groupEntry "Accumulate one contribution in the group's row order"
    input Real jacobian[:];
    input Integer rowAddress[:];
    input Real inverseRegularization[size(rowAddress, 1)];
    input Integer state[size(rowAddress, 1)];
    input Integer head, rowCount, left, right;
    input Real coneData[9], friction[5];
    output Real value;
  protected
    Integer row, address;
    Real a, b;
  algorithm
    if state[head] == ConstraintState.Cone then
      value := coneEntry(jacobian, rowAddress, head, rowCount, left, right, coneData, friction);
    else
      value := 0;
      for member in 1:size(rowAddress, 1) loop
        if member > rowCount then
          break;
        end if;
        row := head + member - 1;
        if state[row] == ConstraintState.Quadratic then
          address := rowAddress[row] - 1;
          a := jacobian[address + left];
          b := jacobian[address + right];
          value := quadraticMember(a, b, inverseRegularization[row], value);
        end if;
      end for;
    end if;
  end groupEntry;

  function curvature "Project elliptic curvature into its diagonal and rank-one coefficients"
    input Real residual[:];
    input Integer head, width;
    input Real normalWeight, friction[5], muScale;
    output Real terms[9];
  protected
    Real mu, squaredMu, dm, normal, squaredTangent, tangent, tangentReciprocal, normalOverTangent;
    Real centered[5];
    constant Real minimum = 1e-15;
  algorithm
    assert(width == 3 or width == 4 or width == 6, "Invalid sparse elliptic cone width");
    mu := friction[1]*muScale;
    squaredMu := mu*mu;
    dm := squaredMu*(1 + squaredMu);
    dm := normalWeight/(if dm <> 0 then dm else minimum);
    squaredTangent := 0;
    centered := zeros(5);
    for tangentIndex in 1:5 loop
      if tangentIndex >= width then
        break;
      end if;
      centered[tangentIndex] := residual[head + tangentIndex]*friction[tangentIndex];
      squaredTangent := fusedMultiplyAdd(centered[tangentIndex], centered[tangentIndex], squaredTangent);
    end for;
    tangent := max(sqrt(squaredTangent), minimum);
    tangentReciprocal := 1/tangent;
    normal := residual[head]*mu;
    normalOverTangent := (mu*normal)*tangentReciprocal;
    terms := {centered[1]*tangentReciprocal, centered[2]*tangentReciprocal, centered[3]*tangentReciprocal,
      centered[4]*tangentReciprocal, centered[5]*tangentReciprocal, dm, mu, normalOverTangent,
      squaredMu - normalOverTangent};
  end curvature;

  function coneEntry "Contract sparse cone curvature without materializing a contact matrix"
    input Real jacobian[:];
    input Integer rowAddress[:], head, width, left, right;
    input Real terms[9], friction[5];
    output Real value;
  protected
    Integer address;
    Real normalLeft, normalRight, tangentLeft, tangentRight, projectionLeft, projectionRight, tangentDot, cross;
  algorithm
    address := rowAddress[head] - 1;
    normalLeft := terms[7]*jacobian[address + left];
    normalRight := terms[7]*jacobian[address + right];
    projectionLeft := 0;
    projectionRight := 0;
    tangentDot := 0;
    for tangentIndex in 1:5 loop
      if tangentIndex >= width then
        break;
      end if;
      address := rowAddress[head + tangentIndex] - 1;
      tangentLeft := friction[tangentIndex]*jacobian[address + left];
      tangentRight := friction[tangentIndex]*jacobian[address + right];
      projectionLeft := fusedMultiplyAdd(terms[tangentIndex], tangentLeft, projectionLeft);
      projectionRight := fusedMultiplyAdd(terms[tangentIndex], tangentRight, projectionRight);
      tangentDot := fusedMultiplyAdd(tangentLeft, tangentRight, tangentDot);
    end for;
    cross := fusedMultiplyAdd(normalRight, projectionLeft, normalLeft*projectionRight);
    value := fusedMultiplyAdd(normalLeft, normalRight, -terms[7]*cross);
    value := fusedMultiplyAdd(terms[8]*projectionLeft, projectionRight, value);
    value := terms[6]*fusedMultiplyAdd(terms[9], tangentDot, value);
  end coneEntry;

  annotation(Documentation(info = "<html>
<p>Use the sparse constraint groups and packed Jacobian from the same
reference state. Each group contributes one value per supported upper
entry. Warp's run-to-run reduction sums those contributions before
adding them to the inertia and unit DOF friction diagonal.</p>
</html>"));
end SparseHessian;
