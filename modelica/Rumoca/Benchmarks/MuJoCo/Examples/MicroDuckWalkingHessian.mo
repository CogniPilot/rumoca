// SPDX-License-Identifier: Apache-2.0
// Dense Newton Hessian adapted from MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Benchmarks.MuJoCo.Examples;
package MicroDuckWalkingHessian "One entry of the padded MicroDuck Newton matrix"
  import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
  import Rumoca.Benchmarks.MuJoCo.ConstraintState;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function inertiaEntry "Unpack one upper entry, padding the identity beyond the physical axes"
    input Real smooth[219];
    input Integer i, j;
    output Real value;
  protected
    Integer first, entry;
  algorithm
    value := if i == j and j > 21 then 1 else 0;
    if i <= j and j <= 21 then
      // Each joint row stores the six floating-base columns followed by
      // the contiguous chain from its branch root through its diagonal.
      first := Layout.packedStart[j];
      entry := Layout.packedStart[j+1] - 1 - (j-i);
      if i <= 6 then
        value := smooth[first+i-1];
      elseif entry >= first + 6 then
        value := smooth[entry];
      end if;
    end if;
  end inertiaEntry;

  function cell "Assemble an entry in NewtonArithmetic.weightedHessian order"
    input Real smooth[219], rows[64,28], states[64];
    input Integer active, i, j;
    output Real value;
  protected
    Integer row;
    Real weight, weighted, accum;
  algorithm
    value := inertiaEntry(smooth,i,j);
    for tile in 0:3 loop
      if 16*tile >= active then
        break;
      end if;
      accum := 0;
      for lane in 1:16 loop
        row := 16*tile + lane;
        weight := if row <= active and states[row] == ConstraintState.Quadratic then rows[row,27] else 0;
        weighted := rows[row,i]*weight;
        accum := fusedMultiplyAdd(weighted, rows[row,j], accum);
      end for;
      value := value + accum;
    end for;
  end cell;

  function update "Apply changed quadratic rows in DenseNewton.changedConstraints order"
    input Real previous, rows[64,28], states[64], prior[64];
    input Integer active, i, j;
    output Real value;
  protected
    Boolean quadratic;
    Real delta, left, right, weight;
  algorithm
    value := previous;
    if i > j or j > 21 then
      return;
    end if;
    delta := 0;
    for row in 1:64 loop
      if row > active then
        break;
      end if;
      quadratic := states[row] == ConstraintState.Quadratic;
      if quadratic <> (prior[row] == ConstraintState.Quadratic) then
        left := rows[row,i];
        right := rows[row,j];
        if left <> 0 and right <> 0 then
          weight := rows[row,27]*left;
          delta := if quadratic then delta + weight*right else delta - weight*right;
        end if;
      end if;
    end for;
    if delta <> 0 then
      value := previous + delta;
    end if;
  end update;
end MicroDuckWalkingHessian;
