// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package DenseConeHessian "Dense native Hessian updates for one elliptic cone"
  function updateCost "Estimate a dense rank-one update from its first nonzero column"
    input Real jacobian[:, :];
    output Integer cost;
  protected
    Integer remaining;
  algorithm
    cost := 0;
    for column in 1:size(jacobian, 2) loop
      if sum({if jacobian[row, column] <> 0 then 1 else 0 for row in 1:size(jacobian, 1)}) > 0 then
        remaining := size(jacobian, 2) - column + 1;
        cost := div(remaining*(remaining + 1), 2);
        break;
      end if;
    end for;
  end updateCost;

  function addQuadraticRow "Accumulate one signed native outer product into the lower triangle"
    input Real H[:, size(H, 1)];
    input Real row[size(H, 1)];
    input Real weight;
    output Real updated[size(H, 1), size(H, 1)];
  protected
    Integer first;
    Real scale;
  algorithm
    updated := H;
    first := 0;
    for coordinate in 1:size(row, 1) loop
      if row[coordinate] <> 0 then
        if first == 0 then
          first := coordinate;
        end if;
        scale := weight*row[coordinate];
        for column in 1:coordinate loop
          if column >= first then
            updated[coordinate, column] := updated[coordinate, column] + row[column]*scale;
          end if;
        end for;
      end if;
    end for;
  end addQuadraticRow;

  function addConeRows "Fold the projected cone factor into the lower triangle"
    input Real H[:, size(H, 1)];
    input Real jacobian[:, size(H, 1)];
    input Real projected[max(1, size(jacobian, 1) - 1), size(H, 1)];
    input Integer rank;
    output Real updated[size(H, 1), size(H, 1)];
  protected
    Boolean affected[size(H, 1)];
    Boolean contiguous;
    Integer first, last, count;
    Real value;
  algorithm
    updated := H;
    first := 0;
    last := 0;
    count := 0;
    for column in 1:size(H, 1) loop
      affected[column] :=
        sum({if jacobian[row, column] <> 0 then 1 else 0 for row in 1:size(jacobian, 1)}) > 0;
      if affected[column] then
        first := if first == 0 then column else first;
        last := column;
        count := count + 1;
      end if;
    end for;
    contiguous := last - first + 1 == count;
    for row in 1:size(H, 1) loop
      for column in 1:row loop
        if affected[row] and affected[column] then
          if rank == 2 or rank == 5 then
            value := projected[1, row]*projected[1, column];
            for k in 2:size(projected, 1) loop
              if k <= rank then
                value := value + projected[k, row]*projected[k, column];
              end if;
            end for;
            updated[row, column] := updated[row, column] + value;
          else
            value := if contiguous then updated[row, column] else 0;
            for k in 1:size(projected, 1) loop
              if k <= rank then
                value := value + projected[k, row]*projected[k, column];
              end if;
            end for;
            updated[row, column] := if contiguous then value else updated[row, column] + value;
          end if;
        end if;
      end for;
    end for;
  end addConeRows;

  function factor "Fold or rank-one update the cone contribution in native order"
    input Real H[:, size(H, 1)];
    input Real baseFactor[size(H, 1), size(H, 1)];
    input Real jacobian[:, size(H, 1)];
    input Real residual[size(jacobian, 1)], friction[max(1, size(jacobian, 1) - 1)], mu, normalWeight;
    input Boolean fold;
    output Real L[size(H, 1), size(H, 1)];
    output Integer rank;
  protected
    Real localFactor[size(friction, 1), size(jacobian, 1)];
    Real projected[size(friction, 1), size(H, 1)];
    Integer coneRank;
  algorithm
    (localFactor, coneRank) := EllipticCone.factor(residual, friction, mu, normalWeight);
    projected := EllipticCone.projectFactor(localFactor, coneRank, jacobian);
    if fold then
      (L, rank) := Cholesky.factor(addConeRows(H, jacobian, projected, coneRank));
    else
      L := baseFactor;
      rank := size(H, 1);
      for row in 1:size(friction, 1) loop
        if row <= coneRank then
          (L, rank) := Cholesky.update(L, projected[row, :], true);
        end if;
      end for;
    end if;
  end factor;

  annotation(Documentation(info = "<html>
<p>Builds the contribution of one elliptic contact to a dense Newton
factor. The same projected cone rows support both full factorization
of the augmented Hessian and signed rank-one updates to the
quadratic factor. The caller selects the path from the native
arithmetic cost estimates.</p>
<p>See the dense Hessian and elliptic cone routines in
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_solver.c\">MuJoCo 4.1.0</a>.</p>
</html>"));
end DenseConeHessian;
