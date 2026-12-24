// SPDX-License-Identifier: Apache-2.0
// Blocked augmented order adapted from MuJoCo Warp 4.1.0, block_cholesky.py.
// Copyright 2025 The Newton Developers.
model Agibot089BlockedNewton "Blocked Newton factorization and search for the SONIC 089 robot"
  import Rumoca.Benchmarks.MuJoCo.Warp.Reduction;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  constant Integer tileWidth = 16;
  constant Integer paddedCoordinates = 64;
  constant Integer coordinates = 61;

  input Real hessian[paddedCoordinates, paddedCoordinates] = identity(paddedCoordinates);
  input Real gradient[paddedCoordinates] = zeros(paddedCoordinates);
  input Boolean reuseFactor = false "Read the cached upper factor from hessian";
  output Real upper[paddedCoordinates, paddedCoordinates];
  output Real direction[coordinates];
  output Real directionSquared, decrement;
protected
  Clock tick = Clock(1, 200);

  pure function inverseSquareRoot
    input Real pivot;
    output Real inverseRoot;
    external "C" inverseRoot = rumoca_ptx_rsqrt_approx_f32(pivot);
  end inverseSquareRoot;

  function factorAugmented "Use the last column of the factor for the forward solve"
    input Real H[paddedCoordinates, paddedCoordinates], grad[paddedCoordinates];
    output Real factor[paddedCoordinates, paddedCoordinates];
  protected
    Real panel[tileWidth, tileWidth], accumulated, entry, reciprocal;
    Integer r, c;
  algorithm
    factor := zeros(paddedCoordinates, paddedCoordinates);
    for firstRow in 1:tileWidth:paddedCoordinates loop
      for firstColumn in firstRow:tileWidth:paddedCoordinates loop
        for localRow in 1:tileWidth loop
          for localColumn in 1:tileWidth loop
            r := firstRow + localRow - 1;
            c := firstColumn + localColumn - 1;
            entry := if c < paddedCoordinates then H[r, c] else if r < paddedCoordinates then grad[r] else 1e30;
            for previousTile in 1:tileWidth:firstRow - 1 loop
              accumulated := 0;
              for offset in 0:tileWidth - 1 loop
                accumulated := fusedMultiplyAdd(factor[previousTile + offset, r],
                  factor[previousTile + offset, c], accumulated);
              end for;
              entry := entry - accumulated;
            end for;
            panel[localRow, localColumn] := entry;
          end for;
        end for;

        if firstRow == firstColumn then
          for row in 1:tileWidth loop
            entry := panel[row, row];
            for previous in 1:row - 1 loop
              entry := fusedMultiplyAdd(-panel[previous, row], panel[previous, row], entry);
            end for;
            assert(entry > 0, "Newton diagonal tile requires a positive pivot");
            reciprocal := inverseSquareRoot(entry);
            panel[row, row] := entry*reciprocal;
            for column in row + 1:tileWidth loop
              entry := panel[row, column];
              for previous in 1:row - 1 loop
                entry := fusedMultiplyAdd(-panel[previous, row], panel[previous, column], entry);
              end for;
              panel[row, column] := entry*reciprocal;
            end for;
          end for;
        else
          for row in 1:tileWidth loop
            r := firstRow + row - 1;
            reciprocal := 1/factor[r, r];
            for column in 1:tileWidth loop
              entry := panel[row, column];
              for previous in 1:row - 1 loop
                entry := fusedMultiplyAdd(-factor[firstRow + previous - 1, r], panel[previous, column], entry);
              end for;
              panel[row, column] := entry*reciprocal;
            end for;
          end for;
        end if;

        for localRow in 1:tileWidth loop
          for localColumn in 1:tileWidth loop
            r := firstRow + localRow - 1;
            c := firstColumn + localColumn - 1;
            if r <= c then
              factor[r, c] := panel[localRow, localColumn];
            end if;
          end for;
        end for;
      end for;
    end for;
  end factorAugmented;

  function solveSearch "Back substitute and reduce in the order of the reference warp"
    input Real factor[paddedCoordinates, paddedCoordinates], grad[paddedCoordinates];
    input Boolean reuseFactor;
    output Real search[coordinates], squared, reduction;
  protected
    Real solution[paddedCoordinates], accumulated, entry;
    Real terms[Reduction.lanes, 2], sums[2];
  algorithm
    if reuseFactor then
      solution := grad;
      for first in 1:tileWidth:paddedCoordinates loop
        for previousTile in 1:tileWidth:first - 1 loop
          for row in first:first + tileWidth - 1 loop
            accumulated := 0;
            for column in previousTile:previousTile + tileWidth - 1 loop
              accumulated := fusedMultiplyAdd(factor[column, row], solution[column], accumulated);
            end for;
            solution[row] := solution[row] - accumulated;
          end for;
        end for;
        for row in first:first + tileWidth - 1 loop
          entry := solution[row];
          for column in first:row - 1 loop
            entry := fusedMultiplyAdd(-factor[column, row], solution[column], entry);
          end for;
          solution[row] := entry*(1/factor[row, row]);
        end for;
      end for;
    else
      solution := factor[:, paddedCoordinates];
      solution[paddedCoordinates] := 0;
    end if;
    for first in paddedCoordinates - tileWidth + 1:-tileWidth:1 loop
      for previousTile in first + tileWidth:tileWidth:paddedCoordinates loop
        for row in first:first + tileWidth - 1 loop
          accumulated := 0;
          for column in previousTile:previousTile + tileWidth - 1 loop
            accumulated := fusedMultiplyAdd(factor[row, column], solution[column], accumulated);
          end for;
          solution[row] := solution[row] - accumulated;
        end for;
      end for;
      for row in first + tileWidth - 1:-1:first loop
        entry := solution[row];
        for column in first + tileWidth - 1:-1:row + 1 loop
          entry := fusedMultiplyAdd(-factor[row, column], solution[column], entry);
        end for;
        solution[row] := entry*(1/factor[row, row]);
      end for;
    end for;
    search := -solution[1:coordinates];
    for lane in 1:Reduction.lanes loop
      terms[lane, 1] := solution[lane]*solution[lane];
      terms[lane, 2] := grad[lane]*solution[lane];
    end for;
    // Warp contracts the second register product into the first local sum.
    for axis in Reduction.lanes + 1:coordinates loop
      terms[axis - Reduction.lanes, 1] := fusedMultiplyAdd(solution[axis], solution[axis], terms[axis - Reduction.lanes, 1]);
      terms[axis - Reduction.lanes, 2] := fusedMultiplyAdd(grad[axis], solution[axis], terms[axis - Reduction.lanes, 2]);
    end for;
    sums := Reduction.sumFullLanes(terms);
    squared := sums[1];
    reduction := sums[2];
  end solveSearch;

equation
  when tick then
    upper = if sample(reuseFactor) then sample(hessian) else factorAugmented(sample(hessian), sample(gradient));
    (direction, directionSquared, decrement) = solveSearch(upper, sample(gradient), sample(reuseFactor));
  end when;
end Agibot089BlockedNewton;
