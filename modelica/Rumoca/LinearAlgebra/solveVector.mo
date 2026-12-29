// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Update order adapted from the pivoted solve in NablaEngine 1.0.5
// forest_engine/free_gyro.py, Copyright 2026 The NablaEngine Authors.
// https://github.com/sailab-ai/NablaEngine
within Rumoca.LinearAlgebra;
function solveVector "Pivoted elimination with one right-hand side and fused row updates"
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
  input Real A[:,size(A,1)];
  input Real b[size(A,1)];
  input Real pivotTolerance(min=0.0) = 1e-12;
  output Real x[size(A,1)];
  output Boolean accepted;
protected
  Integer n = size(A,1);
  Real work[size(A,1),size(A,1)];
  Integer pivot;
  Real swap, inverse, multiplier, value;
algorithm
  work := A;
  x := b;
  accepted := true;
  for k in 1:n loop
    pivot := k;
    for i in k+1:n loop
      if abs(work[i,k]) > abs(work[pivot,k]) then
        pivot := i;
      end if;
    end for;
    if not (abs(work[pivot,k]) > pivotTolerance) then
      accepted := false;
      break;
    end if;
    if pivot <> k then
      for j in k:n loop
        swap := work[k,j];
        work[k,j] := work[pivot,j];
        work[pivot,j] := swap;
      end for;
      swap := x[k];
      x[k] := x[pivot];
      x[pivot] := swap;
    end if;
    inverse := 1/work[k,k];
    for i in k+1:n loop
      multiplier := work[i,k]*inverse;
      for j in k+1:n loop
        work[i,j] := fma(-multiplier,work[k,j],work[i,j]);
      end for;
      x[i] := fma(-multiplier,x[k],x[i]);
    end for;
  end for;
  if accepted then
    for i in n:-1:1 loop
      value := x[i];
      for j in i+1:n loop
        value := fma(-work[i,j],x[j],value);
      end for;
      x[i] := value/work[i,i];
    end for;
  else
    x := zeros(n);
  end if;
end solveVector;
