// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Arithmetic and packed tile convention from MuJoCo Warp 4.1.0 and Warp 1.20.1.
// Copyright 2025 The Newton Developers.
// SPDX-FileCopyrightText: Copyright (c) 2026 NVIDIA CORPORATION & AFFILIATES.
model Agibot089ResidentInertia "Binary32 operations of the resident SONIC 089 inertia tile"
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function packedEntry
    input Real mass[654];
    input Integer slot "Zero-based packed index; the one-past-end slot is a structural zero";
    output Real value;
  algorithm
    value := if slot >= 0 and slot < size(mass, 1) then mass[slot + 1] else 0;
  end packedEntry;

  pure function pivotScale
    input Real pivot;
    output Real inverseRoot;
    external "C" inverseRoot = rumoca_ptx_rsqrt_approx_f32(pivot);
  end pivotScale;

  function preparePivot
    input Real pivot;
    output Real result[2] "Scale and stored upper diagonal";
  protected
    Real scale;
  algorithm
    scale := pivotScale(pivot);
    result := {scale, pivot*scale};
  end preparePivot;

  function positivePivot
    input Real pivot;
    output Boolean positive;
  algorithm
    positive := pivot > 0;
  end positivePivot;

  function firstFailedPivot
    input Integer previousFailure;
    input Integer pivotNumber "One-based pivot index";
    input Boolean failed;
    output Integer status;
  algorithm
    status := if previousFailure == 0 and failed then pivotNumber else previousFailure;
  end firstFailedPivot;

  function guardedPivotScale
    input Real pivot;
    input Boolean positive "Result of positivePivot for this pivot";
    output Real scale;
  algorithm
    scale := if positive then pivotScale(pivot) else 0;
  end guardedPivotScale;

  function checkedPivotDiagonal
    input Real pivot;
    input Real invalidPivot "Quiet NaN in the CUDA deployment";
    input Boolean ownsPivot;
    output Real diagonal;
  algorithm
    diagonal := if pivot >= 0 then pivot elseif ownsPivot then invalidPivot else pivot;
  end checkedPivotDiagonal;

  function scaleEntry
    input Real value, scale;
    output Real scaled;
  algorithm
    scaled := value*scale;
  end scaleEntry;

  function eliminate
    input Real residual, left, right;
    output Real updated;
  algorithm
    updated := fusedMultiplyAdd(-left, right, residual);
  end eliminate;

  function eliminateFactor
    input Real residual, rowValue, columnValue;
    output Real updated[1];
  algorithm
    updated[1] := fusedMultiplyAdd(columnValue, -rowValue, residual);
  end eliminateFactor;

  function reciprocal
    input Real diagonal;
    output Real inverse[1];
  algorithm
    inverse[1] := 1/diagonal;
  end reciprocal;

  input Real mass[654] = zeros(654);
  input Integer slot = 654;
  input Real pivot = 1, value = 0, scale = 1, residual = 0, left = 0, right = 0;
  input Real invalidPivot = 0;
  input Boolean ownsPivot = true;
  input Integer previousFailure = 0, pivotNumber = 1;
  output Real gathered;
  output Real pivotRow[2];
  output Boolean pivotIsPositive;
  output Integer factorStatus;
  output Real guardedScale, pivotDiagonal, scaled, updated, inverse[1];
  output Real updatedFactor[1];
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    gathered = packedEntry(sample(mass), sample(slot));
    pivotRow = preparePivot(sample(pivot));
    pivotIsPositive = positivePivot(sample(pivot));
    factorStatus = firstFailedPivot(sample(previousFailure), sample(pivotNumber), not pivotIsPositive);
    guardedScale = guardedPivotScale(sample(pivot), pivotIsPositive);
    pivotDiagonal = checkedPivotDiagonal(sample(pivot), sample(invalidPivot), sample(ownsPivot));
    scaled = scaleEntry(sample(value), sample(scale));
    updated = eliminate(sample(residual), sample(left), sample(right));
    updatedFactor = eliminateFactor(sample(residual), sample(left), sample(right));
    inverse = reciprocal(sample(pivot));
  end when;
end Agibot089ResidentInertia;
