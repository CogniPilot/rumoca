// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model SparseLinearAlgebraTests "Every LinearAlgebra.Sparse function against dense references, success and failure paths"
  import Rumoca.LinearAlgebra.Sparse;
  import Rumoca.LinearAlgebra.Sparse.Cholesky;
  constant Real tolerance = 1.0e-12;

  function pivotedLU "Solve two right-hand sides with one set of sparse factors"
    import L = Rumoca.LinearAlgebra.Sparse.LU;
    input Real leading;
    input Integer order[3];
    input Integer capacity;
    output Boolean ok;
    output Real error;
  protected
    Integer pivot[3];
    Real diagonal[3];
    Integer first[4];
    Integer lower[3];
    Integer rows[capacity];
    Real entries[capacity];
    Real x[3];
    Real y[3];
  algorithm
    (pivot,diagonal,first,lower,rows,entries,ok) := L.factor(
      {1,2,4,7}, {3,1,3,1,2,3}, {leading,2.,5.,3.,-1.,6.}, capacity, order);
    error := 0.0;
    if ok then
      x := L.solve(order,pivot,diagonal,first,lower,rows,entries,{7.,-3.,17.});
      y := L.solve(order,pivot,diagonal,first,lower,rows,entries,{3.,-1.,14.});
      error := sum(abs(x - {1.,-1.,3.})) + sum(abs(y - {2.,0.,1.}));
    end if;
  end pivotedLU;

  function nanPivot "Factor finite data whose last pivot is NaN: column 3 is updated by +inf, then by -inf"
    output Boolean ok;
    output Integer regularized;
  protected
    Integer lColPtr[4];
    Integer lRowIdx[5];
    Integer aSlot[5];
    Integer schedule[7, 4];
    Boolean valid;
    Real factorValues[5];
  algorithm
    // L(3, 1) = 1e200 / 1e-200 overflows to +inf, and L(3, 2) to -inf over a
    // negative second pivot, so w(3, 3) = 1 - inf - (-inf) is NaN.
    (lColPtr, lRowIdx, aSlot, schedule, valid) := Cholesky.analyze({1, 3, 5, 6}, {1, 3, 2, 3, 3}, 5, 7);
    (factorValues, ok, regularized) := Cholesky.factor(
      3, 5, aSlot, schedule, {1e-200, 1e200, -1e-200, 1e200, 1}, {1, -1, 1});
    ok := ok and valid;
  end nanPivot;

  // A = [4, 0, 1; 2, 5, 0; 0, 0, 6]
  constant Integer colPtr[4] = {1, 3, 4, 6};
  constant Integer rowIdx[5] = {1, 2, 2, 1, 3};
  constant Real values[5] = {4, 2, 5, 1, 6};
  constant Real dense[3, 3] = [4, 0, 1; 2, 5, 0; 0, 0, 6];
  constant Real x3[3] = {1, -2, 3};
  constant Real B[3, 2] = [1, 0; 0, 1; 1, 1];
  // Symmetric A = [4, 1, 0; 1, 3, 2; 0, 2, 5] by its lower triangle
  constant Integer symPtr[4] = {1, 3, 5, 6};
  constant Integer symRows[5] = {1, 2, 2, 3, 3};
  constant Real symValues[5] = {4, 1, 3, 2, 5};
  constant Real symDense[3, 3] = [4, 1, 0; 1, 3, 2; 0, 2, 5];
  // Arrow coupled to the last column: no fill. Coupled to the first: full fill.
  constant Integer arrowLastPtr[5] = {1, 3, 5, 7, 8};
  constant Integer arrowLastRows[7] = {1, 4, 2, 4, 3, 4, 4};
  constant Integer arrowFirstPtr[5] = {1, 5, 6, 7, 8};
  constant Integer arrowFirstRows[7] = {1, 2, 3, 4, 2, 3, 4};
  constant Real arrowFirstValues[7] = {4, 1, 1, 1, 4, 4, 4};
  constant Real arrowFirstDense[4, 4] = [4, 1, 1, 1; 1, 4, 0, 0; 1, 0, 4, 0; 1, 0, 0, 4];
  // Two independent 2x2 blocks: a forest with two roots.
  constant Integer forestPtr[5] = {1, 3, 4, 6, 7};
  constant Integer forestRows[6] = {1, 2, 2, 3, 4, 4};
  // Five-point Laplacian of a 3x3 grid.
  constant Integer poissonPtr[10] = {1, 4, 7, 9, 12, 15, 17, 19, 21, 22};
  constant Integer poissonRows[21] = {1, 2, 4, 2, 3, 5, 3, 6, 4, 5, 7, 5, 6, 8, 6, 9, 7, 8, 8, 9, 9};
  constant Real poissonValues[21] = {4, -1, -1, 4, -1, -1, 4, -1, 4, -1, -1, 4, -1, -1, 4, -1, 4, -1, 4, -1, 4};
  constant Real poissonB[9] = {1, 2, 3, 4, 5, 6, 7, 8, 9};
  // Quasi-definite KKT matrix [4, 1, 1; 1, 3, 1; 1, 1, -2]: last pivot negative.
  constant Integer kktPtr[4] = {1, 4, 6, 7};
  constant Integer kktRows[6] = {1, 2, 3, 2, 3, 3};
  constant Real kktValues[6] = {4, 1, 1, 3, 1, -2};
  constant Real kktDense[3, 3] = [4, 1, 1; 1, 3, 1; 1, 1, -2];
  constant Real kktB[3] = {1, 0, -1};

  Boolean validGood = Sparse.isValid(3, colPtr, rowIdx);
  Boolean validUnsorted = Sparse.isValid(3, colPtr, {2, 1, 2, 1, 3});
  Boolean validRowRange = Sparse.isValid(2, colPtr, rowIdx);
  Boolean validStart = Sparse.isValid(3, {0, 3, 4, 6}, rowIdx);
  Boolean validDecreasing = Sparse.isValid(3, {1, 4, 3, 6}, rowIdx);
  Integer columns[3] = Sparse.entryColumns({1, 1, 3, 4}, 3);
  Real expanded[3, 3] = Sparse.toDense(3, colPtr, rowIdx, values);
  Real gathered[5] = Sparse.fromDense(dense, colPtr, rowIdx);
  Real product[3] = Sparse.mulVec(3, colPtr, rowIdx, values, x3);
  Real transposedProduct[3] = Sparse.mulTransposeVec(colPtr, rowIdx, values, x3);
  Real symmetricProduct[3] = Sparse.symmetricMulVec(symPtr, symRows, symValues, x3);
  Real denseProduct[3, 2] = Sparse.mulDense(3, colPtr, rowIdx, values, B);
  Integer colPtrT[4];
  Integer rowIdxT[5];
  Integer source[5];
  Integer slot[4];
  Boolean slotValid;
  Integer badSlot[1];
  Boolean badSlotValid;
  Real assembled[5] = Sparse.assemble(5, {1, 5, 1, 0}, {2.0, 5.0, 0.5, 100.0});
  Integer arrowLastTree[4] = Cholesky.eliminationTree(arrowLastPtr, arrowLastRows);
  Integer arrowFirstTree[4] = Cholesky.eliminationTree(arrowFirstPtr, arrowFirstRows);
  Integer forestTree[4] = Cholesky.eliminationTree(forestPtr, forestRows);
  Integer arrowFirstLColPtr[5];
  Integer arrowFirstLRows[10];
  Integer arrowFirstLnz;
  Integer arrowLastLnz = Cholesky.nonzeroCount(arrowLastPtr, arrowLastRows);
  Integer arrowLastOps = Cholesky.operationCount(arrowLastPtr, arrowLastRows);
  Integer poissonLnz = Cholesky.nonzeroCount(poissonPtr, poissonRows);
  Integer poissonOps = Cholesky.operationCount(poissonPtr, poissonRows);
  // Poisson: analyze, factor, solve against the dense solve.
  Integer pLColPtr[10];
  Integer pLRows[29];
  Integer pSlot[21];
  Integer pSchedule[66, 4];
  Boolean pValid;
  Real pFactor[29];
  Boolean pOk;
  Integer pRegularized;
  Real pX[9];
  Real pReference[9, 1];
  Boolean pReferenceOk;
  // Arrow with full fill, solved against the dense solve.
  Integer aLColPtr[5];
  Integer aLRows[10];
  Integer aSlot[7];
  Integer aSchedule[20, 4];
  Boolean aValid;
  Real aFactor[10];
  Boolean aOk;
  Integer aRegularized;
  Real aX[4];
  // Quasi-definite: signs {1, 1, -1}.
  Integer kLColPtr[4];
  Integer kLRows[6];
  Integer kSlot[6];
  Integer kSchedule[10, 4];
  Boolean kValid;
  Real kFactor[6];
  Boolean kOk;
  Integer kRegularized;
  Real kX[3];
  Real kReference[3, 1];
  Boolean kReferenceOk;
  // Failure paths: the KKT matrix with positive signs fails, or is regularized.
  Real fFactor[6];
  Boolean fOk;
  Integer fRegularized;
  Real rFactor[6];
  Boolean rOk;
  Integer rRegularized;
  // Pivots of either sign: the negative KKT pivot passes unregularized.
  Real eFactor[6];
  Boolean eOk;
  Integer eRegularized;
  // A NaN pivot fails.
  Boolean nOk;
  Integer nRegularized;
  // Wrong sizes are reported, not trusted.
  Integer wLColPtr[4];
  Integer wLRows[6];
  Integer wSlot[6];
  Integer wSchedule[9, 4];
  Boolean wValid;
  Boolean luOk;
  Boolean singularOk;
  Boolean capacityOk;
  Boolean orderOk;
  Real luError;
  Real panel[4];
equation
  (luOk,luError) = pivotedLU(4.0,{2,3,1},6);
  (singularOk,) = pivotedLU(0.0,{1,2,3},6);
  (capacityOk,) = pivotedLU(4.0,{2,3,1},1);
  (orderOk,) = pivotedLU(4.0,{1,1,3},6);
  panel = Sparse.LU.updatePanel({7.,1.,3.,5.},{1.,2.,3.,4.},2.);
  assert(luOk and luError < tolerance, "Sparse LU permutation or substitution failed");
  assert(not singularOk and not capacityOk and not orderOk, "Invalid sparse factors accepted");
  assert(panel[1] == 5 and panel[2] == -3 and panel[3] == -3 and panel[4] == -3,
    "Sparse pivot panel update failed");
  assert(Sparse.LU.shiftedEntry(true,0.5,3.) == -0.5 and
    Sparse.LU.shiftedEntry(false,0.5,3.) == -1.5, "Shifted Jacobian failed");
  (colPtrT, rowIdxT, source) = Sparse.transpose(3, colPtr, rowIdx);
  (slot, slotValid) = Sparse.assemblyMap(colPtr, rowIdx, {3, 1, 1, 2}, {3, 1, 3, 2});
  (badSlot, badSlotValid) = Sparse.assemblyMap(colPtr, rowIdx, {3}, {2});
  (arrowFirstLColPtr, arrowFirstLRows, arrowFirstLnz) = Cholesky.factorPattern(arrowFirstPtr, arrowFirstRows);
  (pLColPtr, pLRows, pSlot, pSchedule, pValid) = Cholesky.analyze(poissonPtr, poissonRows, 29, 66);
  (pFactor, pOk, pRegularized) = Cholesky.factor(9, 29, pSlot, pSchedule, poissonValues);
  pX = Cholesky.solve(pLColPtr, pLRows, pFactor, poissonB);
  (pReference, pReferenceOk) = LinearAlgebra.solveSPD(
    Sparse.toDense(9, poissonPtr, poissonRows, poissonValues)
      + transpose(Sparse.toDense(9, poissonPtr, poissonRows, poissonValues))
      - diagonal({4, 4, 4, 4, 4, 4, 4, 4, 4}),
    [poissonB]);
  (aLColPtr, aLRows, aSlot, aSchedule, aValid) = Cholesky.analyze(arrowFirstPtr, arrowFirstRows, 10, 20);
  (aFactor, aOk, aRegularized) = Cholesky.factor(4, 10, aSlot, aSchedule, arrowFirstValues);
  aX = Cholesky.solve(aLColPtr, aLRows, aFactor, {1, 2, 3, 4});
  (kLColPtr, kLRows, kSlot, kSchedule, kValid) = Cholesky.analyze(kktPtr, kktRows, 6, 10);
  (kFactor, kOk, kRegularized) = Cholesky.factor(3, 6, kSlot, kSchedule, kktValues, {1, 1, -1});
  kX = Cholesky.solve(kLColPtr, kLRows, kFactor, kktB);
  (kReference, kReferenceOk) = LinearAlgebra.solve(kktDense, [kktB]);
  (fFactor, fOk, fRegularized) = Cholesky.factor(3, 6, kSlot, kSchedule, kktValues);
  (rFactor, rOk, rRegularized) = Cholesky.factor(3, 6, kSlot, kSchedule, kktValues, regularization = 1.0e-3);
  (eFactor, eOk, eRegularized) = Cholesky.factor(3, 6, kSlot, kSchedule, kktValues, {0, 0, 0});
  (nOk, nRegularized) = nanPivot();
  (wLColPtr, wLRows, wSlot, wSchedule, wValid) = Cholesky.analyze(kktPtr, kktRows, 6, 9);

  assert(validGood and not validUnsorted and not validRowRange and not validStart and not validDecreasing,
    "isValid misjudged a pattern");
  assert(columns[1] == 2 and columns[2] == 2 and columns[3] == 3,
    "entryColumns did not skip an empty column");
  assert(Tests.Assertions.maxAbsMatrix(expanded - dense) == 0, "toDense differs from the dense matrix");
  assert(max(abs(gathered - values)) == 0, "fromDense did not invert toDense");
  assert(max(abs(product - dense * x3)) == 0, "mulVec differs from the dense product");
  assert(max(abs(transposedProduct - transpose(dense) * x3)) == 0,
    "mulTransposeVec differs from the dense product");
  assert(max(abs(symmetricProduct - symDense * x3)) == 0,
    "symmetricMulVec differs from the dense product");
  assert(Tests.Assertions.maxAbsMatrix(denseProduct - dense * B) == 0,
    "mulDense differs from the dense product");
  assert(colPtrT[1] == 1 and colPtrT[2] == 3 and colPtrT[3] == 5 and colPtrT[4] == 6
    and rowIdxT[1] == 1 and rowIdxT[2] == 3 and rowIdxT[3] == 1 and rowIdxT[4] == 2 and rowIdxT[5] == 3,
    "transpose returned the wrong pattern");
  assert(source[1] == 1 and source[2] == 4 and source[3] == 2 and source[4] == 3 and source[5] == 5,
    "transpose returned the wrong source map");
  assert(Tests.Assertions.maxAbsMatrix(Sparse.toDense(3, {1, 3, 5, 6}, {1, 3, 1, 2, 3}, values[{1, 4, 2, 3, 5}])
    - transpose(dense)) == 0, "the transpose source map does not gather the transposed values");
  assert(slotValid and slot[1] == 5 and slot[2] == 1 and slot[3] == 4 and slot[4] == 3,
    "assemblyMap found the wrong entries");
  assert(not badSlotValid and badSlot[1] == 0, "assemblyMap accepted a triplet outside the pattern");
  assert(max(abs(assembled - {2.5, 0, 0, 0, 5})) == 0,
    "assemble did not sum repeated triplets or skip an unmapped one");
  assert(arrowLastTree[1] == 4 and arrowLastTree[2] == 4 and arrowLastTree[3] == 4 and arrowLastTree[4] == 0,
    "eliminationTree of the last-coupled arrow is wrong");
  assert(arrowFirstTree[1] == 2 and arrowFirstTree[2] == 3 and arrowFirstTree[3] == 4 and arrowFirstTree[4] == 0,
    "eliminationTree of the first-coupled arrow is wrong");
  assert(forestTree[1] == 2 and forestTree[2] == 0 and forestTree[3] == 4 and forestTree[4] == 0,
    "eliminationTree of two blocks is not a forest");
  assert(arrowFirstLnz == 10 and arrowFirstLColPtr[2] == 5 and arrowFirstLColPtr[3] == 8
    and arrowFirstLColPtr[4] == 10 and arrowFirstLRows[5] == 2 and arrowFirstLRows[8] == 3,
    "factorPattern missed the fill of the first-coupled arrow");
  assert(arrowLastLnz == 7 and arrowLastOps == 10 and poissonLnz == 29 and poissonOps == 66,
    "nonzeroCount or operationCount differs from the reference sizes");
  assert(pValid and pOk and pRegularized == 0, "Poisson analysis or factorization failed");
  assert(pReferenceOk and max(abs(pX - pReference[:, 1])) < tolerance,
    "sparse Poisson solve differs from the dense solve");
  assert(max(abs(Sparse.symmetricMulVec(poissonPtr, poissonRows, poissonValues, pX) - poissonB)) < tolerance,
    "sparse Poisson solve leaves a residual");
  assert(aValid and aOk and max(abs(arrowFirstDense * aX - {1, 2, 3, 4})) < tolerance,
    "sparse solve with full fill leaves a residual");
  assert(kValid and kOk and kRegularized == 0, "quasi-definite factorization failed with signs {1, 1, -1}");
  assert(kReferenceOk and max(abs(kX - kReference[:, 1])) < tolerance,
    "quasi-definite sparse solve differs from the dense solve");
  assert(kFactor[6] < 0, "quasi-definite factorization did not keep the negative pivot");
  assert(not fOk and fRegularized == 0 and abs(fFactor[6] - 1.0) == 0,
    "a failed pivot was not reported or not replaced by 1");
  assert(rOk and rRegularized == 1 and abs(rFactor[6] - 1.0e-3) == 0,
    "regularization did not replace the failing pivot");
  assert(eOk and eRegularized == 0 and eFactor[6] == kFactor[6],
    "a negative pivot failed with signs {0, 0, 0}");
  assert(not nOk and nRegularized == 0, "a NaN pivot passed");
  assert(not wValid, "analyze accepted a wrong schedule length");
end SparseLinearAlgebraTests;
