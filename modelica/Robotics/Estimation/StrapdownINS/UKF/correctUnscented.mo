within Robotics.Estimation.StrapdownINS.UKF;

function correctUnscented
  "Unscented measurement correction in local navigation coordinates"
  input State predicted;
  input Real sigmaMeasurement[:, SigmaCount]
    "Measurement function evaluated at sigma states from predicted covariance";
  input Real measurement[size(sigmaMeasurement, 1)];
  input Real measurementCovariance[size(sigmaMeasurement, 1),
    size(sigmaMeasurement, 1)];
  input Real innovationGate = 0.0;
  output State corrected;
  output Boolean accepted;
  output Integer rejectionReason;
  output Real normalizedInnovationSquared;
protected
  Integer measurementLength = size(sigmaMeasurement, 1);
  Real nominal[16];
  Real sigmaState[16, SigmaCount];
  Real correctedNominal[16];
  Real sigma[TangentLength, SigmaCount];
  Boolean sigmaFactorized;
  Boolean innovationFactorized;
  Boolean inputsUsable;
  Real measurementMean[measurementLength];
  Real measurementDeviation[measurementLength];
  Real stateDeviation[TangentLength];
  Real residual[measurementLength];
  Real innovationPacked[div(measurementLength * (measurementLength + 1), 2)];
  Real crossCovariance[TangentLength, measurementLength];
  Real augmentedRhs[measurementLength, TangentLength + 1];
  Real augmentedSolution[measurementLength, TangentLength + 1];
  Real gain[TangentLength, measurementLength];
  Real correction[TangentLength];
  Real attitudeCorrection;
  Real trustScale;
  Real posteriorPacked[div(TangentLength * (TangentLength + 1), 2)];
  Real correctedCovariance[TangentLength, TangentLength];
algorithm
  nominal := stateVector(predicted);
  (sigma, sigmaFactorized) := sigmaTangents(predicted.covariance);
  for sigmaIndex in 1:SigmaCount loop
    sigmaState[:, sigmaIndex] := injectVector(
      nominal, sigma[:, sigmaIndex]);
  end for;

  measurementMean := zeros(measurementLength);
  for sigmaIndex in 2:SigmaCount loop
    measurementMean := measurementMean
      + SigmaWeight * sigmaMeasurement[:, sigmaIndex];
  end for;
  residual := measurement - measurementMean;
  measurementDeviation := sigmaMeasurement[:, 1] - measurementMean;
  innovationPacked := Numerics.LinearAlgebra.SymmetricMatrix.packSymmetrized(measurementCovariance)
    + Numerics.LinearAlgebra.SymmetricMatrix.weightedOuterProduct(measurementDeviation, CentralCovarianceWeight);
  crossCovariance := zeros(TangentLength, measurementLength);
  for sigmaIndex in 2:SigmaCount loop
    stateDeviation := localErrorVector(nominal, sigmaState[:, sigmaIndex]);
    measurementDeviation := sigmaMeasurement[:, sigmaIndex] - measurementMean;
    crossCovariance := crossCovariance
      + transpose({SigmaWeight * stateDeviation}) * {measurementDeviation};
    innovationPacked := innovationPacked
      + Numerics.LinearAlgebra.SymmetricMatrix.weightedOuterProduct(measurementDeviation, SigmaWeight);
  end for;
  augmentedRhs := zeros(measurementLength, TangentLength + 1);
  augmentedRhs[:, 1:TangentLength] := transpose(crossCovariance);
  augmentedRhs[:, TangentLength + 1] := residual;
  (augmentedSolution, innovationFactorized) := Numerics.LinearAlgebra.SymmetricMatrix.solveMatrix(
    innovationPacked, augmentedRhs);
  normalizedInnovationSquared := residual
    * augmentedSolution[:, TangentLength + 1];

  inputsUsable := true;
  for row in 1:measurementLength loop
    inputsUsable := inputsUsable
      and abs(residual[row]) < Robotics.Estimation.StrapdownINS.ESKF.FiniteMagnitudeLimit
      and measurementCovariance[row, row] > 0.0;
    for column in 1:measurementLength loop
      inputsUsable := inputsUsable
        and abs(measurementCovariance[row, column])
          < Robotics.Estimation.StrapdownINS.ESKF.FiniteMagnitudeLimit;
    end for;
  end for;
  accepted := sigmaFactorized and innovationFactorized and inputsUsable
    and normalizedInnovationSquared >= 0.0
    and normalizedInnovationSquared
      < Robotics.Estimation.StrapdownINS.ESKF.FiniteMagnitudeLimit
    and (innovationGate <= 0.0 or normalizedInnovationSquared
      <= innovationGate * measurementLength);
  rejectionReason := if accepted then
      Robotics.Estimation.StrapdownINS.CorrectionAccepted
    elseif not inputsUsable then
      Robotics.Estimation.StrapdownINS.CorrectionRejectedCovarianceUnusable
    elseif not sigmaFactorized or not innovationFactorized then
      Robotics.Estimation.StrapdownINS.CorrectionRejectedFactorization
    else Robotics.Estimation.StrapdownINS.CorrectionRejectedGate;

  if accepted then
    gain := transpose(augmentedSolution[:, 1:TangentLength]);
    correction := gain * residual;
    attitudeCorrection := sqrt(correction[7:9] * correction[7:9]);
    trustScale := if attitudeCorrection
        > Robotics.Estimation.StrapdownINS.ESKF.MaxAttitudeCorrection_rad then
      Robotics.Estimation.StrapdownINS.ESKF.MaxAttitudeCorrection_rad
        / attitudeCorrection else 1.0;
    gain := cat(1, gain[1:6, :], trustScale * gain[7:9, :],
      gain[10:TangentLength, :]);
    correction := gain * residual;
    correctedNominal := injectVector(
      nominal, correction);
    // The attitude trust region row-scales the optimal unscented gain. Once
    // modified it is an arbitrary gain, so P-K*S*K' is no longer the valid
    // covariance update. Use the general form driven by the same gain that
    // generated the applied state correction.
    posteriorPacked := Numerics.LinearAlgebra.SymmetricMatrix.packSymmetrized(predicted.covariance)
      - Numerics.LinearAlgebra.SymmetricMatrix.crossSum(gain, crossCovariance)
      + Numerics.LinearAlgebra.SymmetricMatrix.transform(gain, innovationPacked);
    correctedCovariance := Numerics.LinearAlgebra.symmetrize(
      Robotics.Estimation.StrapdownINS.ESKF.conjugateReset(
        Robotics.LieGroups.SE23.Quat.right_jacobian(correction[1:9]),
        Numerics.LinearAlgebra.SymmetricMatrix.unpack(TangentLength, posteriorPacked)));
  else
    correctedNominal := nominal;
    correctedCovariance := predicted.covariance;
  end if;
  corrected := State(
    positionWorldEnu_m=correctedNominal[1:3],
    velocityWorldEnu_m_s=correctedNominal[4:6],
    quaternionWorldBody=correctedNominal[7:10],
    gyroscopeBiasBodyFlu_rad_s=correctedNominal[11:13],
    accelerometerBiasBodyFlu_m_s2=correctedNominal[14:16],
    covariance=correctedCovariance);
end correctUnscented;
