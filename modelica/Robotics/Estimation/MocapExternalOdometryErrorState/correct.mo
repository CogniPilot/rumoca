within Robotics.Estimation.MocapExternalOdometryErrorState;
function correct "Pose correction for the mocap geometric error-state EKF"
  input Robotics.Estimation.MocapExternalOdometryErrorState.State predicted;
  input Robotics.Estimation.MocapExternalOdometryErrorState.PoseMeasurement measurement;
  input Robotics.Estimation.MocapExternalOdometryErrorState.PoseMeasurementNoise measurementNoise;
  output Robotics.Estimation.MocapExternalOdometryErrorState.State corrected;
  output Boolean accepted "True when the innovation system was positive definite";
protected
  MeasurementVector residual;
  MeasurementMatrix H;
  MeasurementCovariance R;
  CrossCovariance crossCovariance;
  MeasurementCovariance innovationCovariance;
  Real gainTranspose[6, 12];
  Gain gain;
  TangentVector correction;
  Covariance josephFactor;
  Covariance posteriorCovariance;
  Covariance resetJacobian;
  NominalState predictedNominal;
  NominalState correctedNominal;
algorithm
  predictedNominal := NominalState(
    attitude=predicted.attitude,
    velocity=predicted.velocity,
    position=predicted.position,
    angularVelocity=predicted.angularVelocity);
  residual := poseResidual(
    predictedNominal.attitude,
    predictedNominal.position,
    measurement.attitude,
    measurement.position);
  H := poseMeasurementMatrix();
  R := poseMeasurementCovariance(measurementNoise);

  crossCovariance := Numerics.LinearAlgebra.SymmetricMatrix.mulDense(predicted.covariance, transpose(H));
  innovationCovariance := Numerics.LinearAlgebra.symmetrize(
    H * crossCovariance + R);
  (gainTranspose, accepted) := Numerics.LinearAlgebra.solveSPD(
    innovationCovariance,
    transpose(crossCovariance));

  if accepted then
    gain := transpose(gainTranspose);
    correction := gain * residual;
    correctedNominal := Robotics.Estimation.MocapExternalOdometryErrorState.inject(
      NominalState(
        attitude=predicted.attitude,
        velocity=predicted.velocity,
        position=predicted.position,
        angularVelocity=predicted.angularVelocity),
      correction);
    corrected.attitude := correctedNominal.attitude;
    corrected.velocity := correctedNominal.velocity;
    corrected.position := correctedNominal.position;
    corrected.angularVelocity := correctedNominal.angularVelocity;
    josephFactor := identity(
      TangentLength) - gain * H;
    posteriorCovariance := Numerics.LinearAlgebra.symmetrize(
      Numerics.LinearAlgebra.josephUpdate(
        josephFactor,
        predicted.covariance,
        gain,
        R));
    resetJacobian := identity(TangentLength);
    resetJacobian[1:3, 1:3] :=
      Robotics.LieGroups.SO3.Quat.right_jacobian(correction[1:3]);
    corrected.covariance := Numerics.LinearAlgebra.symmetrize(
      Numerics.LinearAlgebra.transformCovariance(resetJacobian, posteriorCovariance));
  else
    corrected := predicted;
  end if;
end correct;
