within Robotics.Estimation.MocapExternalOdometryErrorState;
function step "One discrete geometric error-state EKF prediction and optional pose correction"
  input Robotics.Estimation.MocapExternalOdometryErrorState.State previous;
  input Real dt "Prediction interval [s]";
  input Boolean measurementValid;
  input Robotics.Estimation.MocapExternalOdometryErrorState.PoseMeasurement measurement;
  input Robotics.Estimation.MocapExternalOdometryErrorState.ProcessNoise processNoise;
  input Robotics.Estimation.MocapExternalOdometryErrorState.PoseMeasurementNoise measurementNoise;
  output Robotics.Estimation.MocapExternalOdometryErrorState.State next;
  output Boolean correctionAccepted;
protected
  Robotics.Estimation.MocapExternalOdometryErrorState.State predicted;
algorithm
  predicted := Robotics.Estimation.MocapExternalOdometryErrorState.predict(
    previous,
    dt,
    processNoise);
  if measurementValid then
    (next, correctionAccepted) :=
      Robotics.Estimation.MocapExternalOdometryErrorState.correct(
        predicted,
        PoseMeasurement(
          position=measurement.position,
          attitude=measurement.attitude),
        PoseMeasurementNoise(
          attitude=measurementNoise.attitude,
          position=measurementNoise.position));
  else
    next := predicted;
    correctionAccepted := false;
  end if;
end step;
