within Robotics.Estimation.MocapExternalOdometryErrorState;
record State "Complete geometric error-state EKF state"
  extends Robotics.Estimation.MocapExternalOdometryErrorState.NominalState;
  Covariance covariance
    "Full tangent covariance ordered {attitude, velocity, position, angular velocity}";
end State;
