within Robotics.Estimation.StrapdownINS.UKF;

record State "Nominal strapdown state and local 15-state covariance"
  extends Robotics.Estimation.StrapdownINS.ESKF.NominalState;
  Covariance covariance;
end State;
