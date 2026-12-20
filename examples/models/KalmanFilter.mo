model KalmanFilter
  "A constant-velocity target tracked by a linear Kalman filter from sampled position measurements"
  import Rumoca.Estimation.LinearKalman;
  constant Real dt = 0.1 "Filter period; matches Clock(1, 10) [s]";
  parameter Integer predictsPerMeasurement = 10
    "Filter steps between position measurements";
  parameter Real accelerationNoise = 0.05
    "White-acceleration spectral density the filter assumes [m2/s3]";
  parameter Real measurementVariance = 0.25 "Position measurement variance [m2]";
  parameter Real F[2, 2] = [1, dt; 0, 1] "Constant-velocity transition";
  parameter Real Q[2, 2] = accelerationNoise * [dt^3 / 3, dt^2 / 2; dt^2 / 2, dt]
    "Process noise covariance of one step";
  parameter Real H[1, 2] = [1, 0] "Position is measured";
  parameter Real R[1, 1] = [measurementVariance];

  Real position(start = 0, fixed = true) "True position [m]";
  Real velocity(start = 1, fixed = true) "True velocity [m/s]";
  output Real measuredPosition "Last position measurement [m]";
  output Real estimatedPosition "Estimated position [m]";
  output Real estimatedVelocity "Estimated velocity [m/s]";
  output Real covarianceTrace "trace(P): grows at each predict, drops at each measurement";

protected
  Clock tick = Clock(1, 10);
  Integer step(start = 0) "Filter steps taken";
  Boolean measured "A position measurement arrives at this step";
  Real z(start = 0) "Position sensor reading at this step [m]";
  Real lastMeasurement(start = 0) "Most recent measurement the filter used [m]";
  Real x[2](start = {0, 0}) "Estimate: position, velocity";
  Real P[2, 2](start = [4, 0; 0, 1]) "Estimate covariance";
  Real xPredicted[2];
  Real PPredicted[2, 2];
  Real xUpdated[2];
  Real PUpdated[2, 2];
  Boolean accepted;
  Real positionEstimate "Clocked estimate of the position [m]";
  Real velocityEstimate "Clocked estimate of the velocity [m/s]";
  Real traceP "Clocked trace(P)";

equation
  der(position) = velocity;
  der(velocity) = 0;
  when tick then
    step = previous(step) + 1;
    measured = mod(step, predictsPerMeasurement) == 0;
    // Deterministic stand-in for sensor noise: 0.5 m RMS, the standard
    // deviation the filter assumes (measurementVariance = 0.25 m2).
    z = sample(position, tick) + sin(2.3 * step) * cos(0.7 * step);
    (xPredicted, PPredicted) = LinearKalman.predict(F, Q, previous(x), previous(P));
    // The update is evaluated every step and used only on measurement steps:
    // equations in a clocked partition define every variable at every tick.
    (xUpdated, PUpdated, accepted) = LinearKalman.update(H, R, {z}, xPredicted, PPredicted);
    assert(not measured or accepted, "innovation covariance H*P*H' + R is not positive definite");
    lastMeasurement = if measured then z else previous(lastMeasurement);
    x = if measured then xUpdated else xPredicted;
    P = if measured then PUpdated else PPredicted;
    positionEstimate = x[1];
    velocityEstimate = x[2];
    traceP = P[1, 1] + P[2, 2];
  end when;
  measuredPosition = hold(lastMeasurement);
  estimatedPosition = hold(positionEstimate);
  estimatedVelocity = hold(velocityEstimate);
  covarianceTrace = hold(traceP);
end KalmanFilter;
