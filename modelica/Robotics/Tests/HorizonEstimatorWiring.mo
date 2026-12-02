within Robotics.Tests;

model HorizonEstimatorWiring
  "The same fusion horizon carries an ESKF and a manifold UKF unchanged"

  model Harness "One filter behind the shared horizon"
    // The filter is chosen by modifying this component from a specialising
    // model below, not by a replaceable slot on the harness that forwards into
    // the horizon. Forwarding one replaceable class into another cannot be
    // checked against the constraining type by the compiler this corpus is
    // pinned to, and a redeclaration that names the filter directly is both
    // accepted and easier to read.
    Robotics.Estimation.FusionHorizon.HorizonEstimator estimator(
      samplePeriod=0.00125,
      fusionPeriod_s=0.01,
      fusionHorizon_s=0.05,
      // The declared source delay has to match the horizon this harness runs,
      // not the flight one the block defaults to. Left at the default, a 50 ms
      // horizon in front of a source declared to arrive 110 ms late is a
      // configuration the block refuses, and this model would carry it
      // unnoticed because it is gated at translation and never simulated.
      maximumSourceDelay_s=0.04,
      horizonJitterMargin_s=0.01,
      mocapPeriod_s=0.01);
  equation
    // A vehicle at rest, level, at the local origin, with motion capture
    // arriving 40 ms late: inside the 50 ms horizon by the declared margin, so
    // it is queued and delivered at the fusion instant its own timestamp
    // names, with a residual under one release window rather than the whole
    // transport latency.
    //
    // It used to be stamped at the horizon exactly, `time - fusionHorizon_s`,
    // with a comment saying its age was therefore zero. That was true and it
    // was the only reason any aiding reached the filter at all: the harness
    // was hand-aligning the measurement because nothing else did. A packet
    // stamped exactly at the horizon now lands in the band where it arrives
    // already ripe and cannot be delivered until the next release, so it would
    // be discarded as stale.
    estimator.reset = false;
    estimator.angularVelocityMeasuredBodyFlu_rad_s = zeros(3);
    estimator.specificForceMeasuredBodyFlu_m_s2 = {0.0, 0.0, 9.81};
    estimator.mocap.valid = true;
    estimator.mocap.fresh = true;
    estimator.mocap.timestamp_s = time - 0.04;
    estimator.mocap.positionWorldEnu_m = zeros(3);
    estimator.mocap.quaternionWorldBody = {1.0, 0.0, 0.0, 0.0};
    estimator.mocap.positionCovarianceWorld_m2 = identity(3) * 1.0e-4;
    estimator.mocap.attitudeCovarianceBody_rad2 = identity(3) * 1.0e-4;
    estimator.gps.valid = false;
    estimator.gps.fresh = false;
    estimator.gps.positionValid = false;
    estimator.gps.velocityValid = false;
    estimator.gps.timestamp_s = time;
    estimator.gps.geodetic_deg_m = zeros(3);
    estimator.gps.positionWorldEnu_m = zeros(3);
    estimator.gps.velocityWorldEnu_m_s = zeros(3);
    estimator.gps.positionCovarianceWorld_m2 = identity(3);
    estimator.gps.velocityCovarianceWorld_m2_s2 = identity(3);
    estimator.magnetometer.valid = false;
    estimator.magnetometer.fresh = false;
    estimator.magnetometer.timestamp_s = time;
    estimator.magnetometer.magneticFieldBodyFlu_T =
      estimator.filter.localMagneticFieldWorldEnu_T;
    estimator.magnetometer.covarianceBody_T2 = identity(3) * 1.0e-12;
    estimator.barometer.valid = false;
    estimator.barometer.fresh = false;
    estimator.barometer.timestamp_s = time;
    estimator.barometer.altitudeWorldEnu_m = 0.0;
    estimator.barometer.variance_m2 = 1.0;
    estimator.opticalFlow.valid = false;
    estimator.opticalFlow.fresh = false;
    estimator.opticalFlow.timestamp_s = time;
    estimator.opticalFlow.integratedLineOfSight_rad = zeros(2);
    estimator.opticalFlow.integratedLineOfSightCovariance_rad2 = identity(2);
    estimator.opticalFlow.integratedGyroscopeBodyFlu_rad = zeros(3);
    estimator.opticalFlow.integratedGyroscopeCovariance_rad2 = identity(3);
    estimator.opticalFlow.integrationTime_s = 0.01;
    estimator.opticalFlow.groundDistance_m = 1.0;
    estimator.opticalFlow.groundDistanceVariance_m2 = 0.01;
    estimator.opticalFlow.quality = 1.0;
  end Harness;

  // The generality claim, exercised rather than asserted in prose. Nothing in
  // Robotics.Estimation.FusionHorizon changes across this line: the ring, the
  // composition, the re-base, and the published boundary are the same code and
  // only the block behind the horizon differs. If the interface had leaked an
  // error-state, a covariance, or a sigma point, this redeclaration would not
  // translate.
  model UkfHarness "The same harness with the manifold UKF behind the horizon"
    extends Harness(estimator(
      redeclare block FilterModel = Robotics.Estimation.StrapdownINS.UKF.Estimator));
  end UkfHarness;

  Harness eskf;
  UkfHarness ukf;

  annotation(experiment(StartTime=0.0, StopTime=0.1,
    Tolerance=1.0e-8, Interval=0.00125),
    Documentation(info="<html>
    <p>Translated by OpenModelica; neither simulated by OpenModelica nor lowered
    by Rumoca, and both limitations are upstream of this package. A model
    containing a bare <code>Robotics.Estimation.StrapdownINS.PartialEstimator</code>
    cannot be built by OpenModelica at all -- an independent subset of the
    flattened estimator is reported over-determined by nineteen equations --
    and the existing <code>Robotics.Tests.StrapdownEstimatorInterfaceTests</code> fails
    identically on an untouched tree, which is why it too is compiled and never
    simulated. That limitation is upstream of this package and is recorded here
    so the next reader does not mistake a translation-only gate for a design
    choice.</p>
    <p>Rumoca reports the composed model unbalanced by twenty-eight equations,
    fourteen per harness. <b>That is not the same class of imbalance</b>, and an
    earlier version of this note said it was. It is not about a bare estimator:
    the bare <code>PartialEstimator</code> lowers, the concrete ESKF lowers, the
    concrete UKF lowers, and <code>Robotics.Estimation.FusionHorizon.OutputPredictor</code>
    lowers all the way to galec-production, which is the gate
    <code>tools/ci.py</code> runs on it. What does not lower is any block that
    holds a navigation estimator as a SUB-COMPONENT and passes the aiding
    connectors through to it, and the number is the same fourteen for both
    filters and unchanged by consuming the estimator's outputs.</p>
    <p>The cause is pinned down rather than left as a class: Rumoca does not
    count the BOOLEAN components of a sub-block's input connector among the
    unknowns, while the whole-record pass-through equality still contributes
    their equations. <code>Robotics.Avionics.PartialNavigationEstimator</code> declares
    six input connectors carrying fourteen Booleans between them, so a wrapper
    around one estimator is over by fourteen and this model, which holds two, is
    over by twenty-eight. Nothing in
    <code>Robotics.Estimation.FusionHorizon</code> is implicated, and the fix is
    upstream.</p>
    </html>"));
end HorizonEstimatorWiring;
