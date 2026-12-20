within Rumoca.Tests;

block PreintegrationNoiseReplay
  "Held-input covariance used by preintegrated prediction"
  input Real angularVelocity[3];
  input Real specificForce[3];
  input Real interval_s;
  input Real gyroscopeDensity;
  input Real accelerometerDensity;
  output Real covariance[15, 15](each start=0, each fixed=true);
algorithm
  when sample(0, 0.01) then
    covariance := Estimation.StrapdownINS.ESKF.discreteProcessCovariance(
      Estimation.StrapdownINS.ESKF.continuousTransition(
        angularVelocity, specificForce),
      Estimation.StrapdownINS.ESKF.noiseInputMatrix(),
      Estimation.StrapdownINS.ESKF.processNoiseMatrix(
        Estimation.StrapdownINS.ProcessNoise(
          gyroscopeRoot_rad_s0p5=sqrt(gyroscopeDensity) * identity(3),
          accelerometerRoot_m_s1p5=sqrt(accelerometerDensity) * identity(3),
          gyroscopeBiasRoot_rad_s1p5=zeros(3, 3),
          accelerometerBiasRoot_m_s2p5=zeros(3, 3))),
      interval_s);
  end when;
end PreintegrationNoiseReplay;
