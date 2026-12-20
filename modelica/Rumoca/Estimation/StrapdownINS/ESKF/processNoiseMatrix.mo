within Rumoca.Estimation.StrapdownINS.ESKF;

function processNoiseMatrix "Assemble the full continuous process covariance Q = R R'"
  input Estimation.StrapdownINS.ProcessNoise noise;
  output Estimation.StrapdownINS.ProcessNoiseCovariance covariance;
algorithm
  covariance := zeros(ProcessNoiseLength, ProcessNoiseLength);
  covariance[1:3, 1:3] := processNoiseDensity(noise.gyroscopeRoot_rad_s0p5);
  covariance[4:6, 4:6] := processNoiseDensity(noise.accelerometerRoot_m_s1p5);
  covariance[7:9, 7:9] := processNoiseDensity(noise.gyroscopeBiasRoot_rad_s1p5);
  covariance[10:12, 10:12] := processNoiseDensity(noise.accelerometerBiasRoot_m_s2p5);
end processNoiseMatrix;
