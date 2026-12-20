within Rumoca.Estimation.StrapdownINS.ESKF;

function processNoiseRoot "Assemble the lower-triangular root of the full continuous process covariance"
  input Estimation.StrapdownINS.ProcessNoise noise;
  output Estimation.StrapdownINS.ProcessNoiseCovariance root;
algorithm
  root := zeros(ProcessNoiseLength, ProcessNoiseLength);
  root[1:3, 1:3] := processNoiseLower(noise.gyroscopeRoot_rad_s0p5);
  root[4:6, 4:6] := processNoiseLower(noise.accelerometerRoot_m_s1p5);
  root[7:9, 7:9] := processNoiseLower(noise.gyroscopeBiasRoot_rad_s1p5);
  root[10:12, 10:12] := processNoiseLower(noise.accelerometerBiasRoot_m_s2p5);
end processNoiseRoot;
