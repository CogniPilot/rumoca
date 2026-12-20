within Rumoca.Estimation.StrapdownINS;

record ProcessNoise "Continuous-time process noise, given as roots of its spectral densities"
  Real gyroscopeRoot_rad_s0p5[3, 3];
  Real accelerometerRoot_m_s1p5[3, 3];
  Real gyroscopeBiasRoot_rad_s1p5[3, 3];
  Real accelerometerBiasRoot_m_s2p5[3, 3];
  annotation(Documentation(info = "<html>
    <h4>Continuous noise specification</h4>
<p>Each 3 by 3 matrix is a lower-triangular root R of a continuous-time
covariance spectral density Q = R R<sup>T</sup>, not a sample variance. Only
the lower triangle is read, so every value of the record describes a positive
semidefinite Q. Gyroscope, accelerometer and their bias random walks have
different physical units, stated in the field names: rad/s<sup>0.5</sup>,
m/s<sup>1.5</sup>, rad/s<sup>1.5</sup> and m/s<sup>2.5</sup>.</p>
<p>For an independent axis with amplitude density n, enter n on the
corresponding diagonal. Prediction performs the time integration; do not
multiply by the filter interval again when constructing this record. A
cross-axis correlation is entered below the diagonal of the root. Initial state
uncertainty is configured separately through
<a href=\"modelica://Rumoca.Estimation.StrapdownINS.InitialVariances\">InitialVariances</a>.</p>
    </html>"));
end ProcessNoise;
