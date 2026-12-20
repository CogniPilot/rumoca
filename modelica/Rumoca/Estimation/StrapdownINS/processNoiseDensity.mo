within Rumoca.Estimation.StrapdownINS;

function processNoiseDensity "The spectral density R R' of one process-noise root block"
  input Real root[3, 3];
  output Real density[3, 3];
protected
  Real lower[3, 3];
algorithm
  lower := processNoiseLower(root);
  density := lower * transpose(lower);
end processNoiseDensity;
