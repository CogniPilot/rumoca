// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
function residualFeatures "Alternative corrections to a fitted log-time model"
  input Real analytic[32] "Resource calibration basis from basis";
  input Real hidden[32] "Shared tanh units from basis";
  output Real localTerms[32] "Piecewise linear encoding of bounded resource ratios";
  output Real expertTerms[32] "Smooth mixture of issue, memory, latency and dispatch terms";
protected
  Real ratio[6];
  Real total;
algorithm
  // The first four ratios express time pressure. The final two express
  // the inactive fraction and resident warp fraction of the deployment.
  ratio := {analytic[2],analytic[3],analytic[4],analytic[5],analytic[8],analytic[9]};
  total := max(1e-12,ratio[1]+ratio[2]+ratio[3]+ratio[4]);
  localTerms[1] := 1;
  for j in 1:6 loop
    for k in 1:5 loop
      localTerms[5*(j-1)+k+1] := min(1,max(0,5*ratio[j]-(k-1)));
    end for;
  end for;
  localTerms[32] := analytic[7];

  // Fit four readouts jointly through fixed gates. Every comparison has
  // the same number of fitted coefficients, including the shared terms.
  expertTerms[1] := 1;
  for j in 1:4 loop
    for k in 1:7 loop
      expertTerms[7*(j-1)+k+1] := hidden[7*(j-1)+k+1]*ratio[j]/total;
    end for;
  end for;
  for k in 30:32 loop
    expertTerms[k] := hidden[k];
  end for;
end residualFeatures;
