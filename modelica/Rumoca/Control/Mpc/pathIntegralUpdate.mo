within Rumoca.Control.Mpc;
function pathIntegralUpdate "MPPI update for a batch of scored Gaussian control perturbations"
  input Real plan[:],nominalOffset[size(plan,1)] "Nominal offset from the Gaussian reference";
  input Real noise[:,size(plan,1)],cost[size(noise,1)],sigma[size(plan,1)],temperature;
  output Real next[size(plan,1)];
protected
  Real loss[size(noise,1)],weights[size(noise,1)];
algorithm
  assert(size(noise,1)>0 and temperature>0 and min(sigma)>0,"MPPI needs samples, positive exploration scales and positive temperature");
  for k in 1:size(noise,1) loop
    loss[k]:=cost[k]+temperature*sum(nominalOffset[j]*noise[k,j]/sigma[j]^2 for j in 1:size(plan,1));
  end for;
  weights:={exp((min(loss)-loss[k])/temperature) for k in 1:size(noise,1)};
  for j in 1:size(plan,1) loop
    next[j]:=plan[j]+sum(weights.*noise[:,j])/sum(weights);
  end for;
  annotation(Documentation(info="<html><p>Finite-sample path-integral update for diagonal Gaussian exploration. Costs are supplied by the system rollout. Subtracting the minimum loss before exponentiation keeps the weights finite for large common offsets. See Williams, Aldrich and Theodorou (2017), <a href='https://doi.org/10.2514/1.G001921'>Model Predictive Path Integral Control: From Theory to Parallel Computation</a>.</p></html>"));
end pathIntegralUpdate;
