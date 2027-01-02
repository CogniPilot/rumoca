within Rumoca.NeuralNetworks.Examples.Trellis2;
function guidedEulerStep "Advance one object's latent tokens using conditional flow velocities"
  input Real latent[:,:] "Active token by channel";
  input Real positive[size(latent,1),size(latent,2)] "Image-conditioned velocity";
  input Real negative[size(latent,1),size(latent,2)] "Unconditional velocity";
  input Real t;
  input Real nextTime;
  input Real guidance;
  input Real rescale;
  input Real interval[2];
  input Real sigmaMin = 1e-5;
  output Real nextLatent[size(latent,1),size(latent,2)];
protected
  Integer n = size(latent,1)*size(latent,2);
  Real velocity[size(latent,1),size(latent,2)];
  Real clean[size(latent,1),size(latent,2)];
  Real conditional[size(latent,1),size(latent,2)];
  Real sigma;
  Real positiveSpread;
  Real guidedSpread;
algorithm
  assert(n > 0 and t >= nextTime and nextTime >= 0 and t <= 1, "Invalid latent or sampling time");
  assert(rescale >= 0 and rescale <= 1 and sigmaMin > 0 and sigmaMin < 1, "Invalid guidance rescale or noise floor");
  velocity := positive;
  if t >= interval[1] and t <= interval[2] and guidance <> 1 then
    velocity := negative + guidance*(positive-negative);
    if rescale > 0 and guidance <> 0 then
      sigma := sigmaMin + (1-sigmaMin)*t;
      conditional := (1-sigmaMin)*latent - sigma*positive;
      clean := (1-sigmaMin)*latent - sigma*velocity;
      positiveSpread := sum((conditional.-sum(conditional)/n).^2);
      guidedSpread := sum((clean.-sum(clean)/n).^2);
      assert(guidedSpread > 0, "Cannot rescale constant guided predictions");
      // The sample variance denominators cancel in this ratio.
      clean := ((1-rescale) + rescale*sqrt(positiveSpread/guidedSpread))*clean;
      velocity := ((1-sigmaMin)*latent-clean)/sigma;
    end if;
  end if;
  nextLatent := latent + (nextTime-t)*velocity;
  annotation(Documentation(info="<html>
<p>Supply nonempty token-by-channel matrices of equal shape and times with <code>0 &lt;=
nextTime &lt;= t &lt;= 1</code>. Inside the closed interval the velocity is the unconditional
prediction plus the guidance factor times the difference between predictions. Outside it, the
conditional prediction alone applies. A positive rescale can require nonzero spread in the
guided clean prediction. The Euler increment uses the signed difference <code>nextTime -
t</code>.</p>
</html>"));
end guidedEulerStep;
