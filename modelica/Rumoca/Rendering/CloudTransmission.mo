within Rumoca.Rendering;
model CloudTransmission "Cloud shadow and diffuse skylight occlusion at a receiver"
  input Real sunDepth, skyDepth, solarSine, storm;
  output Real beam, ambient, lighting;
protected
  Real cosine, daylight;
equation
  cosine=min(1,max(0,solarSine/0.16));
  daylight=cosine*cosine*(3-2*cosine);
  beam=exp(-(8.4+3.3*storm)*sunDepth);
  ambient=0.74+0.26*exp(-2.5*skyDepth);
  lighting=1-daylight+daylight*(0.56*ambient+0.44*beam);
end CloudTransmission;
