within Rumoca.Rendering;
model CloudDensity "Condensation above a lifted base, eroded by turbulent entrainment"
  input Real height, coverage, storm, coarse, fine;
  output Real mass, threshold, envelope, density;
protected
  Real lift, lower, upper, cover, taper, probability;
equation
  lift=min(1,max(0,height/0.23));
  taper=min(1,max(0,(height-0.36)/0.64));
  threshold=0.585+(0.45-coverage)*0.48+0.192*taper*taper
    +0.095*(1-lift*lift*(3-2*lift))-0.085*storm;
  lower=min(1,max(0,height/0.105));
  upper=min(1,max(0,(height-0.83)/0.17));
  cover=min(1,max(0,coverage/0.12));
  envelope=cover*cover*(3-2*cover)*lower*lower*(3-2*lower)*(1-upper*upper*(3-2*upper));
  mass=coarse+fine;
  probability=min(1,max(0,(mass-threshold+0.029)/0.082));
  density=envelope*probability*probability*(3-2*probability);
end CloudDensity;
