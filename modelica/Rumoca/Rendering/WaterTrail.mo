within Rumoca.Rendering;
model WaterTrail "A narrow strip of entrained air left by one wetted stern"
  input Real run,across,age,strength,pixel;
  output Real height,aftSlope,crossSlope,foam;
protected
  Real timeLeft,life,power,width,soft,core;
equation
  timeLeft=max(0,1-age/9.2);
  life=timeLeft*timeLeft*(3-2*timeLeft);
  power=min(1,max(0,strength))*life;
  // Transverse mixing broadens a single centreline with age. Preserve its
  // integrated coverage when it becomes narrower than a screen pixel.
  width=sqrt(.11^2+.004*age);
  soft=sqrt(width*width+pixel*pixel);
  core=exp(-across*across/(soft*soft))*width/soft;
  height=-.009*power*core*exp(-.6*run);
  aftSlope=-.6*height;
  crossSlope=-2*across*height/(soft*soft);
  foam=power*core/(1+.16*age);
end WaterTrail;
