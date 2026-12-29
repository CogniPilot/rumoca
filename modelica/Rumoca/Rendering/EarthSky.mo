within Rumoca.Rendering;
model EarthSky "Continuous daylight, twilight and moonlit sky above and below a cloud deck"
  input Real rayUp, sunUp, sunCosine, moonCosine, moonlit;
  output Real red, green, blue, day;
protected
  Real s, dusk, gold, blueHour, horizon, dark, direct, lunar, sd, zenith;
equation
  s=min(1,max(0,(sunUp+0.162)/0.426));
  day=s*s*(3-2*s);
  horizon=exp(-6.5*max(0,rayUp));
  zenith=1-horizon;
  sd=max(0,min(1,sunCosine));
  dusk=exp(-abs(sunUp+0.012)*6.3);
  gold=dusk*(0.23+0.77*sd*sd)*exp(-max(0,rayUp)*12);
  blueHour=exp(-abs(sunUp+0.083)*22);
  dark=0.001+0.004*moonlit;
  direct=day*(0.13*exp(-16*(1-sd))+0.46*exp(-149*(1-sd))+2.1*exp(-1250*(1-sd)));
  lunar=moonlit*(0.016*exp(-39*(1-moonCosine))+0.19*exp(-1490*(1-moonCosine)));
  red=day*((0.56+0.053*dusk)*horizon+0.038*zenith)+gold*(0.22+0.57*day)
    +direct+dark*(1+4*horizon)+0.59*lunar;
  green=day*((0.72-0.30*dusk)*horizon+(0.181-0.081*dusk)*zenith)+gold*(0.08+0.18*day)
    +direct*(0.89-0.32*dusk)+dark*(1.8+4.4*horizon)+0.72*lunar;
  blue=day*((0.86-0.54*dusk)*horizon+(0.438-0.16*dusk)*zenith)+blueHour*0.023
    +direct*(0.78-0.52*dusk)+dark*(4+5.7*horizon)+lunar;
end EarthSky;
