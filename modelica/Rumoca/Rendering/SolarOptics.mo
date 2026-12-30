within Rumoca.Rendering;
model SolarOptics "Solar diffraction, scatter and internal reflections in camera tangent coordinates"
  input Real radius, angle, axial, across, eccentricity, solarSine, pixel, sourceX, sourceY;
  output Real red, green, blue, disc;
protected
  Real altitude, warm, sun, blade, wings, spokes, halo, streak, offAxis, bloom, greenGhost, redGhost, rim, reflectance;
equation
  altitude=min(1,max(0,(solarSine+0.005)/0.028));
  warm=exp(-7*max(0,solarSine));
  sun=altitude*altitude*(3-2*altitude);
  disc=min(1,max(0,0.5+(0.00465-radius)/max(0.00004,pixel)));
  blade=angle+0.19+0.37*sin(3.5*sourceX)+0.21*sin(4*sourceY+sourceX);
  wings=0.54+0.23*cos(3*blade-0.52)+0.17*sin(5*blade+0.4);
  spokes=wings*exp(-590*radius*abs(sin(3*blade+0.13*sin(2*blade))))
    +0.25*exp(-760*radius*abs(sin(2*blade+0.21)));

  halo=0.38*exp(-21*radius)+1.85*exp(-125*radius);
  streak=0.61*spokes*exp(-radius*(23-13*wings));
  bloom=sun*(3.8*disc+halo+streak+0.21*exp(-8*radius));
  offAxis=min(1,eccentricity*3.8);
  greenGhost=sqrt(((axial+0.43*eccentricity)*(axial+0.43*eccentricity))+(across*across));
  redGhost=sqrt(((axial+1.24*eccentricity)*(axial+1.24*eccentricity))+(across*across));
  rim=exp(-34000*((redGhost-0.054)*(redGhost-0.054)));
  reflectance=sun*offAxis;
  red=bloom+reflectance*(0.043*rim+0.038*exp(-360*(redGhost*redGhost))+0.014*exp(-1400*(greenGhost*greenGhost)));
  green=bloom*(0.96-0.26*warm)+reflectance*(0.022*rim+0.066*exp(-4100*(greenGhost*greenGhost))+0.025*exp(-380*(redGhost*redGhost)));
  blue=bloom*(0.9-0.67*warm)+reflectance*(0.01*rim+0.062*exp(-5600*(greenGhost*greenGhost))+0.028*exp(-560*(redGhost*redGhost)));
end SolarOptics;
