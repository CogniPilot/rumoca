within Rumoca.Rendering;
model BurnerSample "Reheat duct, viewed through the nozzle and flame holders"
  input Real axial "Distance from the flame holder as a fraction of duct length";
  input Real radial "Fraction of duct diameter";
  input Real billow, eddy "Advected gas noise at two spatial scales";
  input Real strength "Zero for shutdown, one for full reheat";
  output Real red, green, blue, extinction;
protected
  Real r, sheet, inBand, outBand, crown, hot, tongue, taper, energy, wall;
equation
  r=radial+(billow-0.5)*(0.045+0.19*axial)+0.024*(eddy-0.5);
  inBand=(r-0.182-0.064*axial)*31;
  outBand=(r-0.35-0.022*axial)*24;
  crown=(r-0.445)*32;
  sheet=exp(-inBand*inBand)+0.85*exp(-outBand*outBand)+0.52*exp(-crown*crown);
  hot=min(1,max(0,0.54*billow+0.56*eddy-0.08));
  tongue=min(1,max(0,3.6*(hot-0.35)+0.16));
  taper=min(1,max(0,(0.27+0.63*strength+0.32*billow-axial)*5));
  wall=min(1,max(0,32*(0.492-radial)));
  energy=strength*(0.14+1.85*hot*hot)*(0.82+0.9*sheet);
  extinction=wall*taper*taper*(3-2*taper)*strength*(0.025+0.085*strength+
    (0.39+0.84*strength)*sheet)*(0.14+0.96*tongue*tongue);
  red=0.45+3.8*energy;
  green=0.025+0.78*energy*energy;
  blue=0.006+0.095*energy*energy*energy;
end BurnerSample;
