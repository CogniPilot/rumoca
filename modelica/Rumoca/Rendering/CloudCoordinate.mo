within Rumoca.Rendering;
model CloudCoordinate "Wind-advected world coordinates for the two cloud layers"
  input Real east_km, north_km, height "Position and fractional layer height";
  input Real eastDrift_m, northDrift_m "Wind displacement accumulated in simulation time";
  input Real middle "One for the middle layer";
  output Real x, y, z;
protected
  Real east, north, shear;
equation
  // Rotate the storm cells away from the noise lattice. The upper deck
  // has wider cells and a different shear, but follows the same wind.
  east=east_km-eastDrift_m*0.001;
  north=north_km-northDrift_m*0.001;
  shear=height*(0.065+0.10*middle);
  x=(0.512*east+0.173*north)*(1-0.32*middle)+shear+43*middle;
  y=(0.512*north-0.173*east)*(1-0.28*middle)-0.36*shear+43*middle;
  z=4.15+height*1.185+43*middle;
end CloudCoordinate;
