within RumPakStd.Worlds.Labs.AucklandTwistedWindTunnel.PressureRig;
block PressureTaps "Virtual static pressure taps on both faces of the two sails"
  input Real corners[40,4,3], lee[40], windward[40];
  input Real chord[83]={0.028,0.055,0.106,0.129,0.162,0.21,0.25,0.315,0.366,0.48,0.587,0.699,0.793,0.9,
    0.04,0.08,0.21,0.27,0.37,0.49,0.63,0.77,0.91,
    0.03,0.06,0.11,0.19,0.31,0.51,0.69,0.9,
    0.09,0.16,0.23,0.31,0.5,0.7,0.9,
    0.03,0.08,0.13,0.18,0.28,0.33,0.37,0.43,0.51,0.61,0.71,0.81,0.96,
    0.05,0.09,0.15,0.2,0.26,0.31,0.36,0.42,0.52,0.6,0.71,0.91,0.96,
    0.06,0.11,0.17,0.23,0.29,0.36,0.42,0.54,0.66,0.82,0.97,
    0.03,0.09,0.2,0.28,0.37,0.45,0.6,0.78} "Tap x/c ordered by sail and height";
  output Real cp[83,2] "Predicted lee and windward pressure coefficients";
protected
  constant Integer tapBand[83]={
    1,1,1,1,1,1,1,1,1,1,1,1,1,1,
    2,2,2,2,2,2,2,2,2,
    3,3,3,3,3,3,3,3,
    4,4,4,4,4,4,4,
    5,5,5,5,5,5,5,5,5,5,5,5,5,
    6,6,6,6,6,6,6,6,6,6,6,6,6,
    7,7,7,7,7,7,7,7,7,7,7,
    8,8,8,8,8,8,8,8} "Workbook section of each pressure reading";
  constant Integer base[8]={1,5,9,13,21,25,29,33};
  Real spanWeight[8];
  function sampleTap
    input Real field[40],xi,spanWeight;
    input Integer base;
    output Real value;
  protected
    Integer col;
    Real f,x;
  algorithm
    // Panel centers range from x/c=0.125 to 0.875. Hold the nearest
    // center value outside that range, where the lattice has no resolution.
    x:=max(0,min(3,4*xi-.5));
    col:=min(2,integer(floor(x)));
    f:=x-col;
    value:=(1-spanWeight)*((1-f)*field[base+col]+f*field[base+col+1])
      +spanWeight*((1-f)*field[base+4+col]+f*field[base+5+col]);
  end sampleTap;
equation
  for band in 1:8 loop
    spanWeight[band]=(corners[base[band],4,3]-corners[base[band],1,3])/
      (corners[base[band]+4,4,3]-corners[base[band],1,3]);
  end for;
  for tap in 1:83 loop
    cp[tap,1]=sampleTap(lee,chord[tap],spanWeight[tapBand[tap]],base[tapBand[tap]]);
    cp[tap,2]=sampleTap(windward,chord[tap],spanWeight[tapBand[tap]],base[tapBand[tap]]);
  end for;
end PressureTaps;
