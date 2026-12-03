// SPDX-License-Identifier: Apache-2.0
package Trainer "Four-seat, single-engine cruise design study"
  constant Integer baseGrid[3]={20,24,12};
  constant Real domainLo[3]={-6,-9,-3},domainHi[3]={12,9,4.5};
  constant Integer nDesign=12;
  constant Real lower[nDesign]={9.8,15.2,0.035,0.012,0.115,7.8,0.57,0.48,0.035,0.45,-0.012,-0.012};
  constant Real upper[nDesign]={12.4,19,0.14,0.045,0.17,9.1,0.72,0.85,0.075,0.90,0.012,0.012};
  constant Real baseline[nDesign]={0.20,0.85,0.85,0.13,0.90,0.89,0.85,0.85,0.87,1/3,0.5,0.5};
  constant Integer nLimits=27;
  constant Real limits[nLimits]={1157,1157,100.67,115,144,24.7,28.8,3,560,490,0.075,1,1.22,3.61,0.345,0.345,0.18,0.08,0.08,0.75,0.6,1157,0.345,0.08,1157,4.4,0.06};
  constant Integer sense[nLimits]={1,1,1,1,-1,1,1,-1,1,1,1,-1,-1,-1,1,1,-1,-1,-1,1,1,1,1,-1,1,1,-1} "Positive for a maximum";
  constant Real knots[14]={0,0.002,0.008,0.02,0.08,0.18,0.30,0.40,0.55,0.65,0.85,0.95,0.99,1};
  constant Real thicknessKnots[size(knots,1)]={sqrt(k) for k in knots};
  constant Real seedCamber[size(knots,1)]={if k<0.4 then (0.8*k-k*k)/0.16 else (0.2+0.8*k-k*k)/0.36 for k in knots};
  constant Real seedThickness[size(knots,1)]={if k==0 or k==1 then 0 else 10*(.2969*sqrt(k)-.126*k-.3516*k^2+.2843*k^3-.1036*k^4) for k in knots};
  constant Real seedThicknessAtSpar=seedThickness[7];
  constant Real aftMode[size(knots,1)]={if abs(k-.65)<1e-12 then 1 else 0 for k in knots},sparMode[size(knots,1)]={if abs(k-.30)<1e-12 then 1 else 0 for k in knots};
  constant Real camberCurvature[size(knots,1),2]=Rumoca.Polynomials.splineSecondDerivatives(knots,transpose({seedCamber,aftMode}));
  constant Real thicknessCurvature[size(knots,1),2]=Rumoca.Polynomials.splineSecondDerivatives(thicknessKnots,transpose({seedThickness,sparMode}));
  function dimensions
    input Real x[:];
    output Real span,area,dihedral,camber,thickness,length,radius,horizontalVolume,verticalVolume;
  protected
    Real d[nDesign];
  algorithm
    d:=lower+(upper-lower).*x;
    span:=d[1];
    area:=d[2];
    dihedral:=d[3];
    camber:=d[4];
    thickness:=d[5];
    length:=d[6];
    radius:=d[7];
    horizontalVolume:=d[8];
    verticalVolume:=d[9];
  end dimensions;
end Trainer;
