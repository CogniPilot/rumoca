// SPDX-License-Identifier: Apache-2.0
package Trainer "Four-seat, single-engine cruise design study"
  constant Real lower[9]={9.8,15.2,0.035,0.012,0.115,7.8,0.57,0.48,0.035};
  constant Real upper[9]={12.4,19,0.14,0.045,0.17,9.1,0.72,0.85,0.075};
  constant Real baseline[9]={0.20,0.85,0.85,0.13,0.90,0.89,0.85,0.85,0.87};
  constant Integer nLimits=27;
  constant Real limits[nLimits]={1157,1157,100.67,115,144,24.7,28.8,3,560,490,0.075,1,1.22,3.61,0.345,0.345,0.18,0.08,0.08,0.75,0.6,1157,0.345,0.08,1157,4.4,0.06};
  constant Integer sense[nLimits]={1,1,1,1,-1,1,1,-1,1,1,1,-1,-1,-1,1,1,-1,-1,-1,1,1,1,1,-1,1,1,-1} "Positive for a maximum";
  function dimensions
    input Real x[:];
    output Real span,area,dihedral,camber,thickness,length,radius,horizontalVolume,verticalVolume;
  protected
    Real d[9];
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
