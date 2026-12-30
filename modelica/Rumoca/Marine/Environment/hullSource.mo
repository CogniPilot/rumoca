// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Environment;
function hullSource "Positions and displaced volumes of the hull strips, in world axes"
  input Real x,y,bearing,heel,pitch,xs[7],sep,vol[2,6];
  output Real strips[12,3];
protected
  Real along,across;
  Integer r;
algorithm
  strips:=zeros(12,3);
  for hull in 1:2 loop
    across:=(3-2*hull)*sep*cos(heel);
    for panel in 1:6 loop
      r:=(hull-1)*6+panel;
      along:=.5*(xs[panel]+xs[panel+1])*cos(pitch)+(3-2*hull)*sep*sin(heel)*sin(pitch);
      strips[r,:]:={x+along*cos(bearing)-across*sin(bearing),y+along*sin(bearing)+across*cos(bearing),vol[hull,panel]};
    end for;
  end for;
end hullSource;
