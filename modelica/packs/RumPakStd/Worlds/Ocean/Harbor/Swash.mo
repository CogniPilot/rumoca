// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
package Swash "Fit a transect to the first beach reached by the breaking wave"
  model Bank "Shorten probes where a projecting point faces the opposite bank"
    input Real x,y,cx,cy,tide;
    output Real dx,dy,radius,limit,stride,iterations,high;
  equation
    dx=cx-x;
    dy=cy-y;
    radius=sqrt(dx^2+dy^2);
    limit=noEvent(if dy>16 and dx> -12 then min(14,radius) else radius);
    stride=noEvent(if dy>16 and dx> -12 then .4 else radius);
    iterations=13;
    high=tide+.93;
  end Bank;

  model Probe "Terrain is local to the survey centre. Mesh positions are world coordinates."
    input Real dx,dy,radius,x,y,d;
    output Real u,v,east,north;
  protected
    Real t;
  equation
    t=d/max(1e-9,radius);
    u=(t-1)*dx;
    v=(t-1)*dy;
    east=x+dx*d/max(1e-9,radius);
    north=y+dy*d/max(1e-9,radius);
  end Probe;

  model Bracket
    input Real lo,hi,mid,height,level;
    output Real lower,upper,above;
  equation
    above=noEvent(if height>=level then 1 else 0);
    lower=noEvent(if above>0 then lo else mid);
    upper=noEvent(if above>0 then mid else hi);
  end Bracket;

  model Sample
    input Real lo,hi,j,steps;
    output Real mid,d;
  equation
    mid=(lo+hi)*.5;
    d=hi*j/max(1,steps);
  end Sample;
  annotation(Documentation(info="<html>
<p>The beach transect follows the first bank reached by a breaking wave.
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.Swash.Probe\">Probe</a> returns local
survey coordinates for terrain lookup and world east and north coordinates for the
corresponding mesh point.</p>
<p><a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.Swash.Bracket\">Bracket</a> reduces
the interval around the waterline. A midpoint at or above the water level becomes the
upper bound.</p>
</html>"));
end Swash;
