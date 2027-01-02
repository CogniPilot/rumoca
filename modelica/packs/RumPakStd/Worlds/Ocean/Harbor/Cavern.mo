// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
package Cavern "One surveyed shell supplies acoustic returns, ceiling contact and the visible rock"
  model Survey "Local east, north and up in metres"
    output Real armRoot[2]={-35.30,-27.25};
    output Real entrance[3]={-29,-30,-46.1}, lair[3]={-32,-30,-45.7};
    output Real triggerRadius=1.15;
    output Real approach[3]={-27.50,-30,-45.15}, heading=3.141592653589793;
    output Real arcs=16;
    output Real rings[14,6]=[
      -29.05,-30.00,2.03,3.19,.78,0; -29.55,-29.91,2.23,3.40,1.02,0;
      -30.40,-30.11,2.48,3.62,1.29,0; -31.32,-30.06,2.63,3.74,1.55,0;
      -32.32,-29.92,2.48,3.59,1.81,0; -33.22,-29.83,1.87,2.88,1.84,0;
      -34.15,-29.66,1.54,2.91,.97,.18; -34.90,-29.10,1.30,2.87,.82,.61;
      -35.35,-28.20,1.26,2.85,.71,1.12; -35.42,-27.05,1.33,3.02,.76,1.55;
      -35.12,-25.90,1.47,3.18,.88,1.91; -34.47,-24.96,1.50,3.12,.83,2.24;
      -33.74,-24.28,1.11,2.39,.71,2.41; -33.12,-23.83,.55,1.37,.56,2.50] "East, north, half-width, clear height, thickness and bend";
  end Survey;

  model Shell "Bed probes and relief for both sides of a single arch sample"
    input Real k,j,arcs,last,x,y,r,h,thick,bend;
    output Real xi,yi,probeY,zi,innerTint,xo,yo,zo,outerTint;
  protected
    Real a,c,s,joint,side,radial,axial;
  equation
    a=3.141592653589793*j/arcs;
    c=cos(a);
    s=max(0,sin(a));
    joint=.12*sin(4.78*k+1.17*j)+.066*cos(2.27*k+.81*j);
    side=(r+.34*joint)*c;
    xi=x+joint*noEvent(if k<.5 then 1.7 else .71)*cos(bend)+side*sin(bend);
    yi=y-joint*.71*sin(bend)+side*cos(bend);
    probeY=noEvent(if k<6 then y else yi);
    zi=s^.76*(h+.14*sin(2.34*k-1.68*j));
    innerTint=.42+.19*s+.06*sin(j*.83+k);
    radial=(r+thick*(1.32+.13*sin(j*.87))+joint*.9)*c;
    axial=noEvent(if k<.5 then .48 elseif k>=last then -.48 else 0)+joint*1.5;
    xo=x+axial*cos(bend)+radial*sin(bend);
    yo=y-axial*sin(bend)+radial*cos(bend);
    zo=s^.61*(h+thick+joint);
    outerTint=.85+.11*cos(j*1.9+k*.73);
  end Shell;

  model Tip "Close the blind end of the passage"
    input Real x,y,bend,exterior;
    output Real east,north,tint;
  protected
    Real extension;
  equation
    extension=noEvent(if exterior>0 then 1.05 else .4);
    east=x-extension*cos(bend);
    north=y+extension*sin(bend);
    tint=noEvent(if exterior>0 then .81 else .42);
  end Tip;

  model Rock
    input Real bed,rise,tint,exterior,cap;
    output Real altitude,red,green,blue;
  equation
    altitude=bed-noEvent(if cap>0 then .18 elseif exterior>0 then .41 else .24)+rise;
    red=tint*.88;
    green=tint*.91;
    blue=tint;
  end Rock;

  model Face "Bounds and inverse horizontal area of a roof triangle"
    input Real ax,ay,az,bx,by,bz,cx,cy,cz;
    output Real ux,uy,uz,vx,vy,vz,inverse,x0,y0,x1,y1;
  protected
    Real det;
  equation
    ux=bx-ax;
    uy=by-ay;
    uz=bz-az;
    vx=cx-ax;
    vy=cy-ay;
    vz=cz-az;
    det=ux*vy-uy*vx;
    inverse=noEvent(if abs(det)<1e-10 then 0 else 1/det);
    x0=noEvent(floor(min(ax,min(bx,cx))));
    y0=noEvent(floor(min(ay,min(by,cy))));
    x1=noEvent(floor(max(ax,max(bx,cx))));
    y1=noEvent(floor(max(ay,max(by,cy))));
  end Face;

  model Column
    input Real x,y;
    output Real cell;
  equation
    cell=32*(noEvent(floor(x))+40)+noEvent(floor(y))+40;
  end Column;

  model Ceiling "Vertical ray against one interior triangle"
    input Real x,y,ax,ay,az,ux,uy,uz,vx,vy,vz,inverse;
    output Real hit,height;
  protected
    Real u,v;
  equation
    u=((x-ax)*vy-(y-ay)*vx)*inverse;
    v=(ux*(y-ay)-uy*(x-ax))*inverse;
    hit=noEvent(if u>=-1e-7 and v>=-1e-7 and u+v<=1.0000001 then 1 else 0);
    height=az+u*uz+v*vz;
  end Ceiling;

  model Texture "Planar mapping along the dominant normal"
    input Real x,y,z,nx,ny,nz;
    output Real u,v;
  protected
    Real side;
  equation
    side=noEvent(if abs(nx)>abs(ny) and abs(nx)>abs(nz) then 1 else 0);
    u=.62*noEvent(if side>0 then y else x);
    v=.62*noEvent(if side>0 or abs(ny)>abs(nz) then z else y);
  end Texture;

  model Visibility
    input Real x,y,z;
    output Real visible;
  equation
    visible=noEvent(if z< -10 and (x+32)^2+(y+30)^2+(z+45)^2<44^2 then 1 else 0);
  end Visibility;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.Cavern.Survey\">Survey</a> defines
geometry in local east, north and up metres.
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.Cavern.Shell\">Shell</a> samples both
faces of an arch. For vertical clearance, use the interior triangles and read
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.Cavern.Ceiling\">Ceiling</a>'s height
only when the ray hits.</p>
</html>"));
end Cavern;
