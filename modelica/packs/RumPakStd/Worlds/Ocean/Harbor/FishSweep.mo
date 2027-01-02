// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
package FishSweep "Swept contact of fish and divers with bathymetry, scanned wrecks and articulated swimmers"
  model Path
    input Real x,y,z,ex,ey,ez;
    output Real dx,dy,dz,length,segments,bisections,iterations,step;
  equation
    dx=ex-x;
    dy=ey-y;
    dz=ez-z;
    length=sqrt(dx^2+dy^2+dz^2);
    segments=max(1,-noEvent(floor(-length/.4)));
    bisections=8;
    iterations=48;
    step=.08;
  end Path;

  model Bracket
    input Real index,segments;
    output Real lo,hi;
  equation
    lo=max(0,(index-1)/segments);
    hi=index/segments;
  end Bracket;

  model Bisect
    input Real lo,hi,gap;
    output Real start,finish;
  equation
    start=noEvent(if gap>0 then (lo+hi)*.5 else lo);
    finish=noEvent(if gap>0 then hi else (lo+hi)*.5);
  end Bisect;

  model Probe
    input Real x,y,z,dx,dy,dz,r,t;
    output Real east,north,base;
  equation
    east=x+dx*t;
    north=y+dy*t;
    base=z+dz*t-r;
  end Probe;

  model Floor "Unit normal and initial overlap along the local bed gradient"
    input Real west,east,south,north,h,index,gap;
    output Real nx,ny,nz,penetration;
  protected
    Real x,y,norm;
  equation
    x=(west-east)/(2*h);
    y=(south-north)/(2*h);
    norm=sqrt(x^2+y^2+1);
    nx=x/norm;
    ny=y/norm;
    nz=1/norm;
    penetration=noEvent(if index<.5 then -gap/norm else 0);
  end Floor;

  model Earlier "First contact wins. Prefer the deeper overlap at a tie."
    input Real t,depth,prior,penetration;
    output Real replace;
  equation
    replace=noEvent(if t<prior or (t<=prior and depth>penetration) then 1 else 0);
  end Earlier;

  model Axis "Sweep in local metres along one translation axis"
    input Real x,origin,d,radius;
    output Real p,lo,hi;
  equation
    p=x-origin;
    lo=min(p,p+d)-radius;
    hi=max(p,p+d)+radius;
  end Axis;

  model Search "Bound the nearest-facet query by remaining travel"
    input Real radius,limit,t,length;
    output Real reach;
  equation
    reach=radius+(limit-t)*length+.0002;
  end Search;

  model Advance "Distance is 1-Lipschitz. Stepping by at most the gap cannot skip a thin plate."
    input Real distance,radius,dx,dy,dz,x,y,z,length,t;
    output Real hit,stationary,nx,ny,nz,penetration,next;
  protected
    Real gap,direction;
  equation
    gap=distance-radius;
    hit=noEvent(if gap<.0001 then 1 else 0);
    stationary=noEvent(if length<1e-9 then 1 else 0);
    direction=noEvent(if distance<1e-8 and x*dx+y*dy+z*dz>0 then -1 else 1);
    nx=direction*x;
    ny=direction*y;
    nz=direction*z;
    penetration=max(0,-gap);
    next=t+gap/max(1e-9,length);
  end Advance;

  model Grid "Closed cell interval intersected by a diver's broad-phase bounds"
    input Real lo,hi,origin,step,first,last;
    output Real start,finish;
  equation
    start=max(first,noEvent(floor((lo-origin)/step)));
    finish=min(last,noEvent(floor((hi-origin)/step)));
  end Grid;

  model Patch
    input Real x,y,dx,dy,i,j;
    output Real x0,y0,x1,y1;
  equation
    x0=x+i*dx;
    y0=y+j*dy;
    x1=x0+dx;
    y1=y0+dy;
  end Patch;

  model Visible
    input Real lo,a,b,c,d;
    output Real active;
  equation
    active=noEvent(if lo<=max(max(a,b),max(c,d))+.002 then 1 else 0);
  end Visible;

  model Clip "Clip a relative sphere sweep against a hull halfspace"
    input Real x,y,z,dx,dy,dz,nx,ny,nz,plane,radius,entry,exit,gap;
    output Real d,deepest,closest,start,finish,entering,miss;
    output Real useNormal,penetration;
  protected
    Real s,f;
  equation
    d=nx*x+ny*y+nz*z-plane-radius;
    s=nx*dx+ny*dy+nz*dz;
    f=-d/noEvent(if abs(s)<1e-10 then 1 else s);
    deepest=max(gap,d);
    closest=noEvent(if d>gap then 1 else 0);
    entering=noEvent(if s<=-1e-10 and f>entry then 1 else 0);
    start=noEvent(if entering>.5 then f else entry);
    // The separating face of an initial overlap yields to a later entry face.
    useNormal=noEvent(if entering>.5 or (start<=0 and closest>.5) then 1 else 0);
    penetration=max(0,-deepest);
    finish=noEvent(if s>=1e-10 then min(exit,f) else exit);
    miss=noEvent(if (abs(s)<1e-10 and d>0) or start>finish then 1 else 0);
  end Clip;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.FishSweep.Path\">Path</a> divides
motion between two positions into segments no longer than 0.4 m. A 1 m displacement
gives three segments.
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.FishSweep.Bracket\">Bracket</a>
expresses each interval as fractions of the entire displacement.</p>
<p>Use <a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.FishSweep.Earlier\">Earlier</a>
to compare candidate contacts. Earlier contact takes precedence, with deeper overlap
breaking a tie.</p>
</html>"));
end FishSweep;
