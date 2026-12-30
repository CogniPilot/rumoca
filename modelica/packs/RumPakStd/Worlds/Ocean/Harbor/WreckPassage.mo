// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
package WreckPassage "Local survey, through-cabin navigation and flow samples"
  model Survey "East, north and height in metres in each fitted wreck frame"
    // Enter from the aft deck. Checked straight segments clear the fitted
    // bed and hull walls through the cabin and forward wheelhouse exit.
    output Real yatush[13,3]=[
      -10,.3,2.5; -5.6,.4,2.3; -4,.4,1.9; -3.8,.1,1.9;
      -2.4,0,1.8; -1.9,-.2,2.9; -1.6,-.2,3; -.5,-.2,3.2;
      1.2,0,3.9; 1.3,0,3.9; 2.5,0,4.2; 3.4,0,4.2; 6.5,0,3.4];
    output Real satil[18,3]=[
      -24,0,5.8; -10,0,5.2; -8.4,0,3; -7,0,4.6; -3.6,0,4.6; -3.6,0,3.4;
      -1,0,3.2; 2,0,3.4; 2,0,4.6; 4,0,5.8; 6,0,4; 9,.2,3.6;
      9.8,.2,3.6; 9.8,.2,4.6; 9.8,.8,5.2; 9.8,1.6,5.2; 11,3.8,4.8; 15,5,5.2];
    // Shoal turning envelopes beside the hull and above deck fittings.
    output Real yatushShoals[5,3]=[
      6.4,-10,3.2; -5,-6.1,1.5; 4.4,-6.1,2.7; 3.4,6.1,1.5; -5,0,3.7];
    output Real satilShoals[8,3]=[
      -26,-9.2,5.1; -22.5,-7.4,2.4; 0,-7.4,3.5; 15,-7.4,1.8;
      -12,7.4,2; 12,7.4,2.1; -17,0,6.1; 16,0,6.1];
  end Survey;

  model Lane "Shoal origin relative to island centre and local bed"
    input Real east,north,burial,cx,cy,x,y,z,index;
    output Real dx,dy,rise,species,count;
  equation
    dx=east+x-cx;
    dy=north+y-cy;
    rise=z-burial;
    species=index-2*noEvent(floor(index/2));
    count=12;
  end Lane;

  model Segment
    input Real ax,ay,az,bx,by,bz;
    output Real length;
  equation
    length=sqrt((bx-ax)^2+(by-ay)^2+(bz-az)^2);
  end Segment;

  model Near "Seed close to the interior polyline, including its endpoints"
    input Real x,y,z,ax,ay,az,bx,by,bz;
    output Real inside;
  protected
    Real dx,dy,dz,t;
  equation
    dx=bx-ax;
    dy=by-ay;
    dz=bz-az;
    t=max(0,min(1,((x-ax)*dx+(y-ay)*dy+(z-az)*dz)/max(1e-20,dx^2+dy^2+dz^2)));
    inside=noEvent(if (x-ax-t*dx)^2+(y-ay-t*dy)^2+(z-az-t*dz)^2<=.85^2 then 1 else 0);
  end Near;

  model Sample "Arc-length interpolation within a checked straight segment"
    input Real s,lo,hi,ax,ay,az,bx,by,bz;
    output Real x,y,z;
  protected
    Real fraction;
  equation
    fraction=min(1,max(0,(s-lo)/max(1e-20,hi-lo)));
    x=ax+(bx-ax)*fraction;
    y=ay+(by-ay)*fraction;
    z=az+(bz-az)*fraction;
  end Sample;

  model Window "Smooth direction only. Leave the camera on the surveyed route."
    input Real s,length;
    output Real behind,ahead,turn;
  protected
    Real u;
  equation
    behind=max(0,s-.12);
    ahead=min(length,s+.25);
    u=max(0,min(1,(s-(length-2))/2));
    turn=u*u*(3-2*u);
  end Window;

  model Aim "Level horizon through vertical legs, deterministic half-turn at the exit"
    input Real ax,ay,az,bx,by,bz,turn;
    output Real dx,dy,dz;
  protected
    Real norm,x,y,z,level,yaw,pitch;
  equation
    norm=max(1e-20,sqrt((bx-ax)^2+(by-ay)^2+(bz-az)^2));
    x=(bx-ax)/norm;
    y=(by-ay)/norm;
    z=(bz-az)/norm;
    level=noEvent(if x*x+y*y<.08^2 then y+.08 else y);
    yaw=atan2(level,x)+3.141592653589793*turn;
    pitch=asin(max(-1,min(1,z)))*(1-2*turn);
    dx=noEvent(if turn>0 then cos(yaw)*cos(pitch) else x);
    dy=noEvent(if turn>0 then sin(yaw)*cos(pitch) else level);
    dz=noEvent(if turn>0 then sin(pitch) else z);
  end Aim;

  model Transit "Segment travel time at the measured cell velocity in mm/s"
    input Real length,vx,vy,vz;
    output Real seconds;
  equation
    seconds=length/max(.001,sqrt(vx^2+vy^2+vz^2)*.001);
  end Transit;

  model Budget "Reserve interior streamlines without wasting empty slots"
    input Real interior,surrounding,capacity;
    output Real passage,exterior;
  equation
    passage=min(interior,max(capacity-surrounding,-noEvent(floor(-.6*capacity))));
    exterior=min(surrounding,capacity-passage);
  end Budget;

  model Particle "Stagger three samples along each measured path"
    input Real clock,duration,path,index;
    output Real elapsed;
  protected
    Real seed,s;
  equation
    seed=path*.61803398875+index/3;
    s=clock+duration*(seed-noEvent(floor(seed)));
    elapsed=s-duration*noEvent(floor(s/max(1e-20,duration)));
  end Particle;
end WreckPassage;
