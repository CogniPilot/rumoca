within Rumoca.Rendering;
package BasinView "Reconstruct the ONRT basin waves and exclude the ship's weather deck"
  constant Real tau=2*atan2(0,-1);
  constant Real deckColumns=1024, deckRows=128;

  constant Real basinLength=40, basinWidth=20, centre=14.5, samplesPerM=16;
  constant Real stations=basinLength*samplesPerM+1, wakeCells=64, heightZero=32767;

  model Layout "Keep the display grid fixed to the basin and the train texture aligned to the wavemaker"
    output Real length,width,columns,rows,centreX,trainSize,wakeSize,minRange;
  equation
    length=basinLength;
    width=basinWidth;
    columns=stations-1;
    rows=120;
    centreX=centre;
    trainSize=stations;
    wakeSize=wakeCells;
    minRange=.001;
  end Layout;

  model HeightCode "Pack signed metres into the two channels sampled by BasinHeight and BasinWake"
    input Real height,rangeM;
    output Real high,low;
  protected
    Real code;
  equation
    code=noEvent(floor(.5+(1+height/rangeM)*heightZero));
    high=noEvent(floor(code/256));
    low=code-256*high;
  end HeightCode;

  model Viewport "Reserve the panel area on wide screens and lift the ship on a phone"
    input Real width,height,pixelRatio;
    output Real columns,rows,offsetX,offsetY,aspect;
  equation
    columns=noEvent(floor(width*pixelRatio));
    rows=noEvent(floor(height*pixelRatio));
    offsetX=noEvent(if width>700 then -min(170,width*.14) else 0);
    offsetY=noEvent(if width<580 then height*.17 else 0);
    aspect=width/height;
  end Viewport;

  model Preset "Observer, follow, propeller and generator views in the Y-up hall"
    input Real follow,props,generator,turning,width;
    output Real azimuth,elevation,radius,eyeX,eyeY,eyeZ;
  protected
    Real followRadius;
  equation
    followRadius=noEvent(if width<580 then 5.9 else 4.7);
    azimuth=noEvent(if follow>0 then 1.13 elseif props>0 then 2.83 elseif generator>0 then 2.56
      elseif turning>0 then tau/2 else tau/2+.08);
    elevation=noEvent(if follow>0 then .37 elseif props>0 then -.24 elseif generator>0 then .36
      elseif turning>0 then .62 else .22);
    radius=noEvent(if follow>0 then followRadius elseif props>0 then .62 elseif generator>0 then 10 else 6);
    eyeX=noEvent(if turning>0 then -8.85 else -7.9);
    eyeY=noEvent(if turning>0 then 8.35 else 5.7);
    eyeZ=noEvent(if turning>0 then .25 else -1.8);
  end Preset;

  model Look "Wheel movement translates a free observer but adjusts the boom in an orbit"
    input Real hall,props,azimuth,elevation,radius,dx,dy,factor;
    output Real yaw,pitch,distance,travel;
  protected
    Real lower;
  equation
    lower=noEvent(if hall>0 or props>0 then -1.45 else .03);
    yaw=azimuth-dx*.008;
    pitch=min(1.4,max(lower,elevation+dy*.006));
    distance=noEvent(if hall>0 then radius else max(.35,min(45,radius*factor)));
    travel=noEvent(if hall>0 then radius*(1-factor) else 0);
  end Look;

  model Fly "Command a bounded free-flight step before the basin camera solves contacts"
    input Real azimuth,elevation,radius,along,across,up,dt,x,y,z,panX,panY,panZ;
    output Real goalX,goalY,goalZ,lookX,lookY,lookZ;
  protected
    Real fx,fy,fz,mx,my,mz,scale;
  equation
    fx=-cos(azimuth)*cos(elevation);
    fy=-sin(elevation);
    fz=-sin(azimuth)*cos(elevation);
    mx=along*fx+across*sin(azimuth);
    my=along*fy+up;
    mz=along*fz-across*cos(azimuth);
    scale=4*dt/max(1,sqrt(mx*mx+my*my+mz*mz));
    goalX=x+scale*mx+panX;
    goalY=y+scale*my+panY;
    goalZ=z+scale*mz+panZ;
    lookX=fx*radius;
    lookY=fy*radius;
    lookZ=fz*radius;
  end Fly;

  model Orbit "Track the model or both hulls and clear the perimeter deck, walls and roof"
    input Real follow,props,generator,comparison,azimuth,elevation,radius,panX,panY,panZ;
    input Real shipX,shipZ,ghostX,ghostY,ghostZ,propX,propY,propZ;
    output Real targetX,targetY,targetZ,eyeX,eyeY,eyeZ;
  protected
    Real weight,x,y,z,tx,ty,tz,ex,ey,ez,hallX,hallY,hallZ,constrain;
  equation
    weight=.5*comparison;
    x=noEvent(if props>0 then propX elseif follow>0 then shipX+weight*(ghostX-shipX) elseif generator>0 then 32 else 12);
    y=noEvent(if props>0 then propY elseif follow>0 then .07+weight*(ghostY-.07) elseif generator>0 then .25 else .3);
    z=noEvent(if props>0 then propZ elseif follow>0 then shipZ+weight*(ghostZ-shipZ) else 0);
    tx=x+panX;
    ty=y+panY;
    tz=z+panZ;
    targetX=noEvent(if props>0 then tx else min(34.2,max(-5.2,tx)));
    targetY=noEvent(if props>0 then ty else min(7.4,max(.07,ty)));
    targetZ=noEvent(if props>0 then tz else min(9.75,max(-9.75,tz)));
    ex=targetX+radius*cos(azimuth)*cos(elevation);
    ey=targetY+radius*sin(elevation);
    ez=targetZ+radius*sin(azimuth)*cos(elevation);
    hallX=noEvent(if props>0 then ex else min(38.25,max(-9.15,ex)));
    hallY=noEvent(if props>0 then ey else min(8.68,max(.28,ey)));
    hallZ=noEvent(if props>0 then ez else min(12.8,max(-12.65,ez)));
    constrain=noEvent(if follow>0 and abs(targetZ)<9.8 then 1 else 0);
    eyeX=noEvent(if constrain>0 then min(34.05,max(-5.24,hallX)) else hallX);
    eyeZ=noEvent(if constrain>0 then min(9.63,max(-9.63,hallZ)) else hallZ);
    eyeY=noEvent(if eyeX< -5.2 or eyeX>33.85 or abs(eyeZ)>9.62 then max(hallY,1.95) else hallY);
  end Orbit;

  model PeriodicAxis "Zero-based neighbours of a point on the repeating solver grid"
    input Real position,count,period;
    output Real first,second,fraction;
  protected
    Real cells,base;
  equation
    cells=position*count/period;
    base=noEvent(floor(cells));
    first=base-count*noEvent(floor(base/count));
    second=noEvent(if first+1<count then first+1 else 0);
    fraction=cells-base;
  end PeriodicAxis;

  model ProbeCell "Native row-major samples for a physical gauge, before spline reconstruction"
    input Real length,east,north,period;
    output Real sw,se,nw,ne,u,v;
  protected
    Real count;
    PeriodicAxis x(position=east,count=count,period=period);
    PeriodicAxis y(position=north,count=count,period=period);
  equation
    count=sqrt(length);
    sw=y.first*count+x.first;
    se=y.first*count+x.second;
    nw=y.second*count+x.first;
    ne=y.second*count+x.second;
    u=x.fraction;
    v=y.fraction;
  end ProbeCell;

  model Mode "Undo the response of the cubic B-spline evaluated by CubicAxis"
    input Real count,k;
    output Real gain;
  equation
    gain=3/(2+cos(tau*k/count));
  end Mode;

  model Shift "Translate a periodic row by a fractional cell. DC and Nyquist are unpaired."
    input Real count,first,fraction,j,nyquist;
    output Real index,angle,weight;
  equation
    index=noEvent(if j+first<count then j+first else j+first-count);
    angle=tau*(fraction-j)/count;
    weight=(1+nyquist*cos(count/2*angle))/count;
  end Shift;

  model Harmonic "Combine a conjugate pair into a real interpolation weight"
    input Real count,angle,k,gain,prior;
    output Real weight;
  equation
    weight=prior+2*gain*cos(k*angle)/count;
  end Harmonic;

  model RowTerm "One tap of the separable wake translation"
    input Real prior,height,weight;
    output Real value;
  equation
    value=prior+height*weight;
  end RowTerm;

  model DeckSurvey "Map the hull bounding box into deck texels and normalised sampling coordinates"
    input Real x0,z0,x1,z1;
    output Real width,height,sx,sz,scaleX,scaleZ;
  equation
    width=deckColumns;
    height=deckRows;
    sx=width/max(1e-12,x1-x0);
    sz=height/max(1e-12,z1-z0);
    scaleX=sx/width;
    scaleZ=sz/height;
  end DeckSurvey;

  model DeckFace "Select near-horizontal panels in either winding and clip their texel-centre bounds"
    input Real ax,ay,az,bx,by,bz,cx,cy,cz,minX,minZ,sx,sz;
    output Real ux,uy,uz,vx,vy,vz,ny,active,x0,x1,z0,z1;
  protected
    Real nx,nz,minimum;
  equation
    ux=bx-ax;
    uy=by-ay;
    uz=bz-az;
    vx=cx-ax;
    vy=cy-ay;
    vz=cz-az;
    nx=uy*vz-uz*vy;
    ny=uz*vx-ux*vz;
    nz=ux*vy-uy*vx;
    minimum=.9*sqrt(nx^2+ny^2+nz^2);
    active=noEvent(if abs(ny)>0 and abs(ny)>=minimum then 1 else 0);
    x0=max(0,-noEvent(floor(.5-(min(ax,min(bx,cx))-minX)*sx)));
    x1=min(deckColumns-1,noEvent(floor((max(ax,max(bx,cx))-minX)*sx-.5)));
    z0=max(0,-noEvent(floor(.5-(min(az,min(bz,cz))-minZ)*sz)));
    z1=min(deckRows-1,noEvent(floor((max(az,max(bz,cz))-minZ)*sz-.5)));
  end DeckFace;

  model DeckTexel "Highest weather deck above a sample, quantised for BasinCover"
    input Real minX,minZ,sx,sz,i,j,ax,ay,az,ux,uy,uz,vx,vy,vz,ny,scale,prior;
    output Real value;
  protected
    Real x,z,u,v,y,code;
  equation
    x=minX+(i+.5)/sx-ax;
    z=minZ+(j+.5)/sz-az;
    u=(vx*z-vz*x)/ny;
    v=(uz*x-ux*z)/ny;
    y=ay+u*uy+v*vy;
    code=noEvent(floor(.5+255*y/max(1e-12,scale)));
    value=noEvent(if u>=0 and v>=0 and u+v<=1 then max(prior,code) else prior);
  end DeckTexel;

  model CubicAxis "Factor four cubic B-spline coefficients into two linear samples"
    input Real position,origin,period;
    output Real lo,hi,weight;
  protected
    Real grid,cell,t,u,a,b,c,d;
  equation
    grid=(position-origin)*(wakeCells/period);
    cell=noEvent(floor(grid));
    t=grid-cell;
    u=1-t;
    a=u*u*u/6;
    d=t*t*t/6;
    b=(4-6*t*t+3*t*t*t)/6;
    c=1-a-b-d;
    lo=(cell-.5+b/(a+b))/wakeCells;
    hi=(cell+1.5+d/(c+d))/wakeCells;
    weight=c+d;
  end CubicAxis;

  model BasinStencil "Hull-relative wake coordinates shared by both snapshots"
    input Real east,north,originE,originN,period;
    output Real lowE,lowN,highE,highN,weightE,weightN,gain,stationU,stationV;
  protected
    CubicAxis x(position=east,origin=originE,period=period);
    CubicAxis y(position=north,origin=originN,period=period);
    BasinStation train(east=east);
    SurfaceDetail.Ramp edge(value=max(abs(east-originE),abs(north-originN))/period,lower=.46,upper=.5);
  equation
    lowE=x.lo;
    lowN=y.lo;
    highE=x.hi;
    highN=y.hi;
    weightE=x.weight;
    weightN=y.weight;
    gain=1-edge.fraction;
    stationU=train.coordinate;
    stationV=.5;
  end BasinStencil;

  model Pair "Bilinear interpolation of a physical elevation or one channel of packed heights"
    input Real a,b,c,d,x,y;
    output Real value;
  equation
    value=(1-y)*((1-x)*a+x*b)+y*((1-x)*c+x*d);
  end Pair;

  model BasinWake "Rescale and interpolate signed heights after spatial filtering"
    input Real a0,a1,a2,a3,b0,b1,b2,b3,c0,c1,c2,c3,d0,d1,d2,d3;
    input Real weightE,weightN,scaleA,scaleB,blend,gain;
    output Real elevation;
  protected
    Pair firstHi(a=a0,b=b0,c=c0,d=d0,x=weightE,y=weightN);
    Pair firstLo(a=a1,b=b1,c=c1,d=d1,x=weightE,y=weightN);
    Pair lastHi(a=a2,b=b2,c=c2,d=d2,x=weightE,y=weightN);
    Pair lastLo(a=a3,b=b3,c=c3,d=d3,x=weightE,y=weightN);
    Real first,last;
  equation
    first=scaleA*((firstHi.value*65280+firstLo.value*255)/heightZero-1);
    last=scaleB*((lastHi.value*65280+lastLo.value*255)/heightZero-1);
    elevation=((1-blend)*first+blend*last)*gain;
  end BasinWake;

  model BasinStation "Sample the longitudinal wave train at sixteen stations per metre"
    input Real east;
    output Real coordinate;
  equation
    coordinate=((east+(basinLength/2-centre))*samplesPerM+.5)/stations;
  end BasinStation;

  model BasinHeight "Superpose the moving wave train, scattered wake and incident wave"
    input Real east,north,firstHi,firstLo,lastHi,lastLo,blend,wake,amplitude,ke,kn,omega,phase,clock_s;
    output Real elevation;
  protected
    Real first,last;
  equation
    first=(firstHi*65280+firstLo*255-heightZero)/(2*heightZero);
    last=(lastHi*65280+lastLo*255-heightZero)/(2*heightZero);
    elevation=(1-blend)*first+blend*last+wake+amplitude*cos(ke*east+kn*north-omega*clock_s+phase);
  end BasinHeight;

  model BasinPoint "Displace the mesh and carry the same wake component into its contour pass"
    input Real east,north,a0,a1,a2,a3,b0,b1,b2,b3,c0,c1,c2,c3,d0,d1,d2,d3;
    input Real weightE,weightN,scaleA,scaleB,blend,gain;
    input Real firstHi,firstLo,lastHi,lastLo,amplitude,ke,kn,omega,phase,clock_s;
    output Real elevation,wake;
  protected
    BasinWake field(a0=a0,a1=a1,a2=a2,a3=a3,b0=b0,b1=b1,b2=b2,b3=b3,
      c0=c0,c1=c1,c2=c2,c3=c3,d0=d0,d1=d1,d2=d2,d3=d3,weightE=weightE,
      weightN=weightN,scaleA=scaleA,scaleB=scaleB,blend=blend,gain=gain);
    BasinHeight water(east=east,north=north,firstHi=firstHi,firstLo=firstLo,lastHi=lastHi,
      lastLo=lastLo,blend=blend,wake=field.elevation,amplitude=amplitude,
      ke=ke,kn=kn,omega=omega,phase=phase,clock_s=clock_s);
  equation
    elevation=water.elevation;
    wake=field.elevation;
  end BasinPoint;

  model BasinDeck "Coordinates of the deck-height survey in the hull frame"
    input Real x,z,x0,z0,scaleX,scaleZ;
    output Real u,v,inside;
  equation
    u=(x-x0)*scaleX;
    v=(z-z0)*scaleZ;
    inside=if noEvent(min(u,v)>=0 and max(u,v)<1) then 1 else 0;
  end BasinDeck;

  model BasinCover "Clip the nonphysical continuation of the spectral field across the deck"
    input Real height,scale,water;
    output Real covered;
  equation
    covered=if noEvent(height>0 and water>=height*scale-.001) then 1 else 0;
  end BasinCover;

  model BasinMirror "Planar reflection perturbed by the local surface normal"
    input Real ax,ay,az,bx,by,bz "Horizontal and vertical screen derivatives in the Y-up hall";
    input Real x,y,z,eyeX,eyeY,eyeZ;
    input Real xx,yx,wx,xz,yz,wz,x0,y0,w0 "Clip transform of the still-water plane";
    input Real contours;
    output Real u,v,fresnel;
  protected
    Real nx,ny,nz,vx,vy,vz,projectX,projectY,projectW;
    Real normalScale,eyeScale,incidence;
  equation
    nx=ay*bz-az*by;
    ny=az*bx-ax*bz;
    nz=ax*by-ay*bx;
    vx=eyeX-x;
    vy=eyeY-y;
    vz=eyeZ-z;
    projectX=xx*x+xz*z+x0;
    projectY=yx*x+yz*z+y0;
    projectW=wx*x+wz*z+w0;
    normalScale=(if noEvent(ny<0) then -1 else 1)/max(1e-12,sqrt(nx*nx+ny*ny+nz*nz));
    eyeScale=1/max(.00001,sqrt(vx*vx+vy*vy+vz*vz));
    incidence=min(1,abs((nx*vx+ny*vy+nz*vz)*normalScale*eyeScale));
    fresnel=noEvent(if eyeY>0 and projectW>0 and contours<.5 then .0204+.9796*(1-incidence)^5 else 0);
    u=min(.999,max(.001,projectX/max(.00001,projectW)*.5+.5+nx*normalScale*.055));
    v=min(.999,max(.001,projectY/max(.00001,projectW)*.5+.5+nz*normalScale*.055));
  end BasinMirror;

  model BasinWater "Reflected hall colour or anti-aliased five millimetre wake contours"
    input Real hallR,hallG,hallB,fresnel,front,contours,wake,pixel;
    input Real inside,deck,scale,water;
    output Real red,green,blue,opacity,display;
  protected
    BasinCover mask(height=deck,scale=scale,water=water);
    Real alpha,f,mm,t,level,width,line,mode,positive,intensity,r,g,b;
    SurfaceDetail.Ramp innerLine(value=level/width,lower=.25,upper=1.25);
    SurfaceDetail.Ramp unresolved(value=width,lower=.3,upper=.7);
    SurfaceDetail.Ramp away(value=abs(mm),lower=.5,upper=2);
  equation
    alpha=fresnel+(1-fresnel)*.48;
    f=fresnel/alpha;
    mm=wake*1000;
    t=mm/5+.5;
    level=abs(t-noEvent(floor(t))-.5);
    width=max(.0001,200*pixel);
    line=(1-innerLine.fraction)*(1-unresolved.fraction)*away.fraction;
    positive=if noEvent(mm>=0) then 1 else 0;
    intensity=min(1,abs(mm)/20);
    r=.55+intensity*(.05+.85*positive-.55);
    g=.65+intensity*(.32+.04*positive-.65);
    b=.67+intensity*(.55-.40*positive-.67);
    mode=if noEvent(contours>.5) then 1 else 0;
    red=(1-mode)*(.014*(1-f)+hallR*f)+mode*(r*(1-line)+.94*line);
    green=(1-mode)*(.29*(1-f)+hallG*f)+mode*(g*(1-line)+.94*line);
    blue=(1-mode)*(.27*(1-f)+hallB*f)+mode*(b*(1-line)+.94*line);
    opacity=(1-inside*mask.covered)*(mode*.94+(1-mode)*(front*alpha+(1-front)*.36));
    display=1-mode;
  end BasinWater;
end BasinView;
