within Rumoca.Rendering;
package ShoreSample "Shoreline reconstruction, breaker geometry and view-dependent material samples"
  constant Real halfStep=.17 "Half-width of the wave gradient stencil in metres";

  model ShoreIndex "Locate adjacent survey samples, clamping both ends of the shoreline"
    input Real north,south,spacing,last;
    output Real lower,fraction;
  protected
    Real u;
  equation
    u=min(last,max(0,(north-south)/spacing));
    lower=min(noEvent(floor(u)),last-1);
    fraction=u-lower;
  end ShoreIndex;

  model ShoreLine "Shift the interpolated beach contour in response to the tide"
    input Real firstEast,secondEast,fraction,tide,beachSlope;
    output Real east;
  equation
    east=(1-fraction)*firstEast+fraction*secondEast-tide/beachSlope;
  end ShoreLine;

  model ShoreCoordinate "Remap a unit mesh coordinate to metres along or across the beach"
    input Real first,last,fraction;
    output Real value;
  equation
    value=(1-fraction)*first+fraction*last;
  end ShoreCoordinate;

  model Section "Nearest survey station and visibility of a shoreline mesh"
    input Real north,first,length_m,horizon;
    output Real station,visible;
  equation
    station=min(first+length_m,max(first,north));
    visible=if noEvent(abs(station-north)<=horizon) then 1 else 0;
  end Section;

  model Resolution "Distance to the surveyed waterline with separate entry and exit ranges"
    input Real east,north,up,station,shore,tide,previous,nearRange,nearExit,middleRange,middleExit;
    output Real tier,foam,spray;
  protected
    Real distance;
  equation
    distance=sqrt((east-shore)^2+(north-station)^2+(up-tide)^2);
    tier=if noEvent(distance<(if previous>1 then nearExit else nearRange)) then 2
      elseif noEvent(distance<(if previous>0 then middleExit else middleRange)) then 1 else 0;
    foam=if noEvent(tier>0) then 1 else 0;
    spray=if noEvent(tier>1) then 1 else 0;
    annotation(Documentation(info="<html><p>The nearest point on the intertidal line sets the section detail. Keep the current level until the camera leaves its wider exit radius. This prevents repeated mesh swaps on a threshold.</p></html>"));
  end Resolution;

  model DropSeed "Stable pair of independent phase and position samples for each droplet"
    input Real index,count,first,length_m,state;
    output Real north,phase,seed,nextState;
  protected
    Volume.Variate a(seed=state,restartCloud=0);
    Volume.Variate b(seed=a.nextSeed,restartCloud=0);
  equation
    north=first+length_m*(index/count);
    phase=a.value;
    seed=b.value;
    nextState=b.nextSeed;
  end DropSeed;

  model ShoreSurface "Point at a specified height above the moving sea, including drops"
    input Real shore,north,offshore,tide,clock_s,lift;
    output Real east,up;
  protected
    Shore.ShoreWave wave(east=east,north=north,offshore=east-shore,clock_s=clock_s);
  equation
    east=shore+offshore;
    up=tide+wave.elevation+lift;
  end ShoreSurface;

  model ShoreWash "Map the swash mesh to the thin layer over the submerged sand"
    input Real shore,north,u,tide,beachSlope,clock_s,span,swell,wind;
    output Real east,up,flowE,flowN,edge,amount,burst,normalE,normalN,normalU;
  protected
    Real offshore;
    Shore.ShorePacket packet(north=north,clock_s=clock_s,span=span,swell=swell,wind=wind);
    Shore.ShoreWave wave(east=east,north=north,offshore=east-shore,clock_s=clock_s);
    Shore.ShoreFilm film(offshore=offshore,runup=packet.runup,back=packet.back,depth=offshore*beachSlope,
      wave=wave.elevation,east=east,north=north,clock_s=clock_s);
  equation
    offshore=(1-u)*(span+4)-6*u;
    east=shore+offshore;
    up=tide+film.height;
    flowE=film.flowE;
    flowN=film.flowN;
    edge=film.edge;
    amount=packet.cover;
    burst=packet.back;
    normalE=0;
    normalN=0;
    normalU=1;
  end ShoreWash;

  model ShoreMotion "Align section endpoints and animation frames with texel centres"
    input Real u,frame,columns,rows;
    output Real column,row;
  equation
    column=(.5+u*(columns-1))/columns;
    row=(.5+frame*(rows-1))/rows;
  end ShoreMotion;

  model ShoreCrest "Project a sampled curling lip and reconstruct its unit normal in ENU"
    input Real shore,north,u,poseX,poseY,poseZ,poseW,front,scale,age,frame,ragged,weight,strength;
    input Real clock_s,beachSlope,tide;
    output Real east,up,flowE,flowN,edge,amount,burst,normalE,normalN,normalU;
  protected
    Real offshore,base,ny,nz,length_m;
    Shore.ShoreWave wave(east=east,north=north,offshore=east-shore,clock_s=clock_s);
    Shore.ShoreWave launch(east=base,north=north,offshore=base-shore,clock_s=clock_s);
    Shore.ShoreLip lip(u=u,frame=frame,age=age,north=north,ragged=ragged,wave=wave.elevation,
      launchWave=launch.elevation,depth=offshore*beachSlope,lip=poseY*scale,weight=weight,strength=strength);
  equation
    offshore=front-poseX*scale;
    east=shore+offshore;
    base=shore+front;
    up=tide+lip.height;
    flowE=lip.flowE;
    flowN=lip.flowN;
    edge=u;
    amount=weight;
    burst=lip.burst;
    ny=-.19*ragged;
    nz=max(.14,poseZ);
    length_m=sqrt(poseW*poseW+ny*ny+nz*nz);
    normalE=poseW/length_m;
    normalN=ny/length_m;
    normalU=nz/length_m;
  end ShoreCrest;

  model ShoreLaunch "Resolve an airborne sample before the host reads its displaced shoreline"
    input Real north,phase,seed,clock_s,span,swell,wind;
    output Real along,offshore,lift,visibility;
  protected
    Shore.ShorePacket packet(north=north,clock_s=clock_s,span=span,swell=swell,wind=wind);
    Shore.ShoreSpray drop(north=north,phase=phase,seed=seed,age=packet.age,front=packet.front);
  equation
    along=drop.along;
    offshore=drop.offshore;
    lift=drop.lift;
    visibility=drop.visibility;
  end ShoreLaunch;

  model ShoreDiameter "Projected spray coverage in pixels"
    input Real clipW;
    output Real pixels;
  equation
    pixels=min(6,max(1,49/max(.001,clipW)));
  end ShoreDiameter;

  model ShoreEye "Direction to the observer and haze path in local ENU"
    input Real east,north,up,eyeE,eyeN,eyeU;
    output Real rayE,rayN,rayU,range_m;
  protected
    Real e,n,z,inverse;
  equation
    e=eyeE-east;
    n=eyeN-north;
    z=eyeU-up;
    range_m=sqrt(e*e+n*n+z*z);
    inverse=1/max(.00001,range_m);
    rayE=e*inverse;
    rayN=n*inverse;
    rayU=z*inverse;
  end ShoreEye;

  model ShoreSand "Resolve grain bands in world coordinates and filter them by pixel size"
    input Real east,north,shore,pixelE,pixelN,normalE,normalN,normalU;
    input Real sunE,sunN,sunU,baseR,baseG,baseB,range_m;
    output Real red,green,blue,opacity;
  protected
    Real inverse,incidence;
    WaterGrain low(east=.30*east,north=.30*north);
    WaterGrain broad(east=.119*east,north=.119*north);
    WaterGrain medium(east=.58*east,north=.58*north);
    WaterGrain fine(east=28*east,north=28*north);
    WaterGrain drift(east=.62*east,north=.62*north);
    Shore.ShoreGround ground(east=east,north=north,offshore=east-shore,footprint=max(pixelE,pixelN),
      low=low.amplitude,broad=broad.amplitude,medium=medium.amplitude,fine=fine.amplitude,
      drift=drift.amplitude,baseR=baseR,baseG=baseG,baseB=baseB,sunCosine=incidence,
      up=normalU*inverse,range_m=range_m);
  equation
    inverse=1/max(.00001,sqrt(normalE*normalE+normalN*normalN+normalU*normalU));
    incidence=inverse*(normalE*sunE+normalN*sunN+normalU*sunU);
    red=ground.red;
    green=ground.green;
    blue=ground.blue;
    opacity=1;
  end ShoreSand;

  model BubbleField "Coverage of three bubble sizes along an advected path"
    input Real east,north;
    output Real amount;
  protected
    WaterGrain large(east=.66*east,north=.66*north);
    WaterGrain medium(east=2.9*east,north=2.9*north);
    WaterGrain fine(east=7.3*east,north=7.3*north);
    Shore.ShoreBubbles bubbles(large=large.amplitude,medium=medium.amplitude,fine=fine.amplitude);
  equation
    amount=bubbles.amount;
  end BubbleField;

  model ShoreStencil "North coordinates for sampling the two neighbouring contours"
    input Real north;
    output Real plus,minus;
  equation
    plus=north+halfStep;
    minus=north-halfStep;
  end ShoreStencil;

  model ShoreSea "Central wave differences, sky reflection, seabed and advected whitewater"
    input Real east,north,shore,plusShore,minusShore,beachSlope,clock_s,span,swell,wind;
    input Real eyeE,eyeN,eyeU,range_m;
    output Real red,green,blue,opacity;
  protected
    Real offshore,depth,slopeE,slopeN;
    Shore.ShorePacket packet(north=north,clock_s=clock_s,span=span,swell=swell,wind=wind);
    Shore.ShoreWave right(east=east+halfStep,north=north,offshore=east+halfStep-shore,clock_s=clock_s);
    Shore.ShoreWave left(east=east-halfStep,north=north,offshore=east-halfStep-shore,clock_s=clock_s);
    Shore.ShoreWave top(east=east,north=north+halfStep,offshore=east-plusShore,clock_s=clock_s);
    Shore.ShoreWave bottom(east=east,north=north-halfStep,offshore=east-minusShore,clock_s=clock_s);
    Shore.ShoreRay ray(east=east,north=north,clock_s=clock_s,depth=depth,range_m=range_m,
      slopeE=slopeE,slopeN=slopeN,eyeE=eyeE,eyeN=eyeN,eyeU=eyeU);
    Shore.ShoreSky sky(east=ray.rayE,north=ray.rayN,up=ray.rayU);
    BubbleField bubbles(east=east+.30*clock_s,north=north);
    Shore.ShoreWater water(depth=depth,range_m=range_m,fresnel=ray.fresnel,skyR=sky.red,
      skyG=sky.green,skyB=sky.blue,age=packet.age,edge=offshore-packet.front,bubbles=bubbles.amount);
  equation
    offshore=east-shore;
    depth=offshore*beachSlope;
    slopeE=(right.elevation-left.elevation)/(2*halfStep);
    slopeN=(top.elevation-bottom.elevation)/(2*halfStep);
    red=water.red;
    green=water.green;
    blue=water.blue;
    opacity=water.opacity;
  end ShoreSea;

  model ShoreCover "Reflection and low-angle illumination of the breaker and swash"
    input Real film,edge,weight,burst,flowE,flowN,normalE,normalN,normalU,eyeE,eyeN,eyeU,range_m;
    output Real red,green,blue,opacity;
  protected
    Real mirror;
    Shore.ShoreSky sky(east=mirror*normalE-eyeE,north=mirror*normalN-eyeN,up=mirror*normalU-eyeU);
    BubbleField bubbles(east=flowE,north=flowN);
    Shore.ShoreFoam foam(film=film,edge=edge,weight=weight,burst=burst,bubbles=bubbles.amount,
      range_m=range_m,sunCosine=.70*normalE+.71*normalU,skyR=sky.red,skyG=sky.green,skyB=sky.blue);
  equation
    mirror=2*(eyeE*normalE+eyeN*normalN+eyeU*normalU)/
      max(.00001,normalE*normalE+normalN*normalN+normalU*normalU);
    red=foam.red;
    green=foam.green;
    blue=foam.blue;
    opacity=foam.opacity;
  end ShoreCover;

  model ShoreDisc "Antialiased spray droplet in sprite coordinates"
    input Real pointX,pointY,visibility,range_m;
    output Real red,green,blue,opacity;
  protected
    Shore.ShoreDrop drop(radius=sqrt((pointX-.5)^2+(pointY-.5)^2),visibility=visibility,range_m=range_m);
  equation
    red=drop.red;
    green=drop.green;
    blue=drop.blue;
    opacity=drop.opacity;
  end ShoreDisc;
  annotation(Documentation(info="<html>
<p><code>ShoreIndex</code> clamps the north coordinate to the survey extent before
interpolation. The gradient samples lie 0.17 m on either side of the evaluation point, giving
a full separation of 0.34 m.</p>
</html>"));
end ShoreSample;
