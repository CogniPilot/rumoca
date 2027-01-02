// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package Whitecap "Short-wave compression, fresh breakers and drifting foam history"
  import Rumoca.Rendering.SurfaceDetail.Ramp;
  constant Real crestStep=2 "Downwind spacing of the incident elevation samples in metres";

  model PatchUV "Invert the near-field mesh spacing to sample the history"
    input Real east,north,width,curvature;
    output Real u,v;
  equation
    u=.5+2*east/(width+sqrt(width*width+4*curvature*abs(east)));
    v=.5+2*north/(width+sqrt(width*width+4*curvature*abs(north)));
  end PatchUV;

  model PatchSample "World coordinates and downwind axis at a whitecap texel"
    input Real u,v,centerX,centerY,width,curvature,bearing;
    output Real east,north,dx,dy;
  equation
    east=centerX+(u-.5)*(width+curvature*abs(u-.5));
    north=centerY+(v-.5)*(width+curvature*abs(v-.5));
    dx=cos(bearing);
    dy=sin(bearing);
  end PatchSample;

  model FoamWind "Distinguish sheltered surface wind from the forcing of wave slopes"
    input Real air0,air1,wave0,wave1,blend,referenceWind,windRange,active,exposure;
    output Real wind10,waveWind;
  protected
    OceanMesh.WindSample field(air0=air0,air1=air1,wave0=wave0,wave1=wave1,blend=blend,windRange=windRange);
  equation
    wind10=((1-active)*referenceWind+active*field.current)*exposure;
    waveWind=(1-active)*referenceWind+active*field.wave;
  end FoamWind;

  model WaveGroup "Travel along the dominant axis at half the phase speed"
    input Real east,north,driftX,driftY,bearing,crestSpeed,clock;
    output Real x,y,packetU,packetV;
  protected
    OceanMesh.LocalAxes axes(east=east,north=north,originEast=driftX,originNorth=driftY,heading=bearing);
  equation
    x=axes.along-.5*crestSpeed*clock;
    y=axes.across;
    packetU=x*.055;
    packetV=y*.075;
  end WaveGroup;

  model GroupDetail "Perturb the group coordinates in two crossing directions"
    input Real x,y,packetX,packetY,clock;
    output Real u,v,crossU,crossV;
  equation
    u=x*.14+packetX*.55;
    v=y*.20+packetY*.55;
    crossU=.18*x-.13*y+packetX+.09*clock;
    crossV=.13*x+.18*y+packetY+.09*clock;
  end GroupDetail;

  model GroupCrossing "Fine-scale crossing waves"
    input Real x,y,detailX,detailY;
    output Real u,v;
  equation
    u=x*.38+detailX*.53;
    v=y*.32+detailY*.53;
  end GroupCrossing;

  model Sheet "Entrained water immediately aft of a sheet contact"
    input Real aft,across,beam,entrainment;
    output Real coverage;
  protected
    Real width;
    Ramp innerEdge(value=across,lower=-.16,upper=.06);
    Ramp outerEdge(value=across,lower=width,upper=width+.38);
    Ramp entry(value=aft,lower=-.32,upper=.16);
    Ramp release(value=aft,lower=.45,upper=1.9);
  equation
    width=beam+.22+.36*max(0,aft);
    coverage=entrainment*innerEdge.fraction*(1-outerEdge.fraction)*entry.fraction*(1-release.fraction);
  end Sheet;

  model ContactWindow "Limit entrainment to the vicinity of the bow"
    input Real east,north,boatX,boatY,bowAvailable;
    output Real contact,bow;
  equation
    contact=noEvent(if (east-boatX)^2+(north-boatY)^2<8^2 then 1 else 0);
    bow=noEvent(if contact>.5 and bowAvailable>.5 then 1 else 0);
  end ContactWindow;

  model ContactFilm "Combine the two outward-facing sheet contacts with measured bow foam"
    input Real east,north,heading,portX,portY,portBeam,portLoad;
    input Real starboardX,starboardY,starboardBeam,starboardLoad,bowFoam;
    output Real entrained;
  protected
    OceanMesh.LocalAxes port(east=east,north=north,originEast=portX,originNorth=portY,heading=heading);
    OceanMesh.LocalAxes starboard(east=east,north=north,originEast=starboardX,originNorth=starboardY,heading=heading);
    Sheet left(aft=-port.along,across=port.across,beam=portBeam,entrainment=portLoad);
    Sheet right(aft=-starboard.along,across=-starboard.across,beam=starboardBeam,entrainment=starboardLoad);
  equation
    entrained=max(max(left.coverage,right.coverage),bowFoam);
  end ContactFilm;

  model Packet "Suppress phase scatter near the observer and decorrelate distant groups"
    input Real distance_m,packetX,packetY,detailX,detailY;
    output Real bendX,bendY,spread,distant;
  protected
    Ramp scatter(value=distance_m,lower=4,upper=22);
    Ramp farField(value=distance_m,lower=21,upper=72);
  equation
    spread=scatter.fraction;
    distant=farField.fraction;
    bendX=spread*(.92*packetX+.51*detailX)+distant*(1.23*packetX+.31*detailX);
    bendY=spread*(.92*packetY+.51*detailY)+distant*(1.23*packetY+.31*detailY);
  end Packet;

  model PacketAt "Resolve the scatter of a wave packet relative to the moving patch"
    input Real east,north,centerX,centerY,packetX,packetY,detailX,detailY;
    output Real bendX,bendY,spread,distant;
  protected
    Packet warp(distance_m=sqrt((east-centerX)^2+(north-centerY)^2),
      packetX=packetX,packetY=packetY,detailX=detailX,detailY=detailY);
  equation
    bendX=warp.bendX;
    bendY=warp.bendY;
    spread=warp.spread;
    distant=warp.distant;
  end PacketAt;

  model ModePhase "Unwrapped short-wave phase for the local pixel footprint"
    input Real along,across,kx,ky,offset;
    output Real phase;
  equation
    phase=along*kx+across*ky+offset;
  end ModePhase;

  model Compression "One resolved Fourier mode of the horizontal orbital map"
    input Real kx,ky,amplitude,phase,footprint,bendX,bendY,spread,crossX,crossY,detailX,crossingY,packetY;
    output Real xx,yy,xy,gx,gy,variance;
  protected
    Ramp unresolved(value=footprint,lower=1,upper=3.14);
    Real k,x,y,angle,envelope,steepness,compression,gradient;
  equation
    k=max(.001,sqrt(kx*kx+ky*ky));
    x=kx/k;
    y=ky/k;
    angle=phase+kx*bendX+ky*bendY+spread*(y*2.8*crossX+x*crossY);
    envelope=x*detailX+y*crossingY+packetY;
    steepness=(1-unresolved.fraction)*k*amplitude*min(1.52,max(.42,1+.65*envelope));
    compression=steepness*cos(angle);
    gradient=-steepness*sin(angle);
    xx=compression*x*x;
    yy=compression*y*y;
    xy=compression*x*y;
    gx=gradient*x;
    gy=gradient*y;
    variance=.5*steepness*steepness;
  end Compression;

  model CrestWindow "Sample the incident sea on either side of the crest"
    input Real east,north,dx,dy;
    output Real beforeX,beforeY,afterX,afterY;
  equation
    beforeX=east-crestStep*dx;
    beforeY=north-crestStep*dy;
    afterX=east+crestStep*dx;
    afterY=north+crestStep*dy;
  end CrestWindow;

  model CrestCurvature "Downwind curvature, positive at an incident wave crest"
    input Real center,before,after;
    output Real curvature;
  equation
    curvature=(2*center-before-after)/(crestStep*crestStep);
  end CrestCurvature;

  model Spill "Resolve a breaking ridge at its downwind shoulder"
    input Real wind,xx,yy,xy,variance,curvature,gx,gy,footprint,packetY,detailX,distant;
    output Real strength;
  protected
    Real jacobian,severity,coverage,x,onset,threshold;
    Ramp spilling(value=severity,lower=threshold-.36,upper=threshold+.25);
    Ramp lip(value=abs(gx+.035+.12*gy),lower=.026,upper=.088+min(.085,max(.012,.45*footprint)));
    Ramp breeze(value=wind,lower=3.4,upper=5);
    Ramp energy(value=packetY+.51*detailX,lower=-.16,upper=.49);
  equation
    jacobian=(1-xx)*(1-yy)-xy*xy;
    severity=(1-jacobian)/sqrt(max(.0001,variance))+min(.26,max(-.26,1.1*curvature));
    // Schwendeman & Thomson (2015), Table 2. Use an upper tail quantile
    // corrected for the finite number of short modes on the surface.
    coverage=2.81e-5*max(0,wind-3.4)^2.76;
    x=sqrt(-2*log(min(.08,max(1e-6,.81*coverage))));
    onset=x-(2.515517+x*(.802853+.010328*x))/(1+x*(1.432788+x*(.189269+.001308*x)));
    threshold=.64*onset+.50;
    strength=breeze.fraction*spilling.fraction*(1-lip.fraction)*
      ((.36+.96*energy.fraction)*(1-distant)+(.012+.66*energy.fraction)*distant);
  end Spill;

  model Advection "Backtrace the lip at phase speed and residual bubbles at drift speed"
    input Real elapsed,dx,dy,currentX,currentY,wind,windFraction,crestSpeed,xx,xy;
    output Real traceX,traceY,crestX,crestY;
  protected
    Real along,across;
  equation
    along=windFraction*wind+crestSpeed*min(.28,max(-.28,xx));
    across=crestSpeed*min(.28,max(-.28,xy));
    traceX=elapsed*(currentX+along*dx-across*dy);
    traceY=elapsed*(currentY+along*dy+across*dx);
    crestX=elapsed*(currentX+crestSpeed*dx);
    crestY=elapsed*(currentY+crestSpeed*dy);
  end Advection;

  model HistoryUV "Trace bubbles and active crests into the previous moving patch"
    input Real east,north,previousX,previousY,width,curvature,elapsed,dx,dy;
    input Real currentX,currentY,wind,windFraction,crestSpeed,xx,xy;
    output Real backU,backV,crestU,crestV;
  protected
    Advection travel(elapsed=elapsed,dx=dx,dy=dy,currentX=currentX,currentY=currentY,
      wind=wind,windFraction=windFraction,crestSpeed=crestSpeed,xx=xx,xy=xy);
    PatchUV bubbles(east=east-travel.traceX-previousX,north=north-travel.traceY-previousY,
      width=width,curvature=curvature);
    PatchUV crest(east=east-travel.crestX-previousX,north=north-travel.crestY-previousY,
      width=width,curvature=curvature);
  equation
    backU=bubbles.u;
    backV=bubbles.v;
    crestU=crest.u;
    crestV=crest.v;
  end HistoryUV;

  model HistoryWindow "Discard off-patch history without wrapping foam onto the opposite edge"
    input Real active,backU,backV,crestU,crestV;
    output Real film,lip;
  equation
    film=noEvent(if active>.5 and min(backU,backV)>0 and max(backU,backV)<1 then 1 else 0);
    lip=noEvent(if film>.5 and min(crestU,crestV)>0 and max(crestU,crestV)<1 then 1 else 0);
  end HistoryWindow;

  model HistorySpread "Anisotropic diffusion in the nonuniform history grid"
    input Real crestU,crestV,backU,backV,dx,dy,width,curvature,elapsed;
    output Real lipU,lipV,foamU,foamV;
  protected
    Real lip,foam;
  equation
    lip=sqrt(1.35*elapsed);
    foam=sqrt(.09*elapsed);
    lipU=-dy*lip/(width+2*curvature*abs(crestU-.5));
    lipV=dx*lip/(width+2*curvature*abs(crestV-.5));
    foamU=dx*foam/(width+2*curvature*abs(backU-.5));
    foamV=dy*foam/(width+2*curvature*abs(backV-.5));
  end HistorySpread;

  model Persistence "Decay a passing crest and its longer-lived residual bubbles"
    input Real elapsed,wind,crossing,source,lip,lipA,lipB,bubbles,foamA,foamB;
    output Real fresh,residual;
  protected
    Ramp breeze(value=wind,lower=7,upper=15);
    Real response,lifetime,previous,foam;
  equation
    previous=.44*lip+.28*(lipA+lipB);
    foam=.6*bubbles+.2*(foamA+foamB);
    response=1-exp(-elapsed/noEvent(if source>previous then .18 else .42));
    fresh=previous+(source-previous)*response;
    lifetime=(1.2+1.5*breeze.fraction)*(1+.47*crossing);
    residual=foam*exp(-elapsed/lifetime);
  end Persistence;

  model Deposit "Residual film from recent surface entries"
    input Real distanceSquared,load;
    output Real added;
  protected
    Ramp edge(value=distanceSquared,lower=.01,upper=.08+.36*load);
  equation
    added=load*(1-edge.fraction);
  end Deposit;

  model EntryDeposit "Keep the strongest contribution from overlapping water entries"
    input Real east,north,x,y,load,previous;
    output Real added;
  protected
    Deposit hit(distanceSquared=(east-x)^2+(north-y)^2,load=load);
  equation
    added=max(previous,hit.added);
  end EntryDeposit;

  model Coverage "Combine independent foam layers before quantization"
    input Real oldFilm,source,entrained,deposit,elapsed;
    output Real total;
  protected
    Real film;
  equation
    film=max(1-(1-oldFilm)*exp(-.75*elapsed*source),.88*entrained);
    total=1-(1-film)*exp(-elapsed*9*deposit);
  end Coverage;

  model Gradient "Filter unresolved optical slope for a coarse atlas texel"
    input Real wind,exposure,cellSize,distant;
    output Real scale;
  protected
    // Cox & Munk's measured slope variance rises with wind speed.
    Ramp chop(value=wind,lower=3.5,upper=13);
    Ramp unresolved(value=cellSize,lower=.85,upper=2.4);
  equation
    scale=(.7+.95*chop.fraction)*exposure*(1-.5*unresolved.fraction)*(1-.52*distant);
  end Gradient;

  model FilmTexel "Dither eight-bit foam history and store the optical slope in world axes"
    input Real fresh,residual,pixelX,pixelY,clock,gx,gy,dx,dy,scale;
    output Real crest,film,east,north;
  protected
    Real position,frame,seed,rounding;
  equation
    position=.06711056*pixelX+.00583715*pixelY;
    frame=37.082039*clock;
    seed=52.9829189*(position-noEvent(floor(position)))+(frame-noEvent(floor(frame)));
    rounding=seed-noEvent(floor(seed));
    crest=noEvent(floor(255*fresh+rounding))/255;
    film=noEvent(floor(255*residual+rounding))/255;
    east=min(1,max(0,128/255+.8*((gx*dx-gy*dy)*scale)));
    north=min(1,max(0,128/255+.8*((gx*dy+gy*dx)*scale)));
  end FilmTexel;

  model FilmPixel "Merge residual foam and record the filtered optical slope in world axes"
    input Real fresh,residual,source,entrained,deposit,elapsed,pixelX,pixelY,clock;
    input Real gx,gy,dx,dy,wind,exposure,spanX,spanY,distant;
    output Real crest,film,east,north;
  protected
    Coverage layer(oldFilm=residual,source=source,entrained=entrained,deposit=deposit,elapsed=elapsed);
    Gradient slope(wind=wind,exposure=exposure,cellSize=max(spanX,spanY),distant=distant);
    FilmTexel pixel(fresh=fresh,residual=layer.total,pixelX=pixelX,pixelY=pixelY,clock=clock,
      gx=gx,gy=gy,dx=dx,dy=dy,scale=slope.scale);
  equation
    crest=pixel.crest;
    film=pixel.film;
    east=pixel.east;
    north=pixel.north;
  end FilmPixel;
  annotation(Documentation(info="<html>
<p>The incident elevations used for crest detection are spaced 2 m apart downwind. Use
<code>PatchUV</code> to relate a world position to the local mesh when comparing fresh
breaking with drifting foam.</p>
</html>"));
end Whitecap;
