// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package Volume "Ray integration for body-fixed flows and surface impacts"
  constant Real taps=18 "Midpoint evaluations across a complete ray";
  constant Real slabs=6 "Depth-tested instances in a sliced nozzle";

  model Variate "Exact 32-bit state, uniform sample and high byte for volume textures"
    input Real seed,restartCloud;
    output Real nextSeed,value,octet;
  protected
    Real word;
  equation
    word=(if noEvent(restartCloud>0) then 7919 else seed)*1664525+1013904223;
    nextSeed=word-4294967296*noEvent(floor(word/4294967296));
    value=nextSeed/4294967296;
    octet=noEvent(floor(256*value));
  end Variate;

  model CloudPass "Ray integration budget and snapped shadow tile centred on the observer"
    input Real detail,aspect,viewportWidth,east,north;
    output Real width,height,columns,rows,centerEast,centerNorth;
  protected
    Real pixels,ratio;
  equation
    pixels=if noEvent(detail<1) then 82000 elseif noEvent(detail<2) then 166000 else 312000;
    ratio=if noEvent(aspect>0) then aspect else 1;
    width=min(max(256,viewportWidth),noEvent(floor(sqrt(pixels*ratio)+.5)));
    height=max(1,noEvent(floor(width/ratio+.5)));
    rows=64*(detail+1);
    columns=2*rows;
    centerEast=noEvent(floor(east*(rows/48000)))*(48/rows);
    centerNorth=noEvent(floor(north*(rows/48000)))*(48/rows);
  end CloudPass;

  model AtmosphereOrder "Compositing priorities ahead of body-fixed volumes"
    output Real water,clouds;
  equation
    // Translucent water writes its surface depth. Resolve that depth before
    // the cloud layer integrates the column between the surface and the eye.
    water=-3;
    clouds=-2;
  end AtmosphereOrder;

  model Materials "Contiguous material IDs available for constant folding"
    constant Integer count=5 "Exhaust, shock condensation, impact, wing vapor and burner";
  end Materials;

  model FlowMode "Choose one material and its texture and depth requirements per ray"
    input Real kind "0 exhaust, 1 shock, 2 impact, 3 wing vapor, 4 nozzle";
    input Real slab "Negative for a single pass, otherwise the requested nozzle slice";
    output Real needsEddy,burner,exhaust,impact,wing,instance;
  equation
    needsEddy=noEvent(if kind>1.5 then 1 else 0);
    burner=noEvent(if kind>3.5 then 1 else 0);
    exhaust=noEvent(if kind<0.5 then 1 else 0);
    impact=noEvent(if kind>1.5 and kind<2.5 then 1 else 0);
    wing=noEvent(if kind>=2.5 then 1 else 0);
    instance=noEvent(if burner>0 then slab else -1);
  end FlowMode;

  model Proxy "Depth sampling and draw order for a single body-fixed volume"
    input Real kind;
    output Real sphere,clipped,instances,priority;
  protected
    FlowMode mode(kind=kind,slab=-1);
  equation
    sphere=mode.impact;
    clipped=noEvent(if abs(kind-1)<0.5 or abs(kind-3)<0.5 then 1 else 0);
    instances=noEvent(if mode.burner>0 then slabs else 1);
    priority=noEvent(if instances>1 then -1 else 0);
  end Proxy;

  model Interval "Clip a local unit ray against the volume and the first opaque surface"
    input Real eyeX,eyeY,eyeZ,dirX,dirY,dirZ;
    input Real solid "Distance along the local ray to the nearest opaque hit";
    input Real kind,ground;
    output Real entryPoint,exitPoint,width,sightRadius;
  protected
    Real dx,dy,dz,ax,ay,az,bx,by,bz,boxEntry,boxExit;
    Real centre,halfChord,sphereExit,plane;
  equation
    dx=if noEvent(dirX<0) then min(-1e-8,dirX) else max(1e-8,dirX);
    dy=if noEvent(dirY<0) then min(-1e-8,dirY) else max(1e-8,dirY);
    dz=if noEvent(dirZ<0) then min(-1e-8,dirZ) else max(1e-8,dirZ);
    ax=(-0.5-eyeX)/dx;
    ay=(-0.5-eyeY)/dy;
    az=(-0.5-eyeZ)/dz;
    bx=(0.5-eyeX)/dx;
    by=(0.5-eyeY)/dy;
    bz=(0.5-eyeZ)/dz;
    boxEntry=max(min(ax,bx),max(min(ay,by),min(az,bz)));
    boxExit=min(max(ax,bx),min(max(ay,by),max(az,bz)));
    // A crash expands from a sphere above land or water. A submerged
    // observer enters through the surface rather than the lower hemisphere.
    centre=-(eyeX*dirX+eyeY*dirY+eyeZ*dirZ);
    halfChord=sqrt(max(0,0.25-(eyeX+dirX*centre)^2-(eyeY+dirY*centre)^2-(eyeZ+dirZ*centre)^2));
    plane=(ground-eyeY)/dy;
    sphereExit=min(centre+halfChord,if noEvent(dy<0) then plane else solid);
    entryPoint=max(0,if noEvent(abs(kind-2)<0.5) then
      max(centre-halfChord,if noEvent(dy>0) then plane else 0) else boxEntry);
    exitPoint=min(solid,if noEvent(abs(kind-2)<0.5) then sphereExit else boxExit);
    width=max(0,exitPoint-entryPoint)/taps;
    sightRadius=sqrt((eyeY+dirY*(0.5-eyeX)/max(1e-5,dirX))^2+
                     (eyeZ+dirZ*(0.5-eyeX)/max(1e-5,dirX))^2);
  end Interval;

  model SegmentPlan "Read the whole interval or a single far-to-near nozzle slab"
    input Real entry,width,instance "Negative instance integrates the entire interval";
    input Real clipToSolid,viewScale;
    output Real first,depth,count,opaque;
  protected
    Real centre;
  equation
    count=noEvent(if instance<0 then taps else taps/slabs);
    first=noEvent(if instance<0 then entry else entry+(slabs-1-instance)*count*width);
    centre=first+noEvent(if instance<0 then 0.5 else count*0.5)*width;
    depth=viewScale*noEvent(if clipToSolid>0 then entry else centre);
    opaque=0.995;
  end SegmentPlan;

  model RayPlan "Visible part of a ray, specified in emitter and world coordinates"
    input Real eyeX,eyeY,eyeZ,deltaX,deltaY,deltaZ "Origin and displacement in emitter coordinates";
    input Real viewDepth,hitDepth,clipped "Depth of displacement and opaque hit in the same units";
    input Real kind,slab,ground;
    input Real eyeUp,deltaUp,sunCosine;
    output Real rayX,rayY,rayZ,first,width,count,depth,opaque,sightRadius;
    output Real lobe,height,needsEddy;
  protected
    Real distance,inverseDistance,depthScale;
    FlowMode mode(kind=kind,slab=slab);
    Interval span(eyeX=eyeX,eyeY=eyeY,eyeZ=eyeZ,dirX=rayX,dirY=rayY,dirZ=rayZ,
      solid=noEvent(if clipped>0 then hitDepth*distance/max(1e-12,viewDepth) else 1e10),kind=kind,ground=ground);
    SegmentPlan plan(entry=span.entryPoint,width=span.width,instance=mode.instance,
      clipToSolid=clipped,viewScale=depthScale);
    EarthOptics.VolumeRay light(mu=sunCosine,eyeUp=eyeUp,rayUp=deltaUp,
      entry=span.entryPoint,exitDistance=span.exitPoint,scale=distance);
  equation
    distance=sqrt(max(1e-24,deltaX^2+deltaY^2+deltaZ^2));
    inverseDistance=1/distance;
    depthScale=viewDepth*inverseDistance;
    rayX=deltaX*inverseDistance;
    rayY=deltaY*inverseDistance;
    rayZ=deltaZ*inverseDistance;
    first=plan.first;
    width=span.width;
    count=plan.count;
    depth=plan.depth;
    opaque=plan.opaque;
    sightRadius=span.sightRadius;
    lobe=light.lobe;
    height=light.height;
    needsEddy=mode.needsEddy;
    annotation(Documentation(info="<html><p>Both displacements represent the same point on the ray.
    A proxy mesh supplies its exit point and camera depth. A world ray supplies one metre
    of travel and its image in emitter coordinates. The first opaque hit limits both
    the sample spacing and the altitude used to illuminate condensation.</p></html>"));
  end RayPlan;

  model StraightInk "Convert accumulated radiance for a straight-alpha material"
    input Real lightR,lightG,lightB,weight;
    output Real red,green,blue,opacity;
  protected
    Real denominator;
  equation
    denominator=max(0.001,weight);
    red=lightR/denominator;
    green=lightG/denominator;
    blue=lightB/denominator;
    opacity=weight;
  end StraightInk;

  model Field "Coarse advected density, sampled in a periodic three-dimensional field"
    input Real x,y,z,age,kind;
    output Real u,v,w;
  equation
    u=if noEvent(kind>3.5) then 4*x+5.2*age else
      if noEvent(abs(kind-2)<0.5) then 7*x else 13*x+9*age;
    v=if noEvent(kind>3.5) then 6*y else
      if noEvent(abs(kind-2)<0.5) then 7*1.18*y-1.9*age else 7*y;
    w=if noEvent(kind>3.5) then 6*z else 7*z;
  end Field;

  model Eddy "Smaller rolls carried by the coarse flow"
    input Real x,y,z,age,kind,billow;
    output Real u,v,w;
  equation
    u=if noEvent(kind>3.5) then 9*x+11*age else
      if noEvent(kind>2.5) then 31*x+21*age else 21*x+2*billow;
    v=if noEvent(kind>3.5) then 19*y+billow else
      if noEvent(kind>2.5) then 14*y else 21*1.18*y+2*billow-4*age;
    w=if noEvent(kind>1.5 and kind<2.5) then 21*z+2*billow else 19*z;
  end Eddy;

  model BillowTap "Position and periodic density address at one interval midpoint"
    input Real first,width,index,eyeX,eyeY,eyeZ,rayX,rayY,rayZ,ground,age,kind;
    output Real x,y,z,aboveFloor,axial,radial,u,v,w;
  protected
    EarthOptics.FlowTap tap(entry=first,width=width,index=index,eyeX=eyeX,eyeY=eyeY,eyeZ=eyeZ,
      rayX=rayX,rayY=rayY,rayZ=rayZ,floorY=ground);
    Field field(x=x,y=y,z=z,age=age,kind=kind);
    EarthAtmosphere.NoiseSite site(x=field.u,y=field.v,z=field.w,octave=0);
  equation
    x=tap.sampleX;
    y=tap.sampleY;
    z=tap.sampleZ;
    aboveFloor=tap.aboveFloor;
    axial=tap.axial;
    radial=tap.radial;
    u=site.u;
    v=site.v;
    w=site.w;
  end BillowTap;

  model EddyTap "Periodic detail address modulated by the preceding density sample"
    input Real x,y,z,age,kind,billow;
    output Real u,v,w;
  protected
    Eddy eddy(x=x,y=y,z=z,age=age,kind=kind,billow=billow);
    EarthAtmosphere.NoiseSite site(x=eddy.u,y=eddy.v,z=eddy.w,octave=0);
  equation
    u=site.u;
    v=site.v;
    w=site.w;
  end EddyTap;

  model LocalSample "Shared shape, lighting and turbulence inputs to the material laws"
    input Real x,y,z,kind,billow,eddy,sunY,sunZ;
    output Real axial,radial,lightSide,turbulence,roundRadius,plumeRadius,rise;
  equation
    axial=0.5-x;
    radial=sqrt(y*y+z*z);
    lightSide=(y*sunY+z*sunZ)/max(0.02,radial);
    turbulence=if noEvent(kind>2.5) then 0.63*billow+0.37*eddy else billow;
    rise=1.18*y;
    roundRadius=sqrt(x*x+y*y+z*z);
    plumeRadius=sqrt(x*x+rise*rise+z*z);
  end LocalSample;

  model Accumulate "Premultiplied radiance and opacity contributed by one ray segment"
    input Real opacity,width,red,green,blue,extinction;
    output Real lightR,lightG,lightB,weight;
  equation
    weight=(1-opacity)*(1-exp(-extinction*width*12));
    lightR=weight*red;
    lightG=weight*green;
    lightB=weight*blue;
  end Accumulate;

  model Transfer "Radiance and opacity deposited by one cell of a vehicle volume"
    input Real x,y,z,aboveFloor,observerAxial,observerRadial,sightRadius;
    input Real kind,strength,age,water,billow,eddy,sunY,sunZ;
    input Real height,solarSine,lobe,storm,moonlight,opacity,width;
    output Real red,green,blue,weight;
  protected
    FlowMode mode(kind=kind,slab=-1);
    LocalSample q(x=x,y=y,z=z,kind=kind,billow=billow,eddy=eddy,sunY=sunY,sunZ=sunZ);
    BurnerSample duct(axial=q.axial,radial=q.radial,billow=billow,eddy=eddy,strength=strength);
    ExhaustSample jet(axial=q.axial,radial=q.radial,turbulence=q.turbulence,strength=strength,
      observerAxial=observerAxial,observerRadial=observerRadial,sightRadius=sightRadius);
    ImpactSample splash(distance=q.roundRadius,stretched=q.plumeRadius,up=q.rise,height=aboveFloor,
      billow=billow,curl=eddy,age=age,water=water,strength=strength);
    CondensationSample cloud(axial=q.axial,up=y,side=z,turbulence=q.turbulence,strength=strength,
      wake=mode.wing,height_km=height,solarSine=solarSine,forwardLobe=lobe,storm=storm,
      lightSide=q.lightSide,moonlight=moonlight);
    Accumulate cell(opacity=opacity,width=width,
      red=noEvent(if mode.burner>0 then duct.red elseif mode.exhaust>0 then jet.red elseif mode.impact>0 then splash.red else cloud.red),
      green=noEvent(if mode.burner>0 then duct.green elseif mode.exhaust>0 then jet.green elseif mode.impact>0 then splash.green else cloud.green),
      blue=noEvent(if mode.burner>0 then duct.blue elseif mode.exhaust>0 then jet.blue elseif mode.impact>0 then splash.blue else cloud.blue),
      extinction=noEvent(if mode.burner>0 then duct.extinction elseif mode.exhaust>0 then jet.extinction elseif mode.impact>0 then splash.extinction else cloud.extinction));
  equation
    red=cell.lightR;
    green=cell.lightG;
    blue=cell.lightB;
    weight=cell.weight;
  end Transfer;
  annotation(Documentation(info="<html>
<p><code>Interval</code> clips a unit viewing ray against the volume and the first opaque
surface. The full integration uses 18 midpoint samples. A sliced pass instead evaluates a
portion of that interval.</p>
</html>"));
end Volume;
