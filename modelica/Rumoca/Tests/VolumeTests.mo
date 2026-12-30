within Rumoca.Tests;
model VolumeTests "Coverage, clipping and sample budgets for volume rays"
  import Rumoca.Rendering.EarthAtmosphere;
  import Rumoca.Rendering.Volume;
  Volume.FlowMode exhaust(kind=0,slab=0),shock(kind=1,slab=0),impact(kind=2,slab=0);
  Volume.FlowMode wing(kind=3,slab=0),nozzle(kind=4,slab=5),whole(kind=4,slab=-1);
  Volume.Proxy crash(kind=2),burner(kind=4);
  Rumoca.Rendering.EarthOptics.FlowTap tap(entry=1,width=0.5,index=1,
    eyeX=-2,eyeY=3,eyeZ=4,rayX=0,rayY=-0.8,rayZ=0.6,floorY=1.5);
  Volume.Interval ray(eyeX=-2,eyeY=0,eyeZ=0,dirX=1,dirY=0,dirZ=0,solid=10,kind=4,ground=-1);
  Volume.SegmentPlan full(entry=ray.entryPoint,width=ray.width,instance=whole.instance,clipToSolid=0,viewScale=2);
  Volume.SegmentPlan farSlab(entry=ray.entryPoint,width=ray.width,instance=0,clipToSolid=0,viewScale=2);
  Volume.SegmentPlan nearSlab(entry=ray.entryPoint,width=ray.width,instance=nozzle.instance,clipToSolid=0,viewScale=2);
  Volume.SegmentPlan clipped(entry=ray.entryPoint,width=ray.width,instance=-1,clipToSolid=1,viewScale=2);
  Volume.StraightInk transparent(lightR=0,lightG=0,lightB=0,weight=0);
  Volume.RayPlan mesh(eyeX=-2,eyeY=0,eyeZ=0,deltaX=2.5,deltaY=0,deltaZ=0,
    viewDepth=5,hitDepth=4,clipped=1,kind=3,slab=0,ground=-1,
    eyeUp=1998.25,deltaUp=2.5,sunCosine=0.5);
  Volume.RayPlan world(eyeX=-2,eyeY=0,eyeZ=0,deltaX=0.5,deltaY=0,deltaZ=0,
    viewDepth=1,hitDepth=4,clipped=1,kind=3,slab=-1,ground=-1,
    eyeUp=1998.25,deltaUp=0.5,sunCosine=0.5);
  Volume.RayPlan occluded(eyeX=-2,eyeY=0,eyeZ=0,deltaX=0.5,deltaY=0,deltaZ=0,
    viewDepth=1,hitDepth=2,clipped=1,kind=0,slab=-1,ground=-1,
    eyeUp=100,deltaUp=0,sunCosine=1);
  Volume.Transfer heat(x=0.25,y=0.2,z=0,aboveFloor=1,observerAxial=0,observerRadial=0,
    sightRadius=0,kind=4,strength=0.85,age=0,water=0,billow=0.6,eddy=0.8,sunY=1,sunZ=0,
    height=1,solarSine=1,lobe=0,storm=0,moonlight=0,opacity=0.4,width=ray.width);
  Rumoca.Rendering.BurnerSample nozzleGas(axial=0.25,radial=0.2,billow=0.6,eddy=0.8,strength=0.85);
  Volume.Accumulate expected(opacity=0.4,width=ray.width,red=nozzleGas.red,green=nozzleGas.green,
    blue=nozzleGas.blue,extinction=nozzleGas.extinction);
  Rumoca.Rendering.CloudProbe firstLow(index=0,quality=low.quality);
  Rumoca.Rendering.CloudProbe firstHigh(index=0,quality=high.quality);
  EarthAtmosphere.CloudMarch low(detail=-1,entry=0,exitDistance=4);
  EarthAtmosphere.CloudMarch split(detail=0.5,entry=0,exitDistance=4);
  EarthAtmosphere.CloudMarch high(detail=3,entry=0,exitDistance=4);
  EarthAtmosphere.CloudMarch empty(detail=1,entry=4,exitDistance=4);
  EarthAtmosphere.CloudStep last(cursor=3,exitDistance=4,opacity=0.992);
  EarthAtmosphere.CloudStep hidden(cursor=3,exitDistance=4,opacity=0.9921);
  EarthAtmosphere.CloudStep atDepth(cursor=4,exitDistance=4,opacity=0);
  EarthAtmosphere.CloudLighting thin(mass=0.0009),lit(mass=0.001);
  EarthAtmosphere.LightTap direct(index=1,quality=high.quality,skylight=0);
  EarthAtmosphere.LightTap sky(index=1,quality=high.quality,skylight=1);
equation
  assert(abs(mesh.width*mesh.count-0.5)+abs(mesh.first-1.5)+abs(mesh.depth-3)<1e-8 and occluded.width<=0,
    "Stop at the opaque hit and reject a volume hidden behind a nearer surface");
  assert(abs(mesh.first-world.first)+abs(mesh.width-world.width)+abs(mesh.lobe-world.lobe)+
    abs(mesh.height-world.height)+abs(world.height-2)<1e-8,
    "A mesh exit point and a world ray light the same midpoint of the visible gas");
  assert(heat.weight>0 and abs(heat.weight-expected.weight)+abs(heat.red-expected.lightR)+
    abs(heat.green-expected.lightG)+abs(heat.blue-expected.lightB)<1e-8,
    "Transfer uses the selected emitter spectrum and the transmittance of preceding samples");
  assert(EarthAtmosphere.CloudBudget.directCapacity==6 and EarthAtmosphere.CloudBudget.skyCapacity==2
    and EarthAtmosphere.CloudBudget.maxSteps==128,"Cloud loops must use the model's static sample budgets");
  assert(low.quality<0.5 and abs(firstLow.count-2)<1e-8 and split.skyEnabled<0.5 and
    abs(high.quality-2)+abs(firstHigh.count-6)<1e-8 and high.skyEnabled>0.5,
    "Clamped detail sets the direct and diffuse light probe budgets");
  assert(empty.enabled<0.5 and high.enabled>0.5 and last.enabled>0.5 and
    hidden.enabled+atDepth.enabled+thin.enabled<0.5 and lit.enabled>0.5,
    "Only unoccluded cloud cells at or above the density threshold need lighting");
  assert(direct.coarse<0.5 and sky.coarse>0.5,
    "The second sky tap uses coarse vapor even when the direct beam retains fine detail");
  assert(exhaust.exhaust>0 and shock.exhaust<0.5 and shock.wing<0.5 and
    impact.impact>0 and wing.wing>0 and nozzle.burner>0,
    "Use the requested exhaust, condensation, impact or burner material");
  assert(exhaust.needsEddy+shock.needsEddy<0.5 and
    impact.needsEddy+wing.needsEddy+nozzle.needsEddy>2.5,
    "Only impacts, wing vapor and nozzles need the fine noise texture");
  assert(wing.instance<0 and impact.instance<0 and whole.instance<0 and
    crash.sphere>0 and abs(burner.instances-6)<1e-8,
    "Only a sliced nozzle uses the requested instance and only an impact is spherical");
  assert(abs(tap.sampleX+2)+abs(tap.sampleY-1.6)+abs(tap.sampleZ-5.05)<1e-8 and
    abs(tap.aboveFloor-0.1)+abs(tap.axial-2.5)+abs(tap.radial-5)<1e-8,
    "Use midpoint positions, surface-relative height and the emitter sight line");
  assert(abs(nearSlab.first-full.first)<1e-8 and
    abs(farSlab.first+farSlab.count*ray.width-ray.exitPoint)<1e-8,
    "Near and far faces must meet the clipped ray interval");
  assert(abs(6*nearSlab.count-full.count)<1e-8 and abs(full.count*ray.width-1)<1e-8,
    "The six nozzle slabs must cover every midpoint once");
  assert(abs(nearSlab.depth-19/6)<1e-8 and abs(clipped.depth-3)<1e-8,
    "Use the slab centre for a sliced draw and the front face for clipping");
  assert(abs(transparent.red)+abs(transparent.green)+abs(transparent.blue)<1e-8,
    "Zero coverage must leave finite black radiance");
end VolumeTests;
