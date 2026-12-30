within Rumoca.Tests;
model EarthPlanetTests "Planet textures, cloud integration and catalog star footprints"
  import Rumoca.Rendering.EarthAtmosphere;
  import Rumoca.Rendering.EarthOptics;
  import Rumoca.Rendering.EarthPlanet;
  import Rumoca.Rendering.OceanDome;
  EarthPlanet.ShellOffsets shells(radius=1000000,base=1000,top=2000);
  EarthPlanet.ViewRay upright(u=0.5,v=0.75,verticalSign=1,
    eyeX=2,eyeY=0,eyeZ=0,forwardX=-1,forwardY=0,forwardZ=0,
    rightX=0,rightY=2,rightZ=0,upX=0,upY=0,upZ=2,sunX=1,sunY=0,sunZ=0);
  EarthPlanet.ViewRay flipped(u=0.5,v=0.25,verticalSign=-1,
    eyeX=2,eyeY=0,eyeZ=0,forwardX=-1,forwardY=0,forwardZ=0,
    rightX=0,rightY=2,rightZ=0,upX=0,upY=0,upZ=2,sunX=1,sunY=0,sunZ=0);
  EarthPlanet.ShellPlan nearby(cloudStart=0.004,cloudEnd=0.005,cloudEnabled=1,pixelAngle=0.001,radius=6378137);
  EarthPlanet.ShellPlan distant(cloudStart=0.5,cloudEnd=0.501,cloudEnabled=1,pixelAngle=0.001,radius=6378137);
  EarthPlanet.ShellPlan clearAir(cloudStart=0.004,cloudEnd=0.005,cloudEnabled=0,pixelAngle=0.001,radius=6378137);
  EarthPlanet.Interval ascending(startRadius=1,endRadius=3,index=0,radius=100,count=4,eyeAlong=0,concentrate=1);
  EarthPlanet.Interval descending(startRadius=1,endRadius=3,index=3,radius=100,count=4,eyeAlong=-3,concentrate=1);
  EarthPlanet.CloudProfile centre(u=0.25,v=0.5,width=4,height=3,forecast=1,cloudFraction=0.5,
    x=1,y=0,z=0,eyeX=1,eyeY=0,eyeZ=0,originX=1,originY=0,originZ=0,
    eastX=0,eastY=1,eastZ=0,northX=0,northY=0,northZ=1,radius=6378137,pixelAngle=0.001,
    driftX=1000,driftY=0);
  EarthPlanet.Moisture vapour(coarse=0.5,middle=0.6,fine=0.7,
    midWeight=centre.midWeight,fineWeight=centre.fineWeight,lowCloud=0.75);
  EarthOptics.StarCell positiveCorner(x=1,y=1,z=1);
  EarthOptics.StarCell negativeCorner(x=-1,y=-1,z=-1);
  EarthOptics.StarFrame oblique(x=0,y=0,z=1,dxX=0.001,dxY=0,dxZ=0,dyX=0.0005,dyY=0.002,dyZ=0);
  EarthOptics.StarFootprint star(x=0.0025,y=0.002,z=0,
    ux=oblique.ux,uy=oblique.uy,uz=oblique.uz,vx=oblique.vx,vy=oblique.vy,vz=oblique.vz);
  EarthAtmosphere.LayerSample blocked(eyeDepth=500,viewZ=-1,entry=1,exitDistance=2,
    clipX=0.5,clipY=-0.5,clipW=1);
  EarthAtmosphere.LayerSample partialLayer(eyeDepth=1500,viewZ=-1,entry=1,exitDistance=2,
    clipX=0.5,clipY=-0.5,clipW=1);
  EarthAtmosphere.LayerSample fullLayer(eyeDepth=3000,viewZ=-1,entry=1,exitDistance=2,
    clipX=0.5,clipY=-0.5,clipW=1);
  EarthAtmosphere.LayerSample outside(eyeDepth=3000,viewZ=-1,entry=1,exitDistance=2,
    clipX=1.1,clipY=-0.5,clipW=1);
  EarthAtmosphere.LayerSample behind(eyeDepth=3000,viewZ=-1,entry=1,exitDistance=2,
    clipX=0.5,clipY=-0.5,clipW=-1);
  OceanDome.AtlasRefresh calm(now_s=0.1,previous_s=0,storm=0,unchanged=1);
  OceanDome.AtlasRefresh flash(now_s=0.1,previous_s=0,storm=0.8,unchanged=1);
  OceanDome.AtlasRefresh rewind(now_s=1,previous_s=1.01,storm=0,unchanged=1);
  OceanDome.AtlasRefresh changed(now_s=1,previous_s=1,storm=0,unchanged=0);
  OceanDome.AtlasRay clearDay(u=0.5,v=0.5,sunE=1,sunN=0,sunU=0,moonE=0,moonN=0,moonU=0,
    travelE=0,travelN=0,storm=0,detail=2);
  OceanDome.AtlasRay overcast(u=0.5,v=0,sunE=1,sunN=0,sunU=0,moonE=0,moonN=0,moonU=0,
    travelE=0,travelN=0,storm=1,detail=2);
  OceanDome.StormTransfer first(r=0,g=0,b=0,through=1,east=overcast.east,north=overcast.north,
    up=overcast.up,dusk=overcast.dusk,steps=overcast.steps,index=0,travelE=0,travelN=0,
    sunE=1,sunN=0,sunU=0);
equation
  assert(abs(shells.atmosphereOffset-0.177225)<1e-10 and abs(shells.cloudBaseOffset-0.002001)<1e-10
    and abs(shells.cloudTopOffset-0.004004)<1e-10,"The shell offsets preserve the squared radii");
  assert(abs(upright.rayZ-flipped.rayZ)<1e-10 and abs(upright.scatter+sqrt(0.5))<1e-10,
    "Top-down and bottom-up textures trace the same unit ray");
  assert(abs(nearby.cloudCells-24)<1e-10 and abs(distant.cloudCells-7)<1e-10,
    "Cloud volume detail decreases as a pixel footprint grows");
  assert(abs(clearAir.clearCells-12)<1e-10 and clearAir.cloudy<0.5,
    "Disabled clouds preserve a single clear atmosphere interval");
  assert(abs(ascending.lengthM-12.5)<1e-10 and abs(descending.lengthM-ascending.lengthM)<1e-10
    and abs(ascending.distance+descending.distance-4)<1e-10,
    "Ascent and descent concentrate samples at opposite ends of the interval");
  assert(abs(centre.mapU-0.375)<1e-10 and abs(centre.mapV-0.5)<1e-10 and abs(centre.coarseX+1.52)<1e-10,
    "Forecast samples use texel centres and advect the local volume in kilometres");
  assert(abs(vapour.moisture-0.629)<1e-10 and abs(centre.weight-1)<1e-10,
    "The nearest cloud uses all three vapour bands and the low-cloud forecast");
  assert(abs(positiveCorner.address-16383)<1e-10 and abs(negativeCorner.address-16384)<1e-10,
    "Cube corners select the last positive X texel and the first negative X texel");
  assert(abs(star.radiusSquared-5)<1e-10 and star.visible>0.5,
    "Two horizontal pixels and one vertical pixel remain visible in an oblique frame");
  assert(blocked.march<0.5 and blocked.cached<0.5,
    "A surface before cloud entry occludes the entire layer");
  assert(partialLayer.march>0.5 and partialLayer.cached<0.5 and abs(partialLayer.clipDistance-1.5)<1e-10,
    "A surface inside the cloud clips the integration at its depth in kilometres");
  assert(fullLayer.march<0.5 and fullLayer.cached>0.5 and abs(fullLayer.u-0.75)<1e-10 and abs(fullLayer.v-0.25)<1e-10,
    "An unobstructed layer samples the saved projection at its texture coordinates");
  assert(outside.march>0.5 and outside.cached<0.5 and behind.march>0.5 and behind.cached<0.5,
    "Rays outside the saved image or behind its camera require fresh integration");
  assert(calm.reuse>0 and flash.reuse<0.5 and rewind.reuse<0.5 and changed.reuse<0.5,
    "Flash timing, rewind and a changed sky invalidate the radiance atlas");
  assert(clearDay.cumulus>0 and clearDay.steps<0.5 and abs(clearDay.through-1)<1e-10,
    "Fair cumulus replaces the thin cloud layer without counting its opacity twice");
  assert(overcast.up<0 and overcast.cumulus<0.5 and abs(overcast.steps-12)<1e-10 and
    first.red>=0 and first.green>=0 and first.blue>=0 and first.transmission>=0 and first.transmission<=1,
    "A storm ray below the horizon samples the curved layer without negative light or optical gain");
end EarthPlanetTests;
