within Rumoca.Tests;
model EarthPlanetTests "Planet textures, cloud integration and catalog star footprints"
  import Rumoca.Rendering.EarthAtmosphere;
  import Rumoca.Rendering.EarthOptics;
  import Rumoca.Rendering.EarthPlanet;
  import Rumoca.Rendering.OceanCloud;
  import Rumoca.Rendering.OceanDome;
  import Rumoca.Rendering.ViewSample;
  ViewSample.PrimaryRay ray(x=5,y=-1,z=5,eyeX=2,eyeY=-1,eyeZ=9);
  ViewSample.ViewportPixel pixel(x=420.25,y=275.5,left=20,top=50,width=800,height=450,
    frameWidth=1600,frameHeight=900);
  ViewSample.RayCamera camera(x=0,y=-3,z=-4);
  ViewSample.RayContact pane(ox=0,oy=3,oz=4,dx=camera.rayX,dy=camera.rayY,dz=camera.rayZ,
    distanceM=5,travelM=8,nx=0,ny=-2,nz=0,sunX=0,sunY=1,sunZ=0);
  ViewSample.RayAdvance continuation(ox=0,oy=3,oz=4,dx=camera.rayX,dy=camera.rayY,dz=camera.rayZ,
    distanceM=5,travelM=8);
  ViewSample.RayLight layerLight[6](each r=0.2,each g=0.3,each b=0.4,opacity={0.5,0.5,0.5,0.5,0.5,0.999},
    cutoff={-0.1,0,0,-0.1,0,-0.1},each cosine=1,each reflectedR=0.7,each reflectedG=0,each reflectedB=0,
    placed={0,0,1,1,1,1},each emission=0,each sunUp=1,each moon=0,each lampR=0.25,each lampG=0,
    each lampB=0,distanceM={5,12000,12000,5,5,5},each farM=camera.farM,each skyR=1,each skyG=1,each skyB=1,
    each haze=0.5,each fill=0.25,submerged={0,0,0,0,1,0},each opaque=camera.opaque);
  ViewSample.DepthRange lens(depth=0.5,nearM=1,farM=9,forwardCosine=ray.forwardCosine);
  ViewSample.ProjectedDepth finite(depth=0.5,clipZZ=0.125,clipZW=-1,clipWZ=1.125,clipWW=0,
    viewRayZ=ray.rayZ,submerged=0);
  ViewSample.ProjectedDepth orthographic(depth=0.5,clipZZ=0.125,clipZW=0,clipWZ=1.125,clipWW=1,
    viewRayZ=-1,submerged=0);
  ViewSample.ProjectedDepth infiniteFar(depth=0.125,clipZZ=0,clipZW=-1,clipWZ=0.1,clipWW=0,
    viewRayZ=ray.rayZ,submerged=1);
  ViewSample.ProjectedDepth sky(depth=0,clipZZ=0,clipZW=-1,clipWZ=0.1,clipWW=0,
    viewRayZ=ray.rayZ,submerged=1);
  EarthPlanet.ShellOffsets shells(radius=1000000,base=1000,top=2000);
  EarthPlanet.Column nadir(u=0.5,v=0.5,verticalSign=1,
    eyeX=2,eyeY=0,eyeZ=0,forwardX=-1,forwardY=0,forwardZ=0,
    rightX=0,rightY=1,rightZ=0,upX=0,upY=0,upZ=1,sunX=1,sunY=0,sunZ=0,
    polarRatio=1,eyeOffset=3,airOffset=shells.atmosphereOffset,
    baseOffset=shells.cloudBaseOffset,topOffset=shells.cloudTopOffset,
    cloudEnabled=1,pixelAngle=0,radius=1000000);
  EarthPlanet.Band layers[3](index={0,1,2},each startDistance=nadir.startDistance,
    each finishDistance=nadir.finishDistance,each cloudStart=nadir.cloudStart,
    each cloudEnd=nadir.cloudEnd,each bands=nadir.bands,each clearCells=nadir.clearCells,
    each cloudCells=nadir.cloudCells,each concentrate=nadir.concentrate);
  EarthPlanet.Probe cloudPoint(eyeX=2,eyeY=0,eyeZ=0,rayX=nadir.rayX,rayY=nadir.rayY,
    rayZ=nadir.rayZ,eyeAlong=nadir.eyeAlong,lower=layers[2].lower,upper=layers[2].upper,
    index=0,cells=layers[2].cells,focus=layers[2].focus,polarRatio=1,radius=1000000,
    base=1000,top=2000,sunX=1,sunY=0,sunZ=0);
  EarthPlanet.ColumnStep ground(heightM=0,lengthM=0,radius=1000000,incidence=1,
    scatter=-1,fraction=0,moisture=0,storm=0,coverage=0,scale=1,detail=0,depthM=1000,
    r=0.1,g=0.2,b=0.3,tr=0.9,tg=0.8,tb=0.7);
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
  EarthAtmosphere.CloudSite deck(x=0,y=0,z=3.9,baseM=1000,topM=2000,
    lowCover=0,midCover=0.72,driftX=0,driftY=0,footprint=0.4);
  EarthAtmosphere.CloudCore coarse(height=0.5,cover=0.45,storm=0,shadow=1,
    broad=0.48,medium=0.30,small=0.22,detail=0.243,primary=0.6,eddy=0.6,edge=0.6);
  EarthAtmosphere.KeyLight moon(sunX=0,sunY=0,sunZ=-1,moonX=0.3,moonY=0,moonZ=0.4,illumination=0.4);
  EarthAtmosphere.LightProbe light(index=1,quality=2,skylight=1,x=1,y=2,z=3,
    keyX=moon.x,keyY=moon.y,keyZ=moon.z);
  EarthAtmosphere.ShadowProbe atlas(x=3,y=2,z=0.5,sunX=0.6,sunY=0,sunZ=0.8,
    quality=2,baseM=1000,atlas=1);
  EarthAtmosphere.ShadowProbe direct(x=3,y=2,z=1,sunX=0.6,sunY=0,sunZ=0.8,
    quality=2,baseM=1000,atlas=0);
  EarthAtmosphere.DeckSpan emptyDeck(baseM=1000,topM=2000,lowCover=0,midCover=0.7,middle=0,count=atlas.count);
  EarthAtmosphere.DeckTap sampleDeck(base=1,top=2,x=1,y=2,z=0,dx=0.6,dy=0,dz=0.8,samples=4,index=0);
  EarthAtmosphere.FallPlan fall[5](rain={0,18,0,18,18},snow={0,0,2.2,0,0},each hail=0,
    altitudeM={3,3,3,2500,3},each topM=2300,rangeM={90,90,90,90,0.8},each solarSine=0.6,each quality=1);
  EarthAtmosphere.FallTap drops[4](each layer=0,eyeE={-1.79125,-1.79125,-1.05125,-1.79125},
    eyeN={0.05875,0.05875,0.05875,-0.00625},each eyeU=0.08,each dx=1,each dy=0,each dz=0,
    rangeM={10,1.7,10,10},each angularWidth=0.001,each windE=1,each windN=0,travelE={0,0,1,0},
    each travelN=0,each seconds=0,each density=1,frozen={0,0,0,1});
  EarthAtmosphere.SnowCrystal flakes[3](each x=0,each y=0.72,z={0,0.14,0.14},
    each dx=1,each dy=0,each dz=0,each seconds=0,each grain=0,each blur=0.03,crystal={1,1,0});
  EarthAtmosphere.FallLight litSnow[3](each dx=0,each dy=0,each dz=1,
    each sunX=0,each sunY=0,sunZ={1,1,-1},cover={0,1,1},daylight={1,1,0.095},
    each frozen=1,each grain=0.6,each opacity=0.5,each coverage=0.4);
  EarthAtmosphere.Shelter shelter[5](east={9,10.1,9,9,30},each north=21,up={191,191,193.1,189,191},
    each originE=10,each originN=20,each base=190,each u=0,each v=1,each width=8,
    each depth=4,each height=3);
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
  OceanDome.AtlasRay horizon(u=0.5,v=0,sunE=1,sunN=0,sunU=0,moonE=0,moonN=0,moonU=0,
    travelE=0,travelN=0,storm=0,detail=3);
  OceanDome.AtlasRay low(u=0.5,v=0.5,sunE=1,sunN=0,sunU=0,moonE=0,moonN=0,moonU=0,
    travelE=0,travelN=0,storm=0,detail=1);
  OceanDome.AtlasRay high(u=0.5,v=0.5,sunE=1,sunN=0,sunU=0,moonE=0,moonN=0,moonU=0,
    travelE=0,travelN=0,storm=0,detail=3);
  OceanCloud.CloudEdge boundary(coarse=0.68,medium=0.68,fine=0.68,height=0.5,bands=high.bands);
  OceanCloud.CloudEdge empty(coarse=0,medium=0,fine=0,height=0.5,bands=high.bands);
  OceanCloud.FairProbe nearest(x=0,y=0,z=1,height=0.5,sunE=0,sunN=0,sunU=1,index=0);
  OceanCloud.FairProbe farthest(x=0,y=0,z=1,height=0.5,sunE=0,sunN=0,sunU=1,index=2);
  OceanDome.AtlasRay overcast(u=0.5,v=0,sunE=1,sunN=0,sunU=0,moonE=0,moonN=0,moonU=0,
    travelE=0,travelN=0,storm=1,detail=2);
  OceanDome.StormTransfer first(r=0,g=0,b=0,through=1,east=overcast.east,north=overcast.north,
    up=overcast.up,dusk=overcast.dusk,steps=overcast.steps,index=0,travelE=0,travelN=0,
    sunE=1,sunN=0,sunU=0);
equation
  assert(deck.inside>0 and abs(deck.height-0.5)+abs(deck.cover-0.72)+abs(deck.small)<1e-8,
    "The middle deck uses its own coverage and omits unresolved octaves");
  assert(coarse.erode<0.5 and abs(coarse.mass-0.6)<1e-8,
    "Coarse shadow taps retain the weighted mass without requesting erosion");
  assert(abs(moon.x-0.6)+abs(moon.z-0.8)<1e-8 and light.coarse>0 and
    abs(light.east-1)+abs(light.north-2)+abs(light.up-3.58)+abs(light.width-0.64)<1e-8,
    "Lunar brightness must not shorten the key vector or tilt the skylight sample");
  assert(atlas.enabled>0 and direct.enabled<0.5 and atlas.shade<0.5 and direct.shade>0 and
    abs(atlas.east-2.625)+abs(atlas.count-12)+abs(direct.count-8)+abs(direct.ambientCount-3)<1e-8,
    "The atlas projects receivers below the deck and the direct shadow path uses a smaller budget");
  assert(emptyDeck.samples<0.5 and abs(sampleDeck.up-1.125)+abs(sampleDeck.east-1.84375)+
    abs(sampleDeck.width-0.3125)<1e-8,"Skip empty decks and integrate at the occupied deck midpoints");
  assert(abs(nadir.groundDistance-1)<1e-9 and abs(nadir.bands-3)<1e-9 and
    abs(layers[1].lower-0.915)<1e-9 and abs(layers[1].upper-layers[2].lower)<1e-9 and
    abs(layers[2].upper-layers[3].lower)<1e-9 and abs(layers[3].upper-1)<1e-9,
    "The clear air and cloud intervals cover the line of sight to the surface without overlap");
  assert(layers[2].cloud>0.5 and abs(cloudPoint.heightM-1937.5)<1e-6 and abs(cloudPoint.lengthM-125)<1e-6,
    "The first of eight cloud samples lies half a cell below the top of the layer");
  assert(abs(ground.green-0.2)<1e-10 and abs(ground.throughBlue-0.7)<1e-10 and
    abs(ground.groundLight-1.056)<1e-10,
    "A zero-length ground probe returns direct sunlight without changing the accumulated light");
  assert(abs(ray.rayX-0.6)<1e-10 and abs(ray.forwardCosine-0.8)<1e-10
    and abs(pixel.px-800.5)<1e-10 and abs(pixel.py-451)<1e-10,
    "World positions and offset subviewports preserve the primary ray and upper-left pixel centres");
  assert(abs(pixel.localX-400.25)+abs(pixel.localY-225.5)<1e-10
    and abs(pixel.u-400.25/800)+abs(pixel.v-225.5/450)<1e-10
    and abs(pixel.clipX-0.5/800)+abs(pixel.clipY+1/450)<1e-10,
    "Reflection directions, cloud samples and scene rays share the viewport origin");
  assert(abs(pane.cosine-0.6)+abs(pane.reflectY-0.6)+abs(pane.reflectZ+0.8)<1e-10
    and abs(pane.shadowY-0.001)<1e-10 and pane.shadowLimit>0,
    "The visible side of a reversed pane launches reflected light and a biased shadow ray");
  assert(abs(pane.rangeM-13)+abs(continuation.nextM-13.0005)+abs(continuation.nextZ+0.0004)<1e-10,
    "Continuing through a pane preserves total camera distance including the near offset");
  assert(abs(layerLight[1].red-0.22)+abs(layerLight[1].alpha-0.52)<1e-10
    and abs(layerLight[2].red-0.6)+abs(layerLight[3].red-0.25)<1e-10,
    "Glass includes sky reflection while distant local and Earth views apply their respective lighting");
  assert(abs(layerLight[4].red-0.1825)+abs(layerLight[5].red-0.17)+abs(layerLight[6].red-0.275)<1e-10,
    "Transparent layers and submerged eyes receive local haze while opaque glass uses the Earth pass");
  assert(abs(lens.rangeM-2.25)<1e-10 and abs(finite.rangeM-lens.rangeM)<1e-10 and finite.occluded<0.5,
    "A finite reversed projection and the same near and far planes recover the same oblique distance");
  assert(abs(orthographic.rangeM-5)<1e-10 and orthographic.water<0.5,
    "Half depth in an orthographic view lies halfway between its near and far planes");
  assert(abs(infiniteFar.rangeM-1)<1e-10 and infiniteFar.occluded>0.5
    and sky.rangeM<0 and sky.water>0.5 and sky.occluded<0.5,
    "A submerged camera with infinite far plane retains opaque geometry and fills clear depth with water");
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
  assert(fall[1].taps<0.5 and fall[2].density>0.99 and fall[3].frozen>0.99
    and fall[4].taps<0.5 and fall[5].taps<0.5,
    "Precipitation responds to liquid-equivalent rates, sight distance and the cloud ceiling");
  assert(drops[1].alpha>0.2 and drops[2].alpha<1e-6 and abs(drops[1].alpha-drops[3].alpha)<1e-6
    and drops[4].alpha<1e-6,
    "Rain traces a longer streak than snow, moves with the wind and stops at opaque geometry");
  assert(flakes[1].coverage>0.95 and flakes[2].coverage<0.15 and flakes[3].coverage>0.99,
    "Only resolved snow cuts transparent gaps between dendrites");
  assert(litSnow[1].red>litSnow[2].red and litSnow[2].red>litSnow[3].red
    and abs(litSnow[1].alpha-0.2)<1e-8 and abs(litSnow[1].alpha-litSnow[3].alpha)<1e-8,
    "Cloud cover and daylight dim scattered light without changing coverage");
  assert(shelter[1].inside>0.5 and shelter[2].inside<0.5 and shelter[2].nearby>0.5
    and shelter[3].inside<0.5 and shelter[4].inside<0.5 and shelter[5].nearby<0.5,
    "A rotated room excludes indoor samples only, preserving precipitation outside and above");
  assert(abs(drops[1].sampleE-0.05875)<1e-8 and abs(drops[1].sampleN-0.05875)<1e-8
    and abs(drops[1].sampleU-0.05875)<1e-8,
    "A drop is tested at its advected cell center in the survey frame");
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
  assert(clearDay.cumulus>0 and abs(clearDay.steps-14)<1e-10 and abs(clearDay.through-1)<1e-10
    and abs(clearDay.bands-2)<1e-10 and clearDay.ice>0 and abs(clearDay.offset-0.5)<1e-10,
    "Fair cumulus replaces thin cloud opacity and samples the midpoint of each interval");
  assert(horizon.steps<0.5 and horizon.ice<0.5 and abs(horizon.through-1)<1e-10,
    "Fair weather below the horizon leaves the clear background unobstructed");
  assert(abs(low.steps-6)<1e-10 and abs(low.bands-1)<1e-10 and low.ice<0.5
    and abs(high.steps-32)<1e-10 and abs(high.bands-3)<1e-10 and high.ice>0,
    "Atlas resolution controls the number of light and texture samples");
  assert(abs(boundary.refine-high.bands)<1e-10 and empty.refine<0.5 and abs(empty.neutral-0.5)<1e-10
    and abs(nearest.h-0.631)<1e-10 and abs(farthest.pz-1.264)<1e-10,
    "Extra texture samples concentrate at cloud edges and sunlight probes advance toward the sun");
  assert(overcast.up<0 and overcast.cumulus<0.5 and abs(overcast.steps-12)<1e-10 and
    first.red>=0 and first.green>=0 and first.blue>=0 and first.transmission>=0 and first.transmission<=1,
    "A storm ray below the horizon samples the curved layer without negative light or optical gain");
end EarthPlanetTests;
