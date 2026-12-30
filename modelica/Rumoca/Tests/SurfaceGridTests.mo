within Rumoca.Tests;
model SurfaceGridTests "Water tile seams, swell and optical depth"
  import Rumoca.Rendering.SurfaceGrid;
  import Rumoca.Rendering.OceanMesh;
  OceanMesh.WakeWindow inside(radius=0,period=64),edgeWake(radius=26.88,period=64),outsideWake(radius=32,period=64);
  OceanMesh.LocalAxes body(east=-1,north=7,originEast=1,originNorth=4,heading=acos(0.0));
  OceanMesh.SwellPhase swell(east=-1,north=7,originEast=1,originNorth=4,phase=.2,kx=.1,ky=.5);
  import Rumoca.Rendering.OceanFinish;
  SurfaceGrid.TileVertex coarse(x=-8,y=0,eyeE=-0.1,eyeN=-0.1,spacing=2,extent=0);
  SurfaceGrid.TileVertex fine(x=-8,y=0,eyeE=-0.1,eyeN=-0.1,spacing=1,extent=8);
  SurfaceGrid.TileVertex nearField(x=0,y=0,eyeE=-0.1,eyeN=-0.1,spacing=1,extent=8);
  SurfaceGrid.RefractedEntry entry(east=3,north=0,depth=10,amplitude=0.4,offset=0,waveE=0,waveN=1,
    u=0.5,v=0.5,scale=1,slopeE=128/255,slopeN=128/255);
  SurfaceGrid.BreakerResidue distant(east=0,north=0,depth=5,windSpeed=4,amplitude=1,offset=0,waveE=0,waveN=1);
  SurfaceGrid.BreakerResidue nearShore(east=0,north=0,depth=0.02,windSpeed=4,amplitude=1,offset=0,waveE=0,waveN=1);
  OceanFinish.NearBody housing(portE=.51,portN=0,portU=-.5,radius=.168,axisE=1,axisN=0,axisU=0,
    east=0,north=0,up=0,eyeE=0,eyeN=0,eyeU=1,path=5);
  OceanFinish.NearBody outside(portE=.51,portN=0,portU=-.5,radius=.168,axisE=1,axisN=0,axisU=0,
    east=0,north=1.2,up=0,eyeE=0,eyeN=0,eyeU=1,path=5);
  OceanFinish.MirrorHit edge(probe=1,travel=5,coverage=.15),solid(probe=1,travel=5,coverage=1);
  OceanFinish.TransmissionSample waterline(hit=1,surface=1,rayScale=2,edgeWidth=.01),
    dry(hit=.9,surface=1,rayScale=2,edgeWidth=.01),deep(hit=17,surface=1,rayScale=2,edgeWidth=.01);
  OceanFinish.TransmissionKernel blur(offset=.25,strength=1);
  OceanFinish.AirRay sky(depth=1,hit=9000,surface=1,direction=.5);
  OceanFinish.BottomPaths sand(level=.3,bed=.5,sunUp=1,eyeUp=1,ior=1.33,extinction=.2,thickness=.5);
equation
  assert(abs(inside.weight-1)<1e-10 and abs(edgeWake.weight-.5)<1e-10 and outsideWake.weight<1e-10,
    "The spectral wake must vanish before the first repeated hull image");
  assert(abs(body.along-3)<1e-10 and abs(body.across-2)<1e-10 and abs(swell.angle-1.5)<1e-10,
    "Translating the spectral origin and rotating the hull must preserve local coordinates");
  assert(abs(coarse.east-fine.east)<1e-10 and abs(coarse.north-fine.north)<1e-10,
    "The outer edge must collapse onto the coarse tile even west and south of the origin");
  assert(abs(nearField.east+1)<1e-10 and abs(nearField.north+1)<1e-10,
    "Near-field sample positions must retain their fine spacing");
  assert(abs(entry.x-3)<1e-10 and abs(entry.y+0.6)<1e-10,
    "At the mean water crossing a neutral local field must retain the bounded refraction shift");
  assert(distant.residue<1e-10 and nearShore.residue>0,
    "Shore foam must fade outside the band of breaking waves");
  assert(abs(housing.limited-.75)<1e-9 and abs(outside.limited-5)<1e-9,
    "Only sight lines through the pressure housing shorten the seabed path");
  assert(abs(edge.distance_m-1)<1e-9 and abs(solid.distance_m-5)<1e-9,
    "A reflection must converge to its initial probe at the silhouette");
  assert(abs(waterline.behind-.5)<1e-9 and dry.behind<1e-9 and abs(deep.behind-1)<1e-9
    and dry.visible+deep.visible<1e-9,
    "Suppress both dry and opaque samples while preserving their separate wet coverage");
  assert(abs(blur.before+blur.centre+blur.after-1)<1e-9 and abs(blur.after-blur.before-.25)<1e-9,
    "A broadened capture must conserve radiance and its subpixel centre");
  assert(sky.visible<1e-9 and abs(sky.probe-1)<1e-9,
    "An empty depth sample must not project a distant dry surface");
  assert(abs(sand.viewPath-5)+abs(sand.sunPath-5)+abs(sand.bubbleDepth-.1)<1e-9,
    "At normal incidence both paths follow depth and bubbles only occupy the surface layer");
end SurfaceGridTests;
