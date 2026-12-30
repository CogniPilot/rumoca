within Rumoca.Tests;
model SurfaceGridTests "Water tile seams, swell and optical depth"
  import Rumoca.Rendering.SurfaceGrid;
  import Rumoca.Rendering.OceanFacets;
  import Rumoca.Rendering.SeaGlint;
  import Rumoca.Rendering.OceanMesh;
  import Rumoca.Rendering.RasterMaterial;
  RasterMaterial.LocalSurface local[3](each x=3,y={-2,2,-2},each z=0,
    each eyeX=0,each eyeY=2,each eyeZ=0,each tide=0,water={1,1,0},
    each nx=0,each ny=1,each nz=0,each sunX=0,each sunY=1,each sunZ=0,each visibility=0.5,
    each r=0.4,each g=0.3,each b=0.2,each opacity=1,each metal=0.8,each rough=0.3,
    each emission=0,each waveTime=0,each separateLighting=0,each airOverlay=0,each opticalRange=0,
    each fabricOpacity=0,each fabricHeight=1,each printRed=0,each printGreen=0,
    each printBlue=0,each printCoverage=0);
  RasterMaterial.ViewSegment vertical[2](each x=3,y={-2,0},z={0,-2},
    each eyeX=0,eyeY={2,0},eyeZ={0,2},each eyeDepth=0,each height=-2,
    each tide=0,each water=1,each clipping=0,each upX=0,upY={1,0},upZ={0,1},
    each sunX=0,sunY={1,0},sunZ={0,1},each nx=0,ny={1,0},nz={0,1},each moon=0,
    each opacity=1,each cutoff=0,each emission=0,each receiver=1,each texel=1);
  OceanMesh.WakeWindow inside(radius=0,period=64),edgeWake(radius=26.88,period=64),outsideWake(radius=32,period=64);
  OceanMesh.LocalAxes body(east=-1,north=7,originEast=1,originNorth=4,heading=acos(0.0));
  OceanMesh.SwellPhase swell(east=-1,north=7,originEast=1,originNorth=4,phase=.2,kx=.1,ky=.5);
  import Rumoca.Rendering.OceanFinish;
  SurfaceGrid.TileVertex coarse(x=-8,y=0,eyeE=-0.1,eyeN=-0.1,spacing=2,extent=0);
  SurfaceGrid.TileVertex fine(x=-8,y=0,eyeE=-0.1,eyeN=-0.1,spacing=1,extent=8);
  SurfaceGrid.TileVertex nearField(x=0,y=0,eyeE=-0.1,eyeN=-0.1,spacing=1,extent=8);
  SurfaceGrid.LightSample center(east=23,north=40,patchE=23,patchN=40,width=128,curvature=640);
  SurfaceGrid.RefractedEntry entry(east=23,north=40,originE=20,originN=40,
    depth=10,amplitude=0.4,offset=0,waveE=0,waveN=1,
    u=center.u,v=center.v,scale=1,slopeE=128/255,slopeN=128/255);
  SurfaceGrid.BreakerResidue distant(east=0,north=0,originE=0,originN=0,
    depth=5,windSpeed=4,amplitude=1,offset=0,waveE=0,waveN=1);
  SurfaceGrid.BreakerResidue nearShore(east=23,north=40,originE=20,originN=40,
    depth=0.02,windSpeed=4,amplitude=1,offset=0,waveE=0,waveN=1);
  OceanFacets.FacetNoise origin(x=0,y=0);
  OceanFacets.RippleAdvection frame(x=1,y=0,referenceWind=10,clock_s=4);
  model Detail
    extends OceanFacets.WindFacets(dxY=0,dyX=0,dyY=0,speed=10);
  end Detail;
  Detail facets[2](each along=frame.along,each across=frame.across,
    each warpX=frame.warpX,each warpY=frame.warpY,dxX={.001,.5});
  SeaGlint.HarborFootprint tap(x=.5,y=.5,z=.5,texel=.01);
  SeaGlint.HarborVisibility shade(depth=tap.depth,weight=tap.weight,
    a0=.49975,a1=0,a2=.5,b0=0,b1=.6,b2=0,c0=.9,c1=0,c2=1);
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
  assert(abs(local[1].path-2.5)<1e-10 and local[1].reflective<0.5
    and local[2].reflective>0.5 and local[3].reflective>0.5 and local[3].haze<1e-10,
    "Dry metal reflects in air and remains dry without a water plane, even below datum");
  assert(abs(local[1].viewY+0.8)+abs(local[1].facing-0.5)+abs(local[2].red-0.392)<1e-10,
    "A partially shadowed surface receives linear color and the eye-to-surface direction");
  assert(abs(vertical[1].fill-1)+abs(vertical[2].fill-1)<1e-10
    and abs(vertical[1].path-local[1].path)+abs(vertical[2].path-local[1].path)<1e-10,
    "Noon fill and water path agree in east-up-south and east-north-up coordinates");
  assert(abs(inside.weight-1)<1e-10 and abs(edgeWake.weight-.5)<1e-10 and outsideWake.weight<1e-10,
    "The spectral wake must vanish before the first repeated hull image");
  assert(abs(body.along-3)<1e-10 and abs(body.across-2)<1e-10 and abs(swell.angle-1.5)<1e-10,
    "Translating the spectral origin and rotating the hull must preserve local coordinates");
  assert(abs(coarse.east-fine.east)<1e-10 and abs(coarse.north-fine.north)<1e-10,
    "The outer edge must collapse onto the coarse tile even west and south of the origin");
  assert(abs(nearField.east+1)<1e-10 and abs(nearField.north+1)<1e-10,
    "Near-field sample positions must retain their fine spacing");
  assert(abs(center.u-.5)+abs(center.v-.5)+abs(entry.x-23)+abs(entry.y-39.4)<1e-10,
    "The whitecap atlas and translated swell retain the bounded refraction shift");
  assert(distant.residue<1e-10 and nearShore.residue>0 and abs(nearShore.y-40)<1e-10,
    "Shore foam follows the moving swell and fades beyond shallow water");
  assert(abs(origin.along+.5)+abs(origin.across+.5)+abs(frame.along)<1e-10 and
    abs(facets[1].slopeX)+abs(facets[1].slopeY)>1e-4 and
    abs(facets[2].slopeX)+abs(facets[2].slopeY)<1e-10,
    "The moving triangular lattice loses all four bands below the pixel footprint");
  assert(abs(tap.u0-.4855)+abs(tap.v2-.5145)+abs(shade.visibility-5/9)<1e-10,
    "Sunlight averages the nine comparisons at the biased receiver depth");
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
