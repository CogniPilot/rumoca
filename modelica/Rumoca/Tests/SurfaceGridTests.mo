within Rumoca.Tests;
model SurfaceGridTests "Water tile seams, swell and optical depth"
  import Rumoca.Rendering.SurfaceGrid;
  import Rumoca.Rendering.OceanFacets;
  import Rumoca.Rendering.SeaGlint;
  import Rumoca.Rendering.OceanMesh;
  import Rumoca.Rendering.SeaSample;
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
  SeaSample.GridElevations hull(tile=.125,full=.25,incident=.9,wakeAvailable=1,hullOnly=1,weight=inside.weight);
  SeaSample.GridElevations split(tile=.125,full=.5,incident=.25,wakeAvailable=1,hullOnly=0,weight=edgeWake.weight);
  SeaSample.GridElevations seaOnly(tile=.125,full=.5,incident=0,wakeAvailable=0,hullOnly=0,weight=outsideWake.weight);
  SeaSample.HarborWave sheltered[2](each east=46,each north=17,each tide=.25,
    spectralHeight={hull.ambient,hull.total},each amplitude=.5,each phase=acos(0.0),
    each centerE=46,each centerN=17,each kE=.1,each kN=.2,bow={0,.0625});
  SeaSample.VesselPatch forward[2](east={47,50},each north=19,each originEast=46,each originNorth=17,
    each heading=acos(0.0),each span=8,each patchEnabled=1);
  OceanMesh.LocalAxes body(east=-1,north=7,originEast=1,originNorth=4,heading=acos(0.0));
  OceanMesh.SwellPhase swell(east=-1,north=7,originEast=1,originNorth=4,phase=.2,kx=.1,ky=.5);
  OceanMesh.SwimmerSample patchBytes(r=255/255,g=.75,b=1/255,a=128/255,halfFloat=0,gain=.5);
  OceanMesh.SwimmerSample patchFloat(r=.5,g=.75,b=-1,a=0,halfFloat=1,gain=.5);
  OceanMesh.SurfaceGradient gradient(east=.25,west=-.25,north=0,south=.125,spacing=.5,
    amplitude=0,phase=0,kx=0,ky=0,bowEast=0,bowWest=.0625,bowNorth=.125,bowSouth=0,bowSpacing=.25);
  import Rumoca.Rendering.OceanFinish;
  OceanFinish.FoamSwirl foamDrift[2](each x=1,each y=2,each swirlX=.5,each swirlY=-.5,
    each slopeE=.25,each slopeN=-.25,detail={0,1});
  OceanFinish.Wind breeze(wind=7,referenceWind=5,active=1,air0=.25,air1=.5,wave0=.5,wave1=.25,
    blend=.75,windRange=16,exposure=.5,range_m=20);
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
  OceanFinish.CaptureDepth bounds[2](depth={0,1},each nearPlane=.5,each farPlane=128);
  OceanFinish.CaptureRay ray[2](each originX=0,each originY=0,each originW=2,
    each stepX=-1,each stepY=.5,each stepW=0,travel={1,3});
  OceanFinish.CaptureClip clip(u=ray[1].u,v=ray[1].v,depth=.75);
  OceanFinish.MirrorPoint reflected[3](depth={.75,1,.75},each x=2,each y=1,each z=4,w={2,2,0},
    each surfaceE=1,each surfaceN=.5,each surfaceU=0,each rayE=0,each rayN=0,each rayU=1);
  OceanFinish.MirrorCoverage mask[3](up=reflected.up,each level=3,travel=reflected.travel,valid=reflected.valid);
  OceanFinish.MirrorTap silhouette(r=.25,g=0,b=0,alpha=.5,weight=mask[2].weight);
  OceanFinish.CaptureAxis kernel[2](each coordinate=.4375,each sizePx=4,strength={0,1},wide={0,1});
  OceanFinish.CaptureLine line(aR=silhouette.red,aG=0,aB=0,aCoverage=silhouette.coverage,
    bR=0,bG=.5,bB=0,bCoverage=1,cR=0,cG=0,cB=0,cCoverage=0,
    weight0=kernel[1].weight0,weight1=kernel[1].weight1,weight2=kernel[1].weight2);
  OceanFinish.RefractionBend bend[2](slopeE={0,.75},each slopeN=0,each resolvedE=0,each resolvedN=0,
    each path=.5,each platformLimit=1,each eyeE=0,each eyeN=0,each eyeU=1,each ior=4/3);
  OceanFinish.CaptureBlend refill(waterR=.1,waterG=.2,waterB=.3,mirrorR=.4,mirrorG=.3,mirrorB=.2,
    fresnel=.25,visibility=.5,bentR=0,bentG=.2,bentB=0,bentA=.25,
    straightR=.4,straightG=0,straightB=0,straightA=.5);
  OceanFinish.AirRay sky(depth=1,hit=9000,surface=1,direction=.5);
  OceanFinish.BottomPaths sand(level=.3,bed=.5,sunUp=1,eyeUp=1,ior=1.33,extinction=.2,thickness=.5);
  import Rumoca.Rendering.Whitecap;
  Whitecap.PacketAt packet(east=13,north=7,centerX=1,centerY=2,packetX=1,packetY=0,detailX=0,detailY=0);
  Whitecap.ModePhase mode(along=-3,across=2,kx=.5,ky=3,offset=1.25);
  Whitecap.CrestWindow taps(east=10,north=20,dx=.6,dy=.8);
  Whitecap.CrestCurvature ridge(center=3,before=1,after=1);
  Whitecap.HistoryUV trace(east=11,north=-1,previousX=10,previousY=-2,width=4,curvature=0,
    elapsed=1,dx=1,dy=0,currentX=0,currentY=.5,wind=10,windFraction=.025,crestSpeed=2,xx=.125,xy=.125);
  Whitecap.HistoryWindow history[4](active={1,0,1,1},backU={trace.backU,.5,0,.5},each backV=trace.backV,
    each crestU=trace.crestU,crestV={trace.crestV,.5,.5,1});
  Whitecap.ContactWindow wake[3](east={7,8,0},each north=0,each boatX=0,each boatY=0,bowAvailable={1,1,0});
  Whitecap.ContactFilm sheet[3](east={-.5,.5,2},each north=-.3,each heading=acos(0.),
    each portX=0,each portY=0,each portBeam=.5,each portLoad=.8,
    each starboardX=0,each starboardY=0,each starboardBeam=.5,each starboardLoad=.6,each bowFoam=.4);
  Whitecap.EntryDeposit splash[2](each east=3,north={2,4},each x=3,each y=2,each load=.8,each previous=.3);
  Whitecap.FilmPixel film(fresh=.5,residual=.1,source=0,entrained=.5,deposit=0,elapsed=0,
    pixelX=0,pixelY=0,clock=0,gx=.5,gy=.25,dx=0,dy=1,wind=3,exposure=1,spanX=.1,spanY=3,distant=0);
  import Rumoca.Rendering.SeaFilm;
  SeaFilm.SternWindow stern[3](each east=3,north={5,5.1,5},each driftE=3,each driftN=4,
    each originE=0,each originN=0,scaleE={.25,.25,0},each scaleN=1);
  SeaFilm.SternEddy eddy(east=stern[1].x,north=stern[1].y,u=stern[1].u,v=stern[1].v,scaleE=.25,scaleN=1,seconds=0);
  SeaFilm.SternGrain bubbles[2](each x=eddy.x,each y=eddy.y,coverage={.009,.01});
  SeaFilm.CrestSample lip(east=8,north=6,travelE=10,travelN=2,bearing=acos(0.),slopeE=-.2,slopeN=.1,footprint=.08);
  SeaFilm.CrestCurl curl(along=lip.along,across=lip.across,grainX=.25,grainY=.75);
  SeaFilm.CrestLace lace(along=lip.along,across=lip.across,curlX=.125,curlY=-.25,
    grainX=.25,grainY=.75,slopeE=-.2,slopeN=.1);
  SeaFilm.ResidueGrain streak(east=1,north=-2,grainX=.25,grainY=.75,slopeE=-.2,slopeN=.1,bearing=acos(0.),seconds=2);
  SeaFilm.BowDrift drift(east=12,north=9,driftE=10,driftN=12,seconds=2);
  SeaFilm.BowShear shear(along=2,across=-1,sampleX=.75,sampleY=0);
  SeaFilm.TrailGrain trail(east=1,north=3,seconds=10,windE=0,windN=1);
  SeaFilm.PierWash deck(span=-.1,surfaceZ=.96,deckZ=.80,planarCapture=1,foam=.25);
  SeaFilm.PierOpacity fender(opacity=.9,deck=deck.deck,clear=deck.clear,transmission=.5,fresnel=.2);
  SeaFilm.Fold fold(u=.65,age=.45,turn=.5,windSea=1,r=.2,g=.3,b=.4,foam=.8,aerated=.4);
  SeaFilm.FoamLight haze(r=fold.red,g=fold.green,b=fold.blue,day=1,storm=.4,sunHeight=.5,
    cosine=.8,shade=.1,foam=fold.coverage,roughSea=.6,stern=.2,distance_m=540,skyR=.3,skyG=.6,skyB=.8);
equation
  assert(abs(sheltered[1].height-.45)<1e-10 and abs(sheltered[2].height-sheltered[1].height-.1425)<1e-10,
    "Harbor shelter affects the swell and long waves but leaves the local bow displacement unchanged");
  assert(abs(split.ambient-.375)+abs(split.total-.5)+abs(seaOnly.ambient-.625)+abs(seaOnly.total-.625)<1e-10,
    "A split spectrum tapers only the hull contribution, while wind waves repeat across the seam");
  assert(abs(forward[1].column-8)+abs(forward[1].row-28)<1e-10 and forward[1].inside>0 and forward[2].inside<.5,
    "Bow sampling follows the hull heading, wraps negative indices and excludes the far field");
  assert(abs(patchBytes.height-.25)+abs(patchBytes.foam-.375)+abs(patchBytes.dx+.5)+abs(patchBytes.dy)<1e-10
    and abs(patchFloat.height-patchBytes.height)+abs(patchFloat.dx-patchBytes.dx)<1e-10,
    "Packed and half-float wake fields return the same attenuated displacement and slopes");
  assert(abs(gradient.dx-.375)+abs(gradient.dy-.125)<1e-10,
    "Bow and long-wave slopes use their own sample spacings");
  assert(abs(foamDrift[1].u-.4)+abs(foamDrift[1].v-.25)+abs(foamDrift[2].east-1.375)+abs(foamDrift[2].north-1.625)<1e-10
    and abs(breeze.breakingWind-7)+abs(breeze.ripple-2.5)<1e-10,
    "Only detailed foam distorts the advected film, and wind exposure attenuates the ripple sample");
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
  assert(abs(bounds[1].distance_m-.5)+abs(bounds[2].distance_m-128)<1e-9
    and abs(clip.x+.5)+abs(clip.y-.25)+abs(clip.z-.5)<1e-9 and ray[1].inside>0
    and ray[2].inside<.5 and ray[2].u<0 and abs(ray[2].sampleU-.001)<1e-9,
    "Clamp only the capture read coordinates so a projected ray outside the image remains detectable");
  assert(abs(reflected[1].travel-2)+mask[1].weight+abs(mask[2].weight-1)+abs(mask[3].weight-1)<1e-9,
    "Reject submerged hits but preserve a partial silhouette when depth is missing or singular");
  assert(abs(kernel[1].tap0-.375)+abs(kernel[1].tap1-.625)+abs(kernel[2].tap0-.125)
    +abs(kernel[2].weight0-.03125)+abs(kernel[2].weight1-.6875)+abs(kernel[2].weight2-.28125)<1e-9
    and abs(line.red-.1875)+abs(line.green-.125)+abs(line.coverage-.625)<1e-9,
    "Filter depth-tested radiance and coverage together over the linear or quadratic texel footprint");
  assert(abs(bend[1].east)+abs(bend[1].up)+abs(bend[2].east-.36*(sqrt(.7975)-.6))
    +abs(bend[2].up-.6*(.8*(.6-sqrt(.7975))+.25))<1e-9,
    "The capture bend is the change from normal incidence to a sloped interface under Snell's law");
  assert(abs(refill.red-.25)+abs(refill.green-.3)+abs(refill.blue-.275)<1e-9,
    "Only replace missing coverage with the straight ray before blending reflected radiance");
  assert(sky.visible<1e-9 and abs(sky.probe-1)<1e-9,
    "An empty depth sample must not project a distant dry surface");
  assert(abs(sand.viewPath-5)+abs(sand.sunPath-5)+abs(sand.bubbleDepth-.1)<1e-9,
    "At normal incidence both paths follow depth and bubbles only occupy the surface layer");
  assert(abs(packet.bendX-.46)+abs(packet.spread-.5)+abs(mode.phase-5.75)<1e-9,
    "The moving patch controls phase scatter independently of the unwrapped wind mode");
  assert(abs(taps.beforeX-8.8)+abs(taps.beforeY-18.4)+abs(taps.afterX-11.2)+abs(taps.afterY-21.6)
    +abs(ridge.curvature-1)<1e-9,"A two-metre downwind stencil gives positive curvature at a crest");
  assert(abs(trace.backU-.625)+abs(trace.backV-.5625)+abs(trace.crestU-.25)+abs(trace.crestV-.625)<1e-9,
    "The lip travels at phase speed while residual film follows current, wind and strain");
  assert(history[1].lip>.5 and history[2].film<.5 and history[3].film<.5 and history[3].lip<.5
    and history[4].film>.5 and history[4].lip<.5,"Reject stale or off-patch history at either edge");
  assert(wake[1].bow>.5 and wake[2].contact<.5 and wake[2].bow<.5 and wake[3].contact>.5 and wake[3].bow<.5,
    "The measured bow field requires a live sample within eight metres");
  assert(abs(sheet[1].entrained-.8)+abs(sheet[2].entrained-.6)+abs(sheet[3].entrained-.4)
    +abs(splash[1].added-.8)+abs(splash[2].added-.3)<1e-9,
    "Both sides face outward after a turn and overlapping foam preserves the strongest contribution");
  assert(abs(255*film.crest-127)+abs(255*film.film-112)+abs(film.east-128/255+.07)
    +abs(film.north-128/255-.14)<1e-9,"Quantize coverage and rotate the filtered slope into world axes");
  assert(stern[1].inside>.5 and stern[2].inside<.5 and stern[3].inside<.5 and
    abs(eddy.fieldU-.04*sin(2.6))+abs(eddy.fieldV-1)+abs(bubbles[2].u-1.46*eddy.x)<1e-9
    and bubbles[1].visible<.5 and bubbles[2].visible>.5,"Apply the stern eddy after testing the closed field boundary");
  assert(abs(lip.grainU-.96)+abs(lip.grainV-.3)+abs(lip.v-.55)+abs(curl.u-3.36)+abs(curl.v-1.36)
    +abs(lace.u-5.212)+abs(lace.v-.859)<1e-9,"The crest grain follows a translated lip and rotates with the wind");
  assert(abs(streak.threadU+.1164)+abs(streak.threadV+.65469)+abs(streak.bubbleU+1.7813)
    +abs(streak.bubbleV-.45517)<1e-9,"Residual streaks and bubbles cross at different angles and drift speeds");
  assert(abs(drift.u-.99)+abs(drift.v+1.446)+abs(shear.x-2.02125)+abs(shear.y+1.06)
    +abs(trail.fleckU-1.01)+abs(trail.fleckV-.64)<1e-9,"Bow shear follows the current and animal trails drift downwind");
  assert(deck.seeFender>.5 and abs(fender.alpha-.4032)<1e-9,"Clear water over the deck reveals the submerged fender");
  assert(abs(fold.red-.116)+abs(fold.coverage-.62)+abs(haze.red-.3)+abs(haze.green-.6)+abs(haze.blue-.8)<1e-9,
    "The shaded wave face and its foam resolve into sky color at the distant horizon");
end SurfaceGridTests;
