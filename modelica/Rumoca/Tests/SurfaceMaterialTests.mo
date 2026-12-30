// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model SurfaceMaterialTests "Lighting across water, fabric, decals and clouded air"
  import Rumoca.Rendering.RasterMaterial;
  import Rumoca.Rendering.SurfaceDetail;
  RasterMaterial.LocalSurface sampleColor[5](
    each x=3,each y=-2,each z=0,each eyeX=0,each eyeY=2,each eyeZ=0,
    each tide=0,water={0,1,0,0,0},each nx=0,each ny=1,each nz=0,
    each sunX=0,each sunY=1,each sunZ=0,each visibility=0.5,
    each r=0.4,each g=0.3,each b=0.2,each opacity=1,each metal=0.8,each rough=0.3,
    each emission=0,each waveTime=0,each separateLighting=0,each airOverlay=0,opticalRange={0,0,0,0,5},
    fabricOpacity={0,0,1,0,0},each fabricHeight=0.5,each printRed=0.1,
    each printGreen=0.9,each printBlue=0.2,printCoverage={0,0,0,1,0});
  RasterMaterial.LocalSurface air[6](
    each x=3,each y=-2,each z=0,each eyeX=0,each eyeY=2,each eyeZ=0,
    each tide=0,water={0,1,1,0,0,0},each nx=0,each ny=1,each nz=0,
    each sunX=0,sunY={1,1,1,-1,-1,-1},each sunZ=0,each visibility=1,
    each r=0.4,each g=0.3,each b=0.2,each opacity=1,each metal=0,each rough=0.5,
    emission={0,0,0,0,0,1},each waveTime=0,separateLighting={0,0,0,0,1,0},
    airOverlay={0,1,0,0,0,0},each opticalRange=10,each fabricOpacity=0,each fabricHeight=1,
    each printRed=0,each printGreen=0,each printBlue=0,each printCoverage=0);
  SurfaceDetail.ReflectionRay ray[2](each viewX=0.6,each viewY=-0.8,each viewZ=0,
    each nx=0,each ny=1,each nz=0,front={1,0},each sunX=0,each sunY=1,each sunZ=0,
    each upX=0,each upY=1,each upZ=0);
  SurfaceDetail.AirframeFootprint shadow[3](clipX={0,-1,0},clipY={0,0,1});
  SurfaceDetail.TextureNoise seam[4](
    x={-4616.000001,-4616,-4615.999999,-4616+6144},each y=558.625);
  SurfaceDetail.SeasonCover hillside[5](each x=0,y={2750,3600,2750,2750,2750},each z=0,
    exposure={2,2,2,4,4},evergreen={0,0,0,0,1},each r=.1,each g=.4,each b=.1,
    pack={0,0,.75,0,0},each spring=0,each autumn=1,each winter=0,each snowline=3200);
equation
  assert(abs(seam[1].amplitude-seam[2].amplitude)<1e-9 and
    abs(seam[3].amplitude-seam[2].amplitude)<1e-9 and
    seam[2].amplitude==seam[4].amplitude and seam[2].amplitude>=0 and seam[2].amplitude<1,
    "A weather patch stays continuous at negative grid edges and repeats at the lattice period");
  assert(hillside[1].cover<1e-9 and hillside[2].cover>.85 and abs(hillside[3].cover-.75)<1e-9,
    "The autumn snow line separates alpine peaks from the valley and preserves fresh snow");
  assert(hillside[4].red>hillside[5].red and abs(hillside[5].green-.4)<1e-9,
    "Autumn leaves turn gold while conifers keep their green");
  assert(sampleColor[1].reflective>0.5 and sampleColor[2].reflective<0.5 and
    abs(sampleColor[2].path-2.5)<1e-9,"A metal finish sees the sky only on a dry ray");
  assert(abs(2*sampleColor[3].red-sampleColor[1].red)<1e-9 and
    abs(sampleColor[4].green-0.882)<1e-9,"Woven detail and full coverage ink use linear light");
  assert(sampleColor[1].haze<1e-9 and sampleColor[5].haze>0.999,
    "An explicit optical range applies atmospheric haze even over land");
  assert(air[2].haze<1e-9 and air[1].haze>air[3].haze and air[3].haze>0.1
    and abs(air[2].red-air[3].red)<1e-9,
    "A downstream atmosphere pass suppresses local haze without changing underwater lighting");
  assert(air[4].baseR<0.02 and abs(air[5].baseR-0.4)<1e-9 and
    abs(air[4].fill-air[5].fill)<1e-9 and air[4].fill<0.05,
    "A separate lighting pass leaves the ground unscaled but the mist keeps its night color");
  assert(abs(air[6].baseR-0.4)+abs(air[6].fill-air[4].fill)<1e-9,
    "A self-lit sign remains bright at night without brightening the intervening air");
  assert(abs(ray[1].rx-0.6)+abs(ray[1].elevation-0.8)+abs(ray[1].solarCosine-0.8)+
    abs(ray[1].lunarCosine+0.8)+abs(ray[1].viewCos-0.8)+abs(ray[2].viewCos+0.8)<1e-9,
    "The two sides of a pane share a reflected ray and opposite view cosines");
  assert(shadow[1].visible>0.5 and shadow[2].visible+shadow[3].visible<0.5 and
    abs(shadow[1].right+shadow[1].left-1)+abs(shadow[1].above+shadow[1].below-1)<1e-9,
    "Shadow taps straddle the sampling site and exclude both clip boundaries");
end SurfaceMaterialTests;
