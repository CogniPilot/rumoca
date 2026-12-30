// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model ReflectedSurface "Reflect a unit incident ray into the sky seen by a glTF surface"
  input Real r,g,b,litR,litG,litB,opacity,metal,rough;
  input Real viewX,viewY,viewZ,nx,ny,nz,front,facing,sunX,sunY,sunZ,upX,upY,upZ;
  output Real red,green,blue,alpha;
protected
  SurfaceDetail.ReflectionRay ray(viewX=viewX,viewY=viewY,viewZ=viewZ,nx=nx,ny=ny,nz=nz,
    front=front,sunX=sunX,sunY=sunY,sunZ=sunZ,upX=upX,upY=upY,upZ=upZ);
  EarthSky sky(rayUp=ray.elevation,sunUp=ray.solarHeight,sunCosine=ray.solarCosine,
    moonCosine=ray.lunarCosine,moonlit=0);
  SurfaceFinish finish(red=r,green=g,blue=b,litRed=litR,litGreen=litG,litBlue=litB,
    skyRed=sky.red,skyGreen=sky.green,skyBlue=sky.blue,metal=metal,rough=rough,
    opacity=opacity,viewCos=ray.viewCos,lightCos=facing,reflectedUp=ray.elevation,
    reflectedSun=ray.solarCosine,sunUp=ray.solarHeight);
equation
  red=finish.outRed;
  green=finish.outGreen;
  blue=finish.outBlue;
  alpha=finish.outAlpha;
end ReflectedSurface;
