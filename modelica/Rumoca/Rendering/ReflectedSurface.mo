// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model ReflectedSurface "Reflect a unit incident ray into the sky seen by a glTF surface"
  input Real r,g,b,litR,litG,litB,opacity,metal,rough;
  input Real viewX,viewY,viewZ,nx,ny,nz,front,facing,sunX,sunY,sunZ,upX,upY,upZ;
  output Real red,green,blue,alpha;
protected
  Real incidence,rx,ry,rz,solarCosine,elevation,solarHeight;
  EarthSky sky(rayUp=elevation,sunUp=solarHeight,sunCosine=solarCosine,
    moonCosine=-solarCosine,moonlit=0);
  SurfaceFinish finish(red=r,green=g,blue=b,litRed=litR,litGreen=litG,litBlue=litB,
    skyRed=sky.red,skyGreen=sky.green,skyBlue=sky.blue,metal=metal,rough=rough,
    opacity=opacity,viewCos=noEvent(if front>0 then abs(incidence) else -abs(incidence)),
    lightCos=facing,reflectedUp=elevation,reflectedSun=solarCosine,sunUp=solarHeight);
equation
  incidence=nx*viewX+ny*viewY+nz*viewZ;
  rx=viewX-2*incidence*nx;
  ry=viewY-2*incidence*ny;
  rz=viewZ-2*incidence*nz;
  elevation=rx*upX+ry*upY+rz*upZ;
  solarCosine=rx*sunX+ry*sunY+rz*sunZ;
  solarHeight=sunX*upX+sunY*upY+sunZ*upZ;
  red=finish.outRed;
  green=finish.outGreen;
  blue=finish.outBlue;
  alpha=finish.outAlpha;
end ReflectedSurface;
