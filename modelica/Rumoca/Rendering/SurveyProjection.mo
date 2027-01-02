// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package SurveyProjection "Project the ground-light survey into screen tiles"
  model SurveyPoint "Clip the lamp center and express its address in pixels"
    input Real clipX,clipY,clipW,width,height;
    output Real u,v,visible;
  protected
    Real inverse;
  equation
    inverse=1/max(0.05,clipW);
    u=(1+clipX*inverse)*0.5*width;
    v=(1-clipY*inverse)*0.5*height;
    visible=noEvent(if clipW<0.05 or min(u,v)<0 or u>=width or v>=height then 0 else 1);
  end SurveyPoint;

  model Channel "Ten-bit square-root coding of one illuminated sRGB lens channel"
    input Real srgb,radiance;
    output Real code;
  protected
    Real linear;
  equation
    linear=noEvent(if srgb<0.04045 then srgb/12.92 else ((srgb+0.055)/1.055)^2.4);
    code=min(1023,sqrt(linear*radiance*512)*16+0.5);
  end Channel;

  model SurveyLight "Apparent footprint, range and quantized radiance in the active circuit"
    input Real x,y,z,eyeX,eyeY,eyeZ,axisX,axisZ,seconds,sunHeight,visibility;
    input Real milliwatts,circuit,density,r,g,b;
    output Real rangeM,radius,red,green,blue,visible;
  protected
    Real dx,dy,dz;
    AirfieldLamp.Lens lamp(rangeX=dx,rangeY=dy,rangeZ=dz,dx=dx,dz=dz,
      axisX=axisX,axisZ=axisZ,power=milliwatts/1000,circuit=circuit,
      seconds=seconds,sunHeight=sunHeight,visibility=visibility);
    Channel cr(srgb=r,radiance=lamp.radiance);
    Channel cg(srgb=g,radiance=lamp.radiance);
    Channel cb(srgb=b,radiance=lamp.radiance);
  equation
    dx=eyeX-x;
    dy=eyeY-y;
    dz=eyeZ-z;
    rangeM=lamp.distance;
    radius=min(63.75,max(0.5,lamp.diameter*0.5*density));
    visible=noEvent(if lamp.radiance>0.0003 then 1 else 0);
    red=cr.code;
    green=cg.code;
    blue=cb.code;
  end SurveyLight;

  model SurveyFootprint "Quarter-pixel addresses and support of a lamp in sixteen-pixel tiles"
    input Real u,v,radius,width,height;
    output Real centerX,centerY,radiusCode,minX,minY,maxX,maxY;
  equation
    centerX=4*u+0.5;
    centerY=4*v+0.5;
    radiusCode=4*radius+0.5;
    minX=max(0,u-radius)/16;
    minY=max(0,v-radius)/16;
    maxX=min(width-1,u+radius)/16;
    maxY=min(height-1,v+radius)/16;
  end SurveyFootprint;
  annotation(Documentation(info="<html>
<p><code>SurveyPoint</code> converts clip coordinates to pixels with the vertical axis
pointing down. Zero horizontal and vertical clip components map to the middle of the
viewport.</p>
</html>"));
end SurveyProjection;
