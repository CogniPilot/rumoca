within Rumoca.Rendering;
model LampGlare "Optical scatter for a bright directional emitter seen through a clear lens"
  model GlarePixel "Glare at an angular offset already expressed in the image plane"
    input Real distance_m,axisCos,coneCos,solarSine;
    input Real deltaX,deltaY "Angular offset along image axes";
    input Real tintR,tintG,tintB "Normalized lamp colour";
    output Real red,green,blue;
  protected
    Real headOn,response,night,size,radius,halo,star,farGain,glow;
  equation
    headOn=min(1,max(0,(axisCos-coneCos)/max(0.0001,1-coneCos)));
    night=min(1,max(0,(0.085-solarSine)/0.22));
    response=headOn*headOn*(3-2*headOn)*(0.022+0.978*night*night*(3-2*night));
    size=0.009+0.066/(1+max(0,distance_m)/6);
    radius=sqrt(deltaX*deltaX+deltaY*deltaY)/size;
    halo=1.1*exp(-radius*radius*1.9)+0.11*exp(-radius*radius*0.32);
    star=(0.22*exp(-abs(deltaY)*26/size)+0.09*exp(-abs(deltaX)*20/size))*exp(-0.57*radius);
    farGain=1/(1+(distance_m/88)^2);
    glow=response*farGain*(halo+star)*min(1,max(0,5-radius));
    red=tintR*glow;
    green=tintG*glow;
    blue=tintB*glow;
  end GlarePixel;

  input Real distance_m,axisCos,coneCos,solarSine;
  input Real deltaX,deltaY,deltaZ "Offset from the lamp on the viewing sphere";
  input Real rightX,rightY,rightZ,downX,downY,downZ "Image plane axes in that frame";
  input Real tintR,tintG,tintB "Normalized lamp colour";
  output Real red,green,blue;
protected
  Real x,y;
  GlarePixel pixel(distance_m=distance_m,axisCos=axisCos,coneCos=coneCos,solarSine=solarSine,
    deltaX=x,deltaY=y,tintR=tintR,tintG=tintG,tintB=tintB);
equation
  x=(deltaX*rightX+deltaY*rightY+deltaZ*rightZ)/max(1e-12,sqrt(rightX*rightX+rightY*rightY+rightZ*rightZ));
  y=(deltaX*downX+deltaY*downY+deltaZ*downZ)/max(1e-12,sqrt(downX*downX+downY*downY+downZ*downZ));
  red=pixel.red;
  green=pixel.green;
  blue=pixel.blue;
end LampGlare;
