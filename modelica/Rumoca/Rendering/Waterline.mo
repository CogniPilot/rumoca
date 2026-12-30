within Rumoca.Rendering;
package Waterline "Over-under view through a flat near plane or spherical underwater camera port"
  model PortTarget "Bound two simultaneous color and depth captures by the detail setting"
    input Real width,height,detail,maxSamples;
    output Real columns,rows,samples;
  protected
    Real pixels,scale;
  equation
    pixels=if noEvent(detail<2) then 650000 elseif noEvent(detail<3) then 1440000 else 2304000;
    scale=min(1,sqrt(pixels/max(1,width*height)));
    columns=max(1,noEvent(floor(width*scale)));
    rows=max(1,noEvent(floor(height*scale)));
    samples=if noEvent(detail>=3) then min(2,maxSamples) else 0;
  end PortTarget;

  model PortView "Choose the camera medium and use the lens of the actual projection"
    input Real eyeHeight,band,verticalScale;
    output Real submerged,split,slope;
  equation
    submerged=if noEvent(eyeHeight<0) then 1 else 0;
    split=if noEvent(band>0 and abs(eyeHeight)<=band) then 1 else 0;
    slope=1/max(1e-9,verticalScale);
  end PortView;

  model PortIntersection "Intersect an eye ray with the active camera window"
    input Real u,v,slope,aspect,nearPlane,eyeE,eyeN,eyeU;
    input Real fE,fN,fU,rE,rN,rU,uE,uN,uU,portE,portN,portU,radius;
    output Real east,north,up;
  protected
    Real x,y,e,n,z,inverse,dE,dN,dU,a,b,c,along,plane,dome,travel;
  equation
    x=(2*u-1)*aspect;
    y=2*v-1;
    e=fE+slope*(uE*y+rE*x);
    n=fN+slope*(uN*y+rN*x);
    z=fU+slope*(uU*y+rU*x);
    inverse=1/max(.00001,sqrt(e*e+n*n+z*z));
    dE=e*inverse;
    dN=n*inverse;
    dU=z*inverse;
    a=eyeE-portE;
    b=eyeN-portN;
    c=eyeU-portU;
    along=dE*a+dN*b+dU*c;
    plane=nearPlane/max(.001,dE*fE+dN*fN+dU*fU);
    dome=-along+sqrt(max(0,along*along+radius*radius-(a*a+b*b+c*c)));
    travel=if noEvent(radius>0) then dome else plane;
    east=eyeE+dE*travel;
    north=eyeN+dN*travel;
    up=eyeU+dU*travel;
  end PortIntersection;

  model PortMeniscus "Refract the image around the waterline"
    input Real u,v,up,swell,chop;
    output Real glassU,glassV,height,edge;
  protected
    Real direction;
  equation
    height=up-swell-chop;
    edge=exp(-380*abs(height));
    direction=if noEvent(height<0) then -1 else if noEvent(height>0) then 1 else 0;
    glassU=min(1,max(0,u));
    glassV=min(1,max(0,v+.009*edge*direction));
  end PortMeniscus;

  model PortPixel "Blend the dry and submerged passes across the antialiased meniscus"
    input Real seaR,seaG,seaB,airR,airG,airB,height,edge,pixel;
    output Real red,green,blue,opacity;
  protected
    Real width,wet,dry,rim;
    SurfaceDetail.Ramp air(value=height,lower=-width,upper=width);
  equation
    width=max(.0018,pixel);
    rim=.27*edge;
    wet=(1-rim)*(1-air.fraction);
    dry=(1-rim)*air.fraction;
    red=wet*seaR+dry*airR+.68*rim;
    green=wet*seaG+dry*airG+.83*rim;
    blue=wet*seaB+dry*airB+.87*rim;
    opacity=1;
  end PortPixel;
  annotation(Documentation(info="<html><p>The signed height of the eye above the sampled surface selects the medium. Inside the transition band the camera draws both images. The water level at each pixel selects their blend, including a thin refractive edge.</p><p>For a spherical port use the physical centre and a positive radius. Otherwise the intersection lies on the camera near plane. Vertical scale is the focal length in normalized screen coordinates, including zoom.</p></html>"));
end Waterline;
