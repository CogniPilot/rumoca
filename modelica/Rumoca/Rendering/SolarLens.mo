within Rumoca.Rendering;
package SolarLens "Project a solar direction and attenuate camera flare by the covered disk"
  model Projection "Tangent-plane position for a shifted perspective camera"
    input Real x,y,z,sunUp,height,scaleX,scaleY,shiftX,shiftY;
    output Real sourceX,sourceY,pixelPitch,principalX,principalY;
  protected
    Real tangentX,tangentY;
    Real visible;
  equation
    principalX=shiftX/scaleX;
    principalY=shiftY/scaleY;
    tangentX=x/max(1e-12,-z)-principalX;
    tangentY=y/max(1e-12,-z)-principalY;
    visible=noEvent(if sunUp > -0.005 and z < 0 and height > 0 and abs(scaleX*tangentX) <= 1 and abs(scaleY*tangentY) <= 1 then 1 else 0);
    sourceX=visible*tangentX;
    sourceY=visible*tangentY;
    pixelPitch=2*visible/(max(1e-12,height)*scaleY);
  end Projection;

  model Flare "Light scattered in the lens from the visible fraction of the sun"
    input Real px,py,width,height,principalX,principalY,sourceX,sourceY,pitch,sunUp,r,g,b;
    output Real red,green,blue;
  protected
    Real x,y,lx,ly,norm,lightNorm,separation,level,attenuation;
    EarthOptics.LensPoint lens(px=px+principalX/pitch,py=height-py-principalY/pitch,
      width=width,height=height,pitch=pitch,sourceX=lx,sourceY=ly);
    SolarOptics glare(radius=separation,angle=lens.angle,axial=lens.along,
      across=lens.across,eccentricity=lens.eccentricity,solarSine=sunUp,pixel=pitch,sourceX=lx,sourceY=ly);
  equation
    x=(px-0.5*width)*pitch+principalX;
    y=(py-0.5*height)*pitch+principalY;
    lx=sourceX+principalX;
    ly=sourceY+principalY;
    norm=1/sqrt(1+x^2+y^2);
    lightNorm=1/sqrt(1+lx^2+ly^2);
    separation=sqrt((x*norm-lx*lightNorm)^2+(y*norm-ly*lightNorm)^2+(norm-lightNorm)^2);
    level=min(1,max(0,(0.45*r+0.44*g+0.11*b-0.47)/0.39));
    attenuation=level^2*(3-2*level);
    red=attenuation*(1-exp(-0.58*glare.red));
    green=attenuation*(1-exp(-0.58*glare.green));
    blue=attenuation*(1-exp(-0.58*glare.blue));
  end Flare;
  annotation(Documentation(info="<html>
<p>Use positive viewport height and nonzero projection scales. <code>Projection</code>
subtracts the camera shift before the visibility test. A direction behind the camera gives
zero visibility even if its horizontal offset is small.</p>
</html>"));
end SolarLens;
