// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package SubseaParticles "Survey vehicle viewport and suspended matter in the lamp beams"
  model WindowAlpha "Increase acrylic opacity at grazing angles"
    input Real base,facing;
    output Real alpha;
  equation
    alpha=base+(.55-base)*(1-min(1,max(0,facing)))^4;
  end WindowAlpha;

  model ParticleLamp "Attenuated contribution from a single survey lamp"
    input Real x,y,z,lampX,lampY,lampZ,axisX,axisY,axisZ,cone,reach;
    output Real light;
  protected
    Real dx,dy,dz,distance_m,facing;
    SurfaceDetail.Ramp edge(value=facing,lower=cone,upper=max(cone+1e-7,min(1,cone+.065)));
    SurfaceDetail.Ramp fade(value=distance_m,lower=.5*reach,upper=max(.000001,reach));
  equation
    dx=x-lampX;
    dy=y-lampY;
    dz=z-lampZ;
    distance_m=sqrt(dx*dx+dy*dy+dz*dz);
    facing=(dx*axisX+dy*axisY+dz*axisZ)/max(.01,distance_m);
    light=if noEvent(reach>0) then edge.fraction*(1-fade.fraction)/(1+.1*distance_m^2) else 0;
  end ParticleLamp;

  model BubblePoint "Project a 4.4 mm bubble and conserve area below one pixel"
    input Real strength,viewZ,pixels,cssHeight,projection,ambient,port,starboard;
    output Real pixelSize,brightness;
  protected
    Real diameter,lit;
  equation
    diameter=min(5.6*pixels/max(1,cssHeight),.0022*pixels*projection/max(.05,-viewZ));
    pixelSize=max(1,diameter);
    lit=min(1,.8*ambient+.95*min(1,port+starboard));
    brightness=strength*min(1,diameter*diameter)*lit;
  end BubblePoint;

  model BubblePixel "Bright annulus with a soft outer edge"
    input Real u,v,brightness;
    output Real red,green,blue,alpha;
  protected
    Real radius;
    SurfaceDetail.Ramp rim(value=radius,lower=.45,upper=.86);
    SurfaceDetail.Ramp edge(value=radius,lower=.86,upper=1);
  equation
    radius=2*sqrt((u-.5)^2+(v-.5)^2);
    red=.75;
    green=.94;
    blue=.98;
    alpha=brightness*(.2+.7*rim.fraction)*(1-edge.fraction);
  end BubblePixel;

  model SiltPoint "Tumbling grains fade near the eye, surface and visibility limit"
    input Real grain,x,y,z,eyeX,eyeY,eyeZ,surface,clock_s,pixels,ambient,port,starboard;
    output Real pixelSize,brightness;
  protected
    Real d,diameter,turn,lit;
    SurfaceDetail.Ramp glint(value=turn,lower=-.65,upper=.63);
    SurfaceDetail.Ramp distant(value=d,lower=4.4,upper=6.4);
    SurfaceDetail.Ramp close(value=d,lower=.12,upper=.48);
    SurfaceDetail.Ramp wet(value=surface-z,lower=.015,upper=.13);
  equation
    d=sqrt((x-eyeX)^2+(y-eyeY)^2+(z-eyeZ)^2);
    diameter=max(1.45,pixels*max(1.15,min(3.2,1+(1+2.35*grain)/max(.55,d))))*(.25+.75*grain^3);
    turn=sin(clock_s*(.72+.93*grain)+71*grain)+.28*sin(clock_s*.92+43*grain);
    lit=(.39*ambient+.78*min(1,port+starboard))*(.46+.54*grain);
    pixelSize=max(1,diameter);
    brightness=lit*(1-distant.fraction)*close.fraction*wet.fraction*glint.fraction*min(1,diameter*diameter);
  end SiltPoint;

  model SiltPixel "Diffuse footprint of suspended sediment"
    input Real u,v,brightness;
    output Real red,green,blue,alpha;
  protected
    SurfaceDetail.Ramp edge(value=(2*u-1)^2+(2*v-1)^2,lower=.16,upper=1);
  equation
    red=.60;
    green=.76;
    blue=.77;
    alpha=brightness*(1-edge.fraction);
  end SiltPixel;
end SubseaParticles;
