// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package TrainingView "Environment and motion cues for fleets of independent training lanes"
  model SwellLayout "Use the full lane in a fleet view and a fixed inspection radius on focus"
    input Real halfWidth,focused;
    output Real divisions,side,radius;
  equation
    divisions=12;
    side=divisions+1;
    radius=noEvent(if focused>0 then 12 else halfWidth);
  end SwellLayout;

  model SwellNode "One normalized lattice corner and the strength of the edge it belongs to"
    input Real divisions,index,line;
    output Real u,v,major;
  protected
    HullView.Grid point(columns=divisions+1,rows=divisions+1,index=index,diagonals=0);
  equation
    u=2*point.column/divisions-1;
    v=2*point.row/divisions-1;
    major=noEvent(if line-3*floor(line/3)<1 then 1 else 0);
  end SwellNode;

  model FleetSurface "World-fixed wavelets used to judge speed and heading"
    input Real x,y,pixelX,pixelY,r,g,b;
    output Real red,green,blue;
  protected
    Real swell,fine,scale,crest;
    SurfaceDetail.Ramp blur(value=max(pixelX,pixelY),lower=.08,upper=1.1);
    SurfaceDetail.Ramp whitecap(value=fine,lower=.85,upper=1);
  equation
    swell=sin(.22*x+.14*y+.62*sin(.27*y));
    fine=sin(1.18*x-.98*y+.8*swell+sin(.38*x));
    scale=.98+.075*swell+.085*fine*(1-blur.fraction);
    crest=whitecap.fraction*max(0,swell)*(1-blur.fraction);
    red=r*scale+.07*crest;
    green=g*scale+.11*crest;
    blue=b*scale+.12*crest;
  end FleetSurface;

  model SwellVector "Pack one directional swell sample per lane"
    input Real waveNumber,bearing;
    output Real waveX,waveY;
  equation
    waveX=waveNumber*cos(bearing);
    waveY=waveNumber*sin(bearing);
  end SwellVector;

  model SwellVertex "Common wave elevation and normal for the local surface and inspection grid"
    input Real u,v,radius,centerX,centerY,amplitude,waveX,waveY,phase,grid;
    output Real x,y,z,slopeX,slopeY;
  protected
    Real dx,dy,angle,factor;
  equation
    dx=radius*u;
    dy=radius*v;
    angle=phase+(waveX*dx+waveY*dy);
    factor=amplitude*cos(angle);
    x=centerX+dx;
    y=centerY+dy;
    z=amplitude*sin(angle)+.018*grid;
    slopeX=factor*waveX;
    slopeY=factor*waveY;
  end SwellVertex;

  model SwellPixel "Filtered local water with slope-dependent light and grazing reflection"
    input Real u,v,x,y,z,slopeX,slopeY,eyeX,eyeY,eyeZ;
    output Real red,green,blue,alpha;
  protected
    Real ripple,nx,ny,unit,dx,dy,dz,facing,light,reflection;
    SurfaceDetail.Ramp edge(value=max(abs(u),abs(v)),lower=.7,upper=1);
  equation
    ripple=sin(x*2.8+y*1.7)+.55*sin(-1.2*x+3.4*y);
    nx=-slopeX+.065*ripple;
    ny=-slopeY-.05*ripple;
    unit=1/sqrt(nx*nx+ny*ny+1);
    dx=eyeX-x;
    dy=eyeY-y;
    dz=eyeZ-z;
    facing=(dx*nx+dy*ny+dz)*unit/sqrt(max(1e-20,dx*dx+dy*dy+dz*dz));
    reflection=.7*(1-min(1,max(0,facing)))^3;
    light=.5+.5*unit*(nx*.3-ny*.65+.6)/sqrt(.3^2+.65^2+.6^2);
    red=(.016+.044*light)*(1-reflection)+.19*reflection;
    green=(.09+.12*light)*(1-reflection)+.39*reflection;
    blue=(.13+.15*light)*(1-reflection)+.48*reflection;
    alpha=.92*(1-edge.fraction);
  end SwellPixel;

  model SwellGrid "Keep major intervals distinct as the inspection grid fades"
    input Real u,v,major;
    output Real alpha;
  protected
    SurfaceDetail.Ramp edge(value=max(abs(u),abs(v)),lower=.77,upper=1);
  equation
    alpha=(.63+.33*major)*(1-.65*edge.fraction);
  end SwellGrid;

  model PoseColumn "Interpolate one column of the lane's already posed bone matrix"
    input Real fromX,fromY,fromZ,fromW,toX,toY,toZ,toW,blend;
    output Real x,y,z,w;
  protected
    Real a,b;
  equation
    b=min(1,max(0,blend));
    a=1-b;
    x=fromX*a+toX*b;
    y=fromY*a+toY*b;
    z=fromZ*a+toZ*b;
    w=fromW*a+toW*b;
  end PoseColumn;

  model DecisionReturn "Continue the DiverLiveUpdate discount across six-decision block boundaries"
    input Real reward,future;
    output Real value;
  equation
    value=reward+.94*future;
  end DecisionReturn;
  annotation(Documentation(info="<html>
<p><code>SwellLayout</code> uses 12 divisions and 13 vertices per side. Focusing a lane
changes its display radius from the lane half width to 12 while retaining the same lattice
resolution.</p>
</html>"));
end TrainingView;
