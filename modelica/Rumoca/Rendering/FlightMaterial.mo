// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package FlightMaterial "Image coordinates and color transfer for airborne effects"
  model BreakupEmitter "Feed the attached flame until the wreck leaves only a smoke trail"
    input Real fire,smoke,onGround;
    input Real eastSpeed(unit="m/s"),northSpeed(unit="m/s"),climb(unit="m/s");
    output Real burning,level,trail;
    output Real speed(unit="m/s");
  equation
    burning=noEvent(if fire>0 then 1 else 0);
    level=35*(1-fire);
    speed=sqrt(eastSpeed^2+northSpeed^2+climb^2)*noEvent(if onGround>0 then 0 else 1);
    trail=noEvent(if fire>0 then 0 else smoke);
  end BreakupEmitter;

  model MotorWake "Exhaust source in the scene's east, north and up coordinates"
    input Real x(unit="m"),y(unit="m"),z(unit="m");
    input Real dx,dy,dz,glow,smoke;
    output Real east(unit="m"),north(unit="m"),up(unit="m");
    output Real active;
  protected
    constant Real offset(unit="m")=1.48;
  equation
    active=noEvent(if glow>0 or smoke>0 then 1 else 0);
    east=x-offset*dx;
    north=y-offset*dy;
    up=z-offset*dz;
  end MotorWake;

  model WakeLayout "Sample density and smoke release along a WakeSample stream"
    input Real motor "One for motor exhaust, zero for a burning surface";
    output Real steps,smokeSample,flameLayer;
    output Real glowDiameter(unit="m");
  equation
    steps=noEvent(if motor>0 then 24 else 16);
    smokeSample=noEvent(if motor>0 then steps else steps/2);
    flameLayer=noEvent(if motor>0 then 2 else 3);
    glowDiameter=1.82;
  end WakeLayout;

  model Emission "One world-space sample of a released or attached stream"
    input Real kind,age,id,ordinal,intensity,ember,seedScale;
    input Real x,y,z,vx,vy,vz "Source point and velocity in ENU";
    output Real east,north,up,layer,diameter,opacity,angle;
  protected
    ParticleMotion drop(kind=kind,age=noEvent(if ember>0 then 0 else age),seed=id*seedScale+ordinal,
      intensity=noEvent(if ember>0 then max(0,min(1,5-age)) else intensity));
  equation
    east=x+drop.east+drop.carry*vx;
    north=y+drop.north+drop.carry*vy;
    up=z+drop.height+drop.carry*vz;
    layer=noEvent(if kind<.5 then 1 else if kind<1.5 then 0 else if kind<2.5 then 3
      else if kind<3.5 or (kind>5.5 and kind<6.5) then 5 else 2);
    diameter=drop.diameter;
    opacity=noEvent(if drop.opacity<.008 then 0 else drop.opacity);
    angle=drop.angle;
  end Emission;

  model FlightCorner "One projected particle corner in eye space"
    input Real u,v,eyeX,eyeY,eyeZ,layer,size,angle,projection,atlasScale;
    output Real x,y,atlasV;
  protected
    ParticleVertex vertex(x=u-0.5,y=v-0.5,layer=layer,size=size,angle=angle,
      depth=-eyeZ,projection=projection,v=v);
  equation
    x=eyeX+vertex.right;
    y=eyeY+vertex.up;
    atlasV=atlasScale*vertex.atlasV;
  end FlightCorner;

  model FlightInk "Atlas sample tinted by the particle source"
    input Real r,g,b,alpha,tintR,tintG,tintB,strength;
    output Real red,green,blue,opacity;
  protected
    ParticleCoverage coverage(alpha=alpha,strength=strength);
  equation
    red=r*tintR;
    green=g*tintG;
    blue=b*tintB;
    opacity=coverage.opacity;
  end FlightInk;

  model HeatLookup "Refracted image address in top-left pixel coordinates"
    input Real eyeX,eyeY,eyeZ,x,y,z,pixelX,pixelY,width,height,age,power;
    output Real u,v,visible;
  protected
    JetRefraction jet(eyeX=eyeX,eyeY=eyeY,eyeZ=eyeZ,x=x,y=y,z=z,
      pixelX=pixelX,pixelY=height-pixelY,age=age,power=power);
  equation
    u=(pixelX+jet.shiftX)/width;
    v=(pixelY-jet.shiftY)/height;
    visible=noEvent(if jet.coverage<0.001 then 0 else 1);
  end HeatLookup;

  model HeatRegion "Map a refracted pixel into a cropped lower-left camera capture"
    input Real eyeX,eyeY,eyeZ,x,y,z,pixelX,pixelY,left,bottom,width,height,age,power;
    output Real u,v,visible;
  protected
    JetRefraction jet(eyeX=eyeX,eyeY=eyeY,eyeZ=eyeZ,x=x,y=y,z=z,
      pixelX=pixelX,pixelY=pixelY,age=age,power=power);
    Real sx,sy,edge,blend,weight;
  equation
    sx=pixelX-left;
    sy=pixelY-bottom;
    edge=min(min(sx,width-sx),min(sy,height-sy));
    blend=min(1,max(0,(edge-1)/9));
    weight=blend^2*(3-2*blend);
    // Linear filtering needs a full texel. Outside the capture leave the
    // framebuffer untouched even when the projected plume extends past it.
    u=min(width-0.5,max(0.5,sx+weight*jet.shiftX))/width;
    v=min(height-0.5,max(0.5,sy+weight*jet.shiftY))/height;
    visible=noEvent(if edge<=1 or jet.coverage<0.001 then 0 else 1);
  end HeatRegion;
end FlightMaterial;
