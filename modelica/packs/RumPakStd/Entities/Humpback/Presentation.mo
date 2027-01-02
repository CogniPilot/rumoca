// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humpback;
package Presentation "Camera clearance and water effects for the articulated animal"
  model Settings "Render resources and zero-based channels in the shared harbor frame"
    parameter Integer cameraSections=8;
    parameter String cameraMorph="Feed";
    parameter String sprayModel="WhaleSpray";
    parameter String plumeName="Humpback blow";
    parameter String bubblesName="Breach bubble cloud";
    parameter String curtainName="Breach water curtain";
    parameter String sprayName="Breach impact spray";
    parameter String runoffName="Fluke runoff and surface spray";
    parameter String slapEvent="fluke slap";
    parameter Integer plumeColor=15922677;
    parameter Integer bubblesColor=13690857;
    parameter Integer plumeCount=168;
    parameter Integer bubblesCount=160;
    parameter Integer curtainColumns=97;
    parameter Integer curtainRows=5;
    parameter Integer sprayCount=520;
    parameter Integer runoffCount=20;
    parameter Integer edgeCount=16;
    parameter Integer leftEdge=3;
    parameter Integer rightEdge=12;
    parameter Integer breathChannel=22;
    parameter Integer surfaceChannel=23;
    parameter Integer impactChannel=60 "Time, ENU position and entry speed";
    parameter Integer firstSection=1 "Skip the leading wake sample";
    parameter Integer wakeStride=5;
  end Settings;

  model CameraBand "Assign a whole rest triangle to one longitudinal section"
    input Real za,zb,zc,startZ,endZ,count;
    output Real band;
  equation
    band=min(count-1,max(0,noEvent(floor(count*((za+zb+zc)/3-startZ)/max(1e-12,endZ-startZ)))));
  end CameraBand;

  model CameraClearance "Keep the near-plane corners clear of the posed body"
    input Real fovDegrees,zoom,aspect,nearDistance;
    output Real padding;
  protected
    Real angle,slope;
  equation
    angle=fovDegrees*3.141592653589793/360;
    slope=sin(angle)/max(1e-12,zoom*cos(angle));
    padding=.015+nearDistance*sqrt(1+slope*slope*(1+aspect*aspect));
  end CameraClearance;

  model CameraStep "Move beyond the farthest overlapping section, including tangencies"
    input Real farthest,exitDistance;
    output Real distance;
  equation
    distance=max(farthest,exitDistance+.001);
  end CameraStep;

  model EffectFrame "Visibility is evaluated every frame, particle buffers at about 25 Hz"
    input Real now,previous,hasPrevious,stamp,entrySpeed,breathAge,socketUp,water,speed,heading;
    output Real age,plume,bubbles,curtain,refresh,rewind,ve,vn;
  equation
    age=now-stamp;
    plume=if noEvent(breathAge>=0 and breathAge<3.2 and socketUp>=water-.05) then 1 else 0;
    bubbles=if noEvent(entrySpeed>1.2 and age>=0 and age<8.5) then 1 else 0;
    curtain=if noEvent(bubbles>0 and age<2.8) then 1 else 0;
    rewind=if noEvent(now<previous) then 1 else 0;
    refresh=if noEvent(hasPrevious<=0 or rewind>0 or now-previous>=.039) then 1 else 0;
    ve=speed*cos(heading);
    vn=speed*sin(heading);
  end EffectFrame;

  model EdgeContact "Sample the free surface midway between the two moving flukes"
    input Real x1,y1,z1,x2,y2,z2;
    output Real east,north,up;
  equation
    east=(x1+x2)/2;
    north=(y1+y2)/2;
    up=(z1+z2)/2;
  end EdgeContact;

  model SlapSound "Arm in air, trigger on a fast downward crossing and suppress a simultaneous breach"
    input Real now,previous,up,water,priorClearance,armed,quietUntil,entrySpeed,age;
    output Real clearance,nextArmed,nextQuietUntil,gain;
  protected
    Real dt,crossing,hit;
  equation
    dt=now-previous;
    clearance=up-water;
    crossing=if noEvent(armed>0 and dt>0 and dt<.24 and clearance<=0 and priorClearance>0)
      then (priorClearance-clearance)/max(1e-12,dt) else 0;
    nextArmed=if noEvent(clearance>.18 or (armed>0 and dt>0 and dt<.24 and clearance>0)) then 1 else 0;
    hit=if noEvent(crossing>=.85 and now>=quietUntil) then crossing else 0;
    nextQuietUntil=if noEvent(dt<0) then now else if noEvent(hit>0) then now+.7 else quietUntil;
    gain=if noEvent(entrySpeed>1.2 and age>=0 and age<.35) then 0 else hit/2.4;
  end SlapSound;

  model WakeSection "Displacement weighted by the section's waterline contact"
    input Real displacement,fraction;
    output Real area;
  equation
    area=displacement*fraction;
  end WakeSection;

  model ImpactDrop "Transform an impact parcel from the body at entry into the world frame"
    input Real stamp,x,y,z,heading,dx,dy,vx,vy,vz,delayTime,index;
    output Real east,north,up,birth,ve,vn,vu,radius,level,clearance;
  protected
    Real c,s;
  equation
    c=cos(heading);
    s=sin(heading);
    east=x+c*dx-s*dy;
    north=y+s*dx+c*dy;
    up=z+.03;
    birth=stamp+delayTime;
    ve=c*vx-s*vy;
    vn=s*vx+c*vy;
    vu=vz;
    radius=.010+.015*(6*index-13*noEvent(floor(6*index/13)))/12;
    level=z;
    clearance=.049;
  end ImpactDrop;

  model CurtainUV "Sample the closed sheet from the submerged root to its moving rim"
    input Real column,row,columns,rows;
    output Real u,v;
  equation
    u=column/(columns-1);
    v=row/(rows-1);
  end CurtainUV;
  annotation(Documentation(info="<html>
<p><code>CameraBand</code> assigns whole triangles in the rest mesh to clearance regions. Keep
those assignments with the same mesh when the animal bends so that all three vertices of a
face use the same region.</p>
</html>"));
end Presentation;
