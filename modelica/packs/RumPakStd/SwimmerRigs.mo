// SPDX-License-Identifier: Apache-2.0
within RumPakStd;
package SwimmerRigs "Catalog skin authoring in the baked glTF frame: forward X, up Y, starboard Z"
  model Humpback
    parameter String bones[5]={"Spine3","Spine4","Tail","TopFlipper.L","TopFlipper.R"};
    parameter String signals[5]={"system.front","system.rear","system.fluke","system.port","system.starboard"};
    parameter Integer parents[5]={0,1,2,0,0} "Zero denotes the trunk";
    parameter Real centers[5,3]={{-1.8,.06,0},{-3.17,.08,0},{-4.48,.09,0},{1.35,-.46,-.9},{1.35,-.46,.9}};
    parameter Real axes[5,3]={{0,0,1},{0,0,1},{0,0,1},{0,0,1},{0,0,1}};
    parameter Real spreads[3]={.96,.78,.44};
    parameter Real hasSnout=0;
  end Humpback;

  model GreatWhite
    parameter String bones[6]={"Spine2","Spine3","Tail","Bone","Bone001","Face"};
    parameter String signals[6]={"system.trunkFlex","system.peduncle","system.caudal",
      "system.finAngle","system.finAngle","system.forebodyYaw"};
    parameter Integer parents[6]={0,1,2,0,0,0};
    parameter Real centers[6,3]={{.337,-.113,0},{-1.013,-.148,0},{-1.766,-.141,0},
      {.699,-.431,-.625},{.701,-.397,.564},{1.25,0,0}};
    parameter Real axes[6,3]={{0,1,0},{0,1,0},{0,1,0},{0,0,1},{0,0,1},{0,1,0}};
    parameter Real spreads[3]={.6,.42,.29};
    parameter Real hasSnout=1;
  end GreatWhite;

  model MantaRay
    parameter String bones[2]={"PortWing","StarboardWing"};
    parameter String signals[2]={"system.portWing","system.starboardWing"};
    parameter Integer parents[2]={0,0};
    parameter Real centers[2,3]={{0,0,-.48},{0,0,.48}};
    parameter Real axes[2,3]={{1,0,0},{-1,0,0}};
  end MantaRay;

  model Joint "Rest offsets and inverse bind translations for aligned frames"
    input Real x,y,z,px,py,pz;
    output Real dx,dy,dz,ix,iy,iz;
  equation
    dx=x-px;
    dy=y-py;
    dz=z-pz;
    ix=-x;
    iy=-y;
    iz=-z;
  end Joint;

  model SpineSkin "Blend adjacent segments and the pectorals across material and UV seams"
    input Real x,y,z,front,rear,tail,s1,s2,s3,hasSnout;
    output Real parent,child,fin,baseWeight,jointWeight,finWeight;
  protected
    Real u,v,w,t,s,blade,shoulder;
  equation
    u=max(0,min(1,.5+.5*(front-x)/s1));
    v=max(0,min(1,.5+.5*(rear-x)/s2));
    w=max(0,min(1,.5+.5*(tail-x)/s3));
    s=max(0,min(1,(x-.66)/.84))*hasSnout;
    parent=noEvent(if w>0 then 2 elseif v>0 then 1 else 0);
    child=noEvent(if s>0 then 6 else parent+1);
    t=noEvent(if s>0 then s elseif w>0 then w elseif v>0 then v else u);
    fin=noEvent(if z<0 then 4 else 5);
    blade=noEvent(if hasSnout>.5 then (abs(z)-.39)/.29 else (abs(z)-.99)/.34);
    shoulder=noEvent(if hasSnout>.5 then (-y-.24)/.13 else min((-y-.14)/.41,(x+1.45)/.49));
    finWeight=max(0,min(1,min(blade,shoulder)));
    jointWeight=t*t*(3-2*t)*(1-finWeight);
    baseWeight=(1-t*t*(3-2*t))*(1-finWeight);
  end SpineSkin;

  model DiscSkin "Keep the disc rigid and blend each driven foil through its shoulder"
    input Real z;
    output Real parent,child,fin,baseWeight,jointWeight,finWeight;
  equation
    parent=0;
    child=noEvent(if z<0 then 1 else 2);
    fin=0;
    jointWeight=min(1,max(0,(abs(z)-.46)/.15));
    baseWeight=1-jointWeight;
    finWeight=0;
  end DiscSkin;
  annotation(Documentation(info="<html>
<p>Match bone names, driving signals, pivots and axes by row. In the humpback rig a parent
index of zero means the trunk. Mesh axes are X forward, Y up and Z starboard.</p>
</html>"));
end SwimmerRigs;
