// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package SceneFrame "ENU render rows, optical axes and mesh bindings in the Y-up scene"
  constant Real quarterTurn=atan2(1,0);

  model Direction "Scene coordinates of an ENU point or of a quaternion's vector part"
    input Real east,north,up;
    output Real x,y,z;
  equation
    x=east;
    y=up;
    z=-north;
  end Direction;

  model Enu "Inverse basis change, also for the vector part of a rotation"
    input Real x,y,z;
    output Real east,north,up;
  equation
    east=x;
    north=-z;
    up=y;
  end Enu;

  model Optical "Right, down, forward camera axes in ENU from the scene camera attitude"
    input Real qx,qy,qz,qw;
    output Real w,x,y,z;
  protected
    constant Real h=sqrt(.5);
  equation
    // Rotate the scene basis back about east, then turn the camera about its right axis.
    w=-h*(qx+qw);
    x=h*(qw-qx);
    y=h*(qz+qy);
    z=h*(qz-qy);
  end Optical;

  model LinkAxis "MJCF links keep forward-left-up mesh axes. Ordinary glTF links carry a yaw"
    input Real flu,yaw;
    output Real x,y,z,w;
  equation
    x=noEvent(if flu>0 then -sin(quarterTurn/2) else 0);
    y=noEvent(if flu>0 then 0 else sin(yaw/2));
    z=0;
    w=noEvent(if flu>0 then cos(quarterTurn/2) else cos(yaw/2));
  end LinkAxis;

  model Heading "Yaw counterclockwise from east and compass clockwise from north"
    input Real w,x,y,z;
    output Real yaw,compass;
  equation
    yaw=atan2(2*(w*z+x*y),1-2*(y*y+z*z));
    compass=atan2(1-2*(y*y+z*z),2*(w*z+x*y));
  end Heading;

  model Attitude "Scalar-first ENU quaternion of Rz(yaw) Ry(pitch) Rx(roll)"
    input Real roll,pitch,yaw;
    output Real w,x,y,z;
  protected
    Real cr,cp,cy,sr,sp,sy;
  equation
    cr=cos(roll/2);
    cp=cos(pitch/2);
    cy=cos(yaw/2);
    sr=sin(roll/2);
    sp=sin(pitch/2);
    sy=sin(yaw/2);
    w=cr*cp*cy+sr*sp*sy;
    x=sr*cp*cy-cr*sp*sy;
    y=cr*sp*cy+sr*cp*sy;
    z=cr*cp*sy-sr*sp*cy;
  end Attitude;

  constant Integer poseWidth=3+4 "ENU position and scalar-first quaternion";
  constant Integer instanceWidth=1+poseWidth "An identifier followed by a root pose";
  constant Integer obstacleWidth=3+3+1 "ENU center, half extents and yaw";

  model ReadLayout "Zero-based scalar offsets for a single Render system read"
    input Real slots,capacity,withLinks,withMesh;
    output Real id,pose,nLinks,links,meshId,scalars;
  protected
    Real afterRoots,afterLinks;
  equation
    id=0;
    pose=slots;
    afterRoots=pose+slots*poseWidth;
    nLinks=noEvent(if withLinks>0 then afterRoots else -1);
    links=noEvent(if withLinks>0 then afterRoots+slots else -1);
    afterLinks=noEvent(if withLinks>0 then links+slots*capacity*poseWidth else afterRoots);
    meshId=noEvent(if withMesh>0 then afterLinks else -1);
    scalars=noEvent(if withMesh>0 then afterLinks+slots else afterLinks);
    annotation(Documentation(info="<html><p>Bind identifiers and root poses first. When the system supplies articulated links, read all active counts before the padded rows for each slot. Only time-varying mesh identifiers belong in this read. An absent field has offset −1.</p></html>"));
  end ReadLayout;

  model PoseRange "Position and quaternion boundaries in a dense ENU buffer"
    input Real base,row;
    output Real position,rotation,limit;
  equation
    position=base+row*poseWidth;
    rotation=position+3;
    limit=position+poseWidth;
  end PoseRange;

  model PacketRows "Widths and row starts for additional render systems and scenery inputs"
    input Real slot;
    output Real poseSize,instanceSize,boxSize,identifier,root,box;
  equation
    poseSize=poseWidth;
    instanceSize=instanceWidth;
    boxSize=obstacleWidth;
    identifier=slot*instanceSize;
    root=identifier+1;
    box=slot*boxSize;
  end PacketRows;

  model FrameSize "A primary root with its links and a separate stream of identified roots"
    input Real poseScalars,instanceScalars;
    output Real linkCount,instanceCount;
  equation
    linkCount=poseScalars/poseWidth-1;
    instanceCount=instanceScalars/instanceWidth;
  end FrameSize;

  model RenderSlot "Discrete render identifiers and active link count received as Real channels"
    input Real meshId,links,capacity;
    output Real mesh,active;
  equation
    mesh=noEvent(floor(meshId+.5));
    active=min(capacity,max(0,noEvent(floor(links+.5))));
  end RenderSlot;

  model Fallback "Metre dimensions and sRGB paints of a missing body, heading mark and link"
    output Real length,height,width,center,bodyPaint,roughness,metalness;
    output Real noseLength,noseHeight,noseWidth,noseX,noseY,nosePaint;
    output Real linkRadius,linkDepth,linkSides,linkTilt,linkPaint,linkRoughness;
  equation
    length=4;
    height=1.6;
    width=2;
    center=1.2;
    bodyPaint=111*65536+127*256+90;
    roughness=.6;
    metalness=.2;
    noseLength=.3;
    noseHeight=.6;
    noseWidth=1.6;
    noseX=length/2;
    noseY=.2;
    nosePaint=27*65536+34*256+43;
    linkRadius=.4;
    linkDepth=.25;
    linkSides=20;
    linkTilt=quarterTurn;
    linkPaint=22*65536+24*256+27;
    linkRoughness=.9;
  end Fallback;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.Rendering.SceneFrame.Direction\">Direction</a> to map east,
north and up to <code>{east,up,-north}</code>. For example, one metre north lies along
negative scene Z. <a href=\"modelica://Rumoca.Rendering.SceneFrame.Enu\">Enu</a> reverses the
change of basis.</p>
</html>"));
end SceneFrame;
