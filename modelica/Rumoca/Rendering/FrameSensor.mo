within Rumoca.Rendering;
package FrameSensor "Camera depth recording and block optical flow"
  model Layout "Block centres, contrast neighbourhood and displacement search in pixels"
    parameter Integer grid=3;
    parameter Integer patch=3;
    parameter Integer search=7;
  end Layout;

  model DepthPixel "Unsigned little-endian millimetres, with zero for the clear plane"
    input Real clipDepth,nearPlane,farPlane;
    output Real low,high;
  protected
    Real distanceM,mm,upper;
  equation
    distanceM=nearPlane*farPlane/(farPlane-(farPlane-nearPlane)*clipDepth);
    mm=noEvent(if clipDepth>=1 then 0 else floor(1000*distanceM+0.5));
    upper=noEvent(floor(mm/256));
    low=(mm-256*upper)/255;
    high=upper/255;
    annotation(Documentation(info="<html>
<p>Use the same near and far planes in metres as the camera. For depths that fit in two bytes,
recover millimetres as <code>255*(low + 256*high)</code> before rounding. A cleared pixel
returns two zeros. The conversion does not clamp distances to 65535 mm.</p>
</html>"));
  end DepthPixel;

  model Tile "Downward camera correlation grid"
    input Real x,y,pixels;
    output Real u,v,stride,initialCost;
  equation
    u=0.31+(x-0.5)*0.19;
    v=0.31+(y-0.5)*0.19;
    stride=1/pixels;
    initialCost=2;
  end Tile;

  model Tap "Offset from a block centre in sensor pixels"
    input Real u,v,stride,x,y;
    output Real sampleU,sampleV;
  equation
    sampleU=u+stride*x;
    sampleV=v+stride*y;
  end Tap;

  model Luminance "Linear Rec. 709 channels"
    input Real red,green,blue;
    output Real brightness;
  equation
    brightness=red*0.2126+green*0.7152+blue*0.0722;
  end Luminance;

  model TextureContrast "Neighbour differences for the PX4Flow texture gate"
    input Real centre,right,above;
    output Real contrast;
  equation
    contrast=abs(centre-right)+abs(centre-above);
  end TextureContrast;

  model TextureGate "Reject flat tiles before reading the second frame"
    input Real contrast,side,threshold;
    output Real usable,neutral;
  equation
    usable=noEvent(if contrast/(2*side*side)>=threshold then 1 else 0);
    neutral=0.5;
  end TextureGate;

  model Mismatch "Absolute difference between luminance samples"
    input Real reference,candidate;
    output Real error;
  equation
    error=abs(reference-candidate);
  end Mismatch;

  model Match "Lowest and second lowest mean absolute differences, with deterministic tie order"
    input Real bestX,bestY,low,second,x,y,total,count;
    output Real winnerX,winnerY,bestCost,nextCost;
  protected
    Real score;
  equation
    score=total/count;
    winnerX=noEvent(if score<low then x else bestX);
    winnerY=noEvent(if score<low then y else bestY);
    bestCost=min(score,low);
    nextCost=noEvent(if score<low then low else min(score,second));
  end Match;

  model Estimate "Parabolic subpixel fit and rejection of ambiguous or clipped matches"
    input Real bestX,bestY,low,second,left,right,down,up,count,search;
    output Real horizontal,vertical,quality;
  protected
    Real l,r,d,u,dx,dy,confidence;
  equation
    l=left/count;
    r=right/count;
    d=down/count;
    u=up/count;
    dx=min(0.5,max(-0.5,0.5*(l-r)/max(0.001,l+r-2*low)));
    dy=min(0.5,max(-0.5,0.5*(d-u)/max(0.001,d+u-2*low)));
    horizontal=0.5+(bestX+dx)/16;
    vertical=0.5+(bestY+dy)/16;
    confidence=min(1,max(0,(second-low)*35))*min(1,max(0,1-low/0.13));
    quality=noEvent(if max(abs(bestX),abs(bestY))>=search then 0 else confidence);
  end Estimate;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.Rendering.FrameSensor.DepthPixel\">DepthPixel</a> to save
depth separately from image intensity. The optical flow layout uses pixel units and defaults
to <code>grid=3</code>, <code>patch=3</code> and <code>search=7</code>.</p>
</html>"));
end FrameSensor;
