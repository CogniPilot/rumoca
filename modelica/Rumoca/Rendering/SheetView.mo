// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package SheetView "Straight tangent legs and the contact arc of a sheet passing a moving mast"
  constant Real tau=2*atan2(0,-1);
  constant Real heel=.443;

  model Mast "Interpolate measured stations at line height or follow the unloaded mast"
    input Real measured,height,ax,ay,az,bx,by,bz,dx,dy;
    output Real x,y,bottom;
  protected
    Real t;
  equation
    bottom=noEvent(if measured>0 then az else heel);
    t=min(1,max(0,(height-az)/max(1e-12,bz-az)));
    x=dx+noEvent(if measured>0 then ax+t*(bx-ax) else .44-.112*(height-heel));
    y=dy+noEvent(if measured>0 then ay+t*(by-ay) else 0);
  end Mast;

  model Arc "Reduce both tangent differences onto the same positive turn before comparing sides"
    input Real angle;
    output Real sweep;
  protected
    Real complete,shifted;
  equation
    complete=noEvent(if angle<0 then -floor(-angle/tau) else floor(angle/tau));
    shifted=angle-complete*tau+tau;
    sweep=shifted-tau*noEvent(floor(shifted/tau));
  end Arc;

  model Route "Choose the shorter wrap except for near ties, where the previous side is kept"
    input Real fromX,fromY,fromZ,toX,toY,toZ,mastAX,mastAY,mastBX,mastBY,bottom,radius,prior;
    output Real side,ax,ay,bx,by,clearance,startAngle,sweep,first,arc,last,distance;
  protected
    Real dx,dy,squared,closest,missSquared,ar,br,a,b,ao,bo,turn;
    Arc ccw(angle=b-bo-a-ao);
    Arc cw(angle=a-ao-b-bo);
  equation
    ax=fromX-mastAX;
    ay=fromY-mastAY;
    bx=toX-mastBX;
    by=toY-mastBY;
    dx=bx-ax;
    dy=by-ay;
    squared=dx^2+dy^2;
    closest=max(0,min(1,-(ax*dx+ay*dy)/max(1e-24,squared)));
    missSquared=(ax+closest*dx)^2+(ay+closest*dy)^2;
    ar=sqrt(ax^2+ay^2);
    br=sqrt(bx^2+by^2);
    clearance=max(0,min(radius,min(ar,br)));
    a=atan2(ay,ax);
    b=atan2(by,bx);
    ao=acos(min(1,clearance/max(.001,ar)));
    bo=acos(min(1,clearance/max(.001,br)));
    turn=noEvent(if abs(ccw.sweep-cw.sweep)*clearance<.025 and abs(prior)>0 then prior
      elseif ccw.sweep<=cw.sweep then 1 else -1);
    startAngle=a+turn*ao;
    sweep=noEvent(if turn>0 then ccw.sweep else cw.sweep);
    first=sqrt(max(0,ar^2-clearance^2));
    arc=sweep*clearance;
    last=sqrt(max(0,br^2-clearance^2));
    distance=first+arc+last;
    side=noEvent(if max(fromZ,toZ)<bottom or squared<=0 or missSquared>=radius^2
      or clearance<.001 or distance<.001 then 0 else turn);
  end Route;

  model Knot "Allocate half the stations to mast contact and apply slack by arclength"
    input Real index,count,fromZ,toZ,sag,side,ax,ay,bx,by,clearance,startAngle,sweep,first,arc,last,distance;
    output Real x,y,z;
  protected
    Real enter,leave,t,angle,along,fraction,entryX,entryY,exitX,exitY;
  equation
    enter=noEvent(floor((count-1)/4));
    leave=count-1-enter;
    t=noEvent(if index<=enter then index/max(1,enter)
      elseif index<leave then (index-enter)/max(1,leave-enter) else (index-leave)/max(1,enter));
    angle=startAngle+side*t*sweep;
    entryX=clearance*cos(startAngle);
    entryY=clearance*sin(startAngle);
    exitX=clearance*cos(startAngle+side*sweep);
    exitY=clearance*sin(startAngle+side*sweep);
    x=noEvent(if index<=enter then ax+t*(entryX-ax) elseif index<leave then clearance*cos(angle)
      else exitX+t*(bx-exitX));
    y=noEvent(if index<=enter then ay+t*(entryY-ay) elseif index<leave then clearance*sin(angle)
      else exitY+t*(by-exitY));
    along=noEvent(if index<=enter then t*first elseif index<leave then first+t*arc else first+arc+t*last);
    fraction=along/max(.001,distance);
    z=fromZ+fraction*(toZ-fromZ)-4*fraction*(1-fraction)*sag;
  end Knot;
  annotation(Documentation(info="<html>
<p>Locate the mast section at the sheet height before joining the two tangent legs.
<code>Arc</code> wraps the angular differences so the path can cross the angle boundary
without gaining a full turn.</p>
</html>"));
end SheetView;
