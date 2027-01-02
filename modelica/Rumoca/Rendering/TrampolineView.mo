// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package TrampolineView "Hobie catamaran cloth, lacing and sheet contact at display resolution"
  import Deck=Rumoca.Marine.Sailing.Trampoline;
  constant Real pi=atan2(0,-1);
  constant Real edge=.996,seam=.040;

  model Weave "One open-weave texel, including raised yarns and the gap between threads"
    input Real x,y;
    output Real red,green,blue,alpha,bump;
  protected
    constant Real period=8;
    Real i,j,warp,weft,top,raised;
  equation
    i=noEvent(floor(x/period));
    j=noEvent(floor(y/period));
    warp=max(0,min(1,2.35+.68-abs(x+.5-period*i-period/2)));
    weft=max(0,min(1,2.10+.68-abs(y+.5-period*j-period/2)));
    top=noEvent(i+j-2*floor((i+j)/2));
    raised=noEvent(if top>0 then max(.73*weft,warp) else max(.73*warp,weft));
    red=39+10*raised+2*noEvent(if top>0 then warp else -weft);
    green=red+1;
    blue=red+4;
    alpha=247*(warp+weft-warp*weft);
    bump=128+37*raised;
  end Weave;

  model Traveler "The forward extrusion and its raised track share a plan-view sweep"
    input Real y;
    output Real x,z,crown;
  equation
    crown=max(0,1-(y/1.02)^2);
    x=.405+.035*crown;
    z=.477+.033*crown;
  end Traveler;

  model Cloth "Aft hem to the bowed forebeam, with the centre seam and rail edges in tension"
    input Real u,y;
    output Real x,z;
  protected
    Traveler seat(y=y);
    Real span,aft,sag;
  equation
    span=(abs(y)-seam)/(edge-seam);
    aft=.414+(.387-.414)*span^2;
    sag=.024*sin(pi*u)*sin(pi*span);
    x=-1.225+(seat.x-.049+1.225)*u;
    z=aft+u^3*(.379+.068*seat.crown-aft)-sag;
  end Cloth;

  model Panel "A cloth panel with optional side and end hems, indexed outward by sign"
    input Real u,v,side,sideHem,endHem;
    output Real x,y,z,s,t;
  protected
    Real lo,hi,along;
    Cloth cloth(u=along,y=y);
  equation
    lo=noEvent(if side>0 then seam else -edge);
    hi=noEvent(if side>0 then edge else -seam);
    along=noEvent(if endHem<0 then .024*u elseif endHem>0 then 1-.024*u else u);
    y=noEvent(if sideHem<0 then lo+.035*v elseif sideHem>0 then hi-.035*v else lo+(hi-lo)*v);
    x=cloth.x;
    z=cloth.z+noEvent(if abs(sideHem)>0 then .0015 elseif abs(endHem)>0 then .0016 else 0);
    s=19*u;
    t=9*v;
  end Panel;

  model ToeStrap "Raised webbing under the sailor's feet"
    input Real u,v,side;
    output Real x,y,z;
  protected
    Cloth cloth(u=.035+.93*u,y=y);
  equation
    y=side*.40+(v-.5)*.058;
    x=cloth.x;
    z=cloth.z+.007+.039*sin(pi*u);
  end ToeStrap;

  model AftStrip "Grommet strip on the back crossbar"
    input Real u,v;
    output Real x,y,z,s,t;
  protected
    Traveler seat(y=y);
  equation
    x=-1.414+.106*u;
    y=edge*(2*v-1);
    z=.375+.035*seat.crown+.024-.013*u;
    s=1.25*u;
    t=19*v;
  end AftStrip;

  model Eye "The aft eyelets alternate between the strip and the main sheet"
    input Real side,index,row "Row 0 is the seam, 1 the aft strip and 2 the aft hem";
    output Real x,y,z;
  protected
    Real u;
    Cloth cloth(u=u,y=y);
    AftStrip strip(u=.85,v=.5*(1+y/edge));
  equation
    u=noEvent(if row<.5 then .022+.95*index/15 else .011);
    y=side*noEvent(if row<.5 then seam+.014 else (if row<1.5 then .069 else .115)+index*.092);
    x=noEvent(if abs(row-1)<.5 then strip.x else cloth.x);
    z=.004+noEvent(if abs(row-1)<.5 then strip.z else cloth.z);
  end Eye;

  model SheetLimits "Support and relaxation parameters for a displayed fall"
    input Real radius;
    output Real ceiling,panels,passes,tolerance;
  equation
    ceiling=Deck.deckHeight[3]+radius;
    panels=5;
    passes=16;
    tolerance=.00001;
  end SheetLimits;

  model Support "The same five contact patches used by Sailboat.sheetDeckContact"
    input Real patch;
    output Real west,east,south,north,top;
  equation
    west=noEvent(if patch<1.5 then Deck.eastBounds[1] elseif patch<2.5 then Deck.eastBounds[3]
      elseif patch<3.5 then Deck.eastBounds[5] else Deck.eastBounds[7]);
    east=noEvent(if patch<1.5 then Deck.eastBounds[2] elseif patch<2.5 then Deck.eastBounds[4]
      elseif patch<3.5 then Deck.eastBounds[6] else Deck.eastBounds[8]);
    south=noEvent(if patch<1.5 then Deck.northBounds[1] elseif abs(patch-4)<.5 then Deck.northBounds[5]
      else Deck.northBounds[3]);
    north=noEvent(if patch<1.5 then Deck.northBounds[2] elseif patch>4.5 then Deck.northBounds[6]
      else Deck.northBounds[4]);
    top=noEvent(if patch<1.5 then Deck.deckHeight[1] elseif patch<2.5 then Deck.deckHeight[2]
      elseif patch<3.5 then Deck.deckHeight[3] elseif patch<4.5 then Deck.deckHeight[4] else Deck.deckHeight[5]);
  end Support;

  model Weight "Parabolic displacement with both fairleads fixed"
    input Real index,last;
    output Real amount;
  equation
    amount=4*index*(last-index)/(last*last);
  end Weight;

  model EdgeContact "Minimum upward correction at one crossing without displacing pinned ends"
    input Real t,firstZ,lastZ,index,last,level,contact,parabolic;
    output Real a,b,lift;
  protected
    Weight wa(index=index,last=last);
    Weight wb(index=index+1,last=last);
    Real left,right,delta,weight,correction;
  equation
    left=noEvent(if index<.5 then 0 else 1-t);
    right=noEvent(if index>last-1.5 then 0 else t);
    delta=noEvent(if contact>0 then max(0,level-firstZ*(1-t)-lastZ*t) else 0);
    weight=noEvent(if parabolic>0 then (1-t)*wa.amount+t*wb.amount else left^2+right^2);
    correction=noEvent(if weight>1e-6 then delta/max(weight,1e-6) else 0);
    lift=noEvent(if parabolic>0 then correction else 0);
    a=firstZ+left*(correction-lift);
    b=lastZ+right*(correction-lift);
  end EdgeContact;

  model SpanContact "Clip one straight mesh segment to a support and resolve both edge crossings"
    input Real ax,ay,az,bx,by,bz,index,last,radius,parabolic,west,east,south,north,top;
    output Real a,b,lift;
  protected
    Real dx,dy,invX,invY,x0,x1,y0,y1,first,finish,contact;
    EdgeContact enter(t=first,firstZ=az,lastZ=bz,index=index,last=last,level=top+radius,
      contact=contact,parabolic=parabolic);
    EdgeContact leave(t=finish,firstZ=enter.a,lastZ=enter.b,index=index,last=last,level=top+radius,
      contact=contact,parabolic=parabolic);
  equation
    dx=bx-ax;
    dy=by-ay;
    invX=noEvent(if abs(dx)>0 then 1/dx else 0);
    invY=noEvent(if abs(dy)>0 then 1/dy else 0);
    x0=(west-ax)*invX;
    x1=noEvent(if abs(dx)>0 then (east-ax)*invX else 1);
    y0=(south-ay)*invY;
    y1=noEvent(if abs(dy)>0 then (north-ay)*invY else 1);
    first=max(0,max(min(x0,x1),min(y0,y1)));
    finish=min(1,min(max(x0,x1),max(y0,y1)));
    contact=noEvent(if first>finish or max(ax,bx)<west or min(ax,bx)>east or
      max(ay,by)<south or min(ay,by)>north then 0 else 1);
    a=leave.a;
    b=leave.b;
    lift=max(enter.lift,leave.lift);
  end SpanContact;

  model Settle "Remove a suspended hump relative to the two adjacent horizontal spans"
    input Real ax,ay,az,x,y,z,bx,by,bz;
    output Real height,drop;
  protected
    Real left,right,level;
  equation
    left=sqrt((x-ax)^2+(y-ay)^2);
    right=sqrt((bx-x)^2+(by-y)^2);
    level=(right*az+left*bz)/max(1e-6,left+right);
    drop=noEvent(if left+right<1e-6 then 0 else .85*max(0,z-level));
    height=z-drop;
  end Settle;

  model SheetWindow "Sample the solver path with a parabola for a single free midpoint"
    input Real index,rings,knots,main;
    output Real u,low,prior,after,fraction,parabolic;
  protected
    Real sampleIndex;
  equation
    u=index/(rings-1);
    sampleIndex=(knots-1)*index/(rings-1);
    low=noEvent(min(knots-2,floor(sampleIndex)));
    prior=max(0,low-1);
    after=min(knots-1,low+2);
    fraction=sampleIndex-low;
    parabolic=noEvent(if main>0 and abs(knots-3)<.5 then 1 else 0);
  end SheetWindow;

  model SheetCoordinate "Shape-preserving Hermite interpolation between the actual sheave rims"
    input Real start,finish,endOffset,last,low,u,fraction,parabolic,prior,left,right,after,mid;
    output Real value;
  protected
    Real slope,a,b,d0,d1,d2,m0,m1,bow;
  equation
    slope=(finish-endOffset-start)/last;
    a=noEvent(if low<.5 then start else start+left+low*slope);
    b=noEvent(if low>last-1.5 then finish else start+right+(low+1)*slope);
    d0=noEvent(if low<1.5 then a-start else a-(start+prior+(low-1)*slope));
    d1=b-a;
    d2=noEvent(if low>last-2.5 then finish-b else start+after+(low+2)*slope-b);
    m0=noEvent(if low<.5 then d1 elseif d0*d1>0 then 2*d0*d1/(d0+d1) else 0);
    m1=noEvent(if low>last-1.5 then d1 elseif d1*d2>0 then 2*d1*d2/(d1+d2) else 0);
    bow=mid-.5*endOffset;
    value=noEvent(if parabolic>0 then (1-u)*start+u*finish+4*u*(1-u)*bow
      else a+fraction*d1+fraction*(1-fraction)*((1-fraction)*(m0-d1)-fraction*(m1-d1)));
  end SheetCoordinate;

  model TailPoint "Cubic loose end with tangent control and zero-slope lift over the coil"
    input Real index,last,span,lift;
    output Real startWeight,endWeight,startLead,endLead,rise;
  protected
    Real u,v,reach;
  equation
    u=(1-cos(pi*index/last))/2;
    v=1-u;
    reach=min(.09,span*.30);
    startWeight=v*v*(v+3*u);
    endWeight=u*u*(u+3*v);
    startLead=3*v*v*u*reach;
    endLead=-3*v*u*u*reach;
    rise=16*lift*u*u*v*v;
  end TailPoint;
  annotation(Documentation(info="<html>
<p>For a view of the catamaran deck, <code>Weave</code> resolves openings in the cloth and
<code>Traveler</code> locates the raised hardware. Use the sailing plant for the physical
loading of the sheet.</p>
</html>"));
end TrampolineView;
