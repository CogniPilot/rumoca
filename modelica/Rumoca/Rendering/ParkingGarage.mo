// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package ParkingGarage "Open parking structures with a continuous circulation aisle"
  model Fit "Minimum footprint for a two-way ramp, return aisle and full turns"
    input Real length,span,height;
    output Real enabled;
  equation
    enabled=noEvent(if length>=48 and span>=26 and height>=5.9 then 1 else 0);
  end Fit;

  model Mapped "Open parking building with a surveyed height, storey count or inferred clearance"
    input Real length,span,measured,storeys,lowest,highest,street;
    output Real height,floorLevel,road;
  protected
    Real inferred;
  equation
    inferred=max(3,min(8,noEvent(floor(2+sqrt(length*span)/16))));
    height=noEvent(if measured>0 then measured elseif storeys>0 then 3.1*storeys else 3.1*inferred);
    floorLevel=max(lowest,highest)+0.23;
    road=street-floorLevel+0.04;
  end Mapped;

  model ContactSlab "Approximate grade for hosts accepting only upright collision boxes"
    input Real length,thickness,grade,index;
    output Real count,station,rise,run,depth;
  equation
    count=max(1,noEvent(ceil(abs(length*grade)/0.15)));
    run=length/count;
    station=(index-0.5)*run-length/2;
    rise=grade*station-thickness/2;
    depth=thickness+abs(run*grade);
  end ContactSlab;

  model Training "Deterministic synthetic observations of deck clearances and roof heights"
    input Real index;
    output Real count,height,target,rate;
  protected
    Real q;
  equation
    count=3600;
    target=2+index-10*noEvent(floor(index/10));
    q=0.61803398875*index;
    height=target*(2.96+0.45*(q-noEvent(floor(q))))+0.15*sin(5.23*index);
    rate=0.04/(1+index/count);
  end Training;

  model Estimate "Hidden tanh units and a linear readout fitted to deck counts"
    input Real height,target,rate,a,b,c,d,e,f,k;
    output Real prediction,nextA,nextB,nextC,nextD,nextE,nextF,nextK;
  protected
    Real x,u,v,step;
  equation
    x=(height-20)/16;
    u=tanh((0.48+a)*x+b);
    v=tanh((0.38+c)*x+d+0.48);
    prediction=6+5*(k+e*u+f*v);
    step=rate*(target-prediction)/5;
    nextA=a+step*e*(1-u*u)*x;
    nextB=b+step*e*(1-u*u);
    nextC=c+step*f*(1-v*v)*x;
    nextD=d+step*f*(1-v*v);
    nextE=e+step*u;
    nextF=f+step*v;
    nextK=k+step;
  end Estimate;

  model Plan "Fit the estimated level count to headroom and the available ramp length"
    input Real length,span,height,prediction;
    output Real levels,pitch,turn,entry,run,bays,entryLength,entryWidth;
  equation
    // Two flat turning aprons connect a rising lane to a level return aisle.
    turn=11.6;
    entry=span/2-6;
    run=length-2*turn;
    levels=max(2,min(noEvent(floor(height/2.90)),max(noEvent(ceil(height/3.8)),noEvent(floor(prediction+0.5)))));
    pitch=height/levels;
    bays=noEvent(floor(run/2.74));
    entryLength=9;
    entryWidth=7.4;
  end Plan;

  model Section "Shared dimensions of the slab, ramp opening and parapets"
    output Real slab,halfRamp,parapet,parapetHeight;
  equation
    slab=0.20;
    halfRamp=3.20;
    parapet=0.26;
    parapetHeight=1.06;
  end Section;

  model Deck "Planar floor slabs, inclined drive lane, and the entrance from street grade"
    input Real length,span,levels,pitch,turn,entry,run,entryLength,entryWidth;
    input Real storey,index,road;
    output Real count,active,x,y,z,dx,dy,dz,grade;
  protected
    Section section;
    Real low,high,base;
  equation
    count=6;
    low=entry-section.halfRamp;
    high=entry+section.halfRamp;
    base=pitch*storey;
    active=noEvent(if index<4.5 then 1 elseif index<5.5 then (if storey<levels then 1 else 0)
      elseif storey<0.5 then 1 else 0);
    x=noEvent(if index<1.5 then turn/2 elseif index<2.5 then length-turn/2
      elseif index<5.5 then length/2 else -entryLength/2);
    y=noEvent(if index<2.5 then span/2 elseif index<3.5 then low/2
      elseif index<4.5 then (span+high)/2 else entry);
    z=noEvent(if index<4.5 then base elseif index<5.5 then base+pitch/2 else road/2);
    dx=noEvent(if index<2.5 then turn elseif index<5.5 then run else entryLength);
    dy=noEvent(if index<2.5 then span elseif index<3.5 then low
      elseif index<4.5 then span-high elseif index<5.5 then high-low else entryWidth);
    dz=section.slab;
    grade=noEvent(if index<4.5 then 0 elseif index<5.5 then pitch/run else -road/entryLength);
  end Deck;

  model Edge "Spandrels, wheel guards, parapets and the open street entrance"
    input Real length,span,pitch,entry,run,storey,index;
    output Real count,x,y,z,dx,dy,dz,material;
  protected
    Section section;
    Real start,stop,guard;
  equation
    count=7;
    // Only the end walls occupy the corners. Seat every wall on its slab
    // and set the level guards back from the exposed edge of the opening.
    guard=section.halfRamp+0.04+0.22/2;
    start=noEvent(if storey<0.5 then entry-3.72 else entry);
    stop=noEvent(if storey<0.5 then entry+3.72 else entry);
    x=noEvent(if index<2.5 or index>5.5 then length/2 elseif index<3.5 then length-section.parapet/2
      else section.parapet/2);
    y=noEvent(if index<1.5 then section.parapet/2 elseif index<2.5 then span-section.parapet/2 elseif index<3.5 then span/2
      elseif index<4.5 then start/2 elseif index<5.5 then (stop+span)/2
      elseif index<6.5 then entry-guard else entry+guard);
    dx=noEvent(if index<2.5 then length-2*section.parapet elseif index<5.5 then section.parapet else run);
    dy=noEvent(if index<2.5 then section.parapet elseif index<3.5 then span elseif index<4.5 then start
      elseif index<5.5 then span-stop else 0.22);
    dz=noEvent(if index>5.5 then 0.92 else section.parapetHeight);
    z=pitch*storey+dz/2;
    material=noEvent(if index>5.5 then 2 else 1);
  end Edge;

  model Bay "Vertical supports, amber protection bands, stalls and ramp edge beams"
    input Real length,span,levels,pitch,turn,entry,run,bays,storey,station,side,index;
    output Real count,material,solid,x,y,z,dx,dy,dz,grade;
  protected
    Section section;
    Real base,step,wall,strip,ramp,up,post,top;
  equation
    count=8;
    step=run/bays;
    base=pitch*storey;
    wall=span/2+side*(span/2-0.29);
    strip=span/2+side*(span/2-2.91);
    // The sloped guard sits on the ramp, leaving 6.04 m between guards.
    // The supporting posts straddle the seam behind the driving face.
    ramp=entry+side*section.halfRamp;
    top=noEvent(if storey>=levels then 1 else 0);
    post=noEvent(if station-3*floor(station/3)<0.5 or station>=bays then 1 else 0);
    x=turn+step*noEvent(if index<4.5 then station else station+0.5);
    y=noEvent(if index<2.5 then wall elseif index<3.5 then strip elseif index<4.5 then ramp+side*0.14
      elseif index<5.5 then ramp-side*(dy/2+0.02) elseif index<6.5 then span/2+side*(span/2-5.4)
      elseif index<7.5 then wall else entry+side*2.88);
    up=base+pitch*(x-turn)/run;
    grade=noEvent(if abs(index-5)<0.5 or index>7.5 then pitch/run else 0);
    material=noEvent(if index<2.5 then (if top>0 or post<0.5 then 0 elseif index<1.5 then 1 else 3)
      elseif index<3.5 then (if span>=30 then 4 else 0)
      elseif index<4.5 then (if top<0.5 and post>0 then 2 else 0)
      elseif station>=bays then 0 elseif index<5.5 then (if top<0.5 then 2 else 0)
      elseif index<6.5 then (if span>=30 then 4 else 0)
      elseif index<7.5 then 2 elseif top<0.5 then 3 else 0);
    solid=noEvent(if index<1.5 or (index>3.5 and index<5.5) then 1 else 0);
    z=noEvent(if index<1.5 or abs(index-4)<0.5 then base+dz/2 elseif index<2.5 then base+1.26
      elseif abs(index-5)<0.5 then up+dz/2 elseif abs(index-7)<0.5 then base+section.parapetHeight+dz/2
      elseif index>7.5 then up+0.012 else base+0.012);
    dx=noEvent(if index<1.5 then 0.54 elseif index<2.5 then 0.56 elseif index<3.5 then 0.10
      elseif index<4.5 then 0.23 else step);
    dy=noEvent(if index<1.5 then 0.55 elseif index<2.5 then 0.57 elseif index<3.5 then 4.97
      elseif index<4.5 then 0.36 elseif index<5.5 then 0.16 elseif index<6.5 then 0.10
      elseif index<7.5 then 0.52 else 0.13);
    dz=noEvent(if index<1.5 or abs(index-4)<0.5 then pitch-section.slab elseif index<2.5 then 0.32
      elseif abs(index-5)<0.5 then 0.85 elseif abs(index-7)<0.5 then 0.13 else 0.016);
  end Bay;

  model EndFrame "Bearing line at each turning apron with a clear portal into the two-way lane"
    input Real length,span,pitch,turn,entry,entryWidth,storey,side,index;
    output Real count,material,solid,x,y,z,dx,dy,dz;
  protected
    Section section;
    Real inset,opening,left,right,nLeft,nRight,base,ceiling,k,band,beam,endX;
  equation
    inset=0.32;
    opening=entryWidth/2+0.35;
    left=entry-opening-inset;
    right=span-inset-entry-opening;
    nLeft=noEvent(ceil(left/8));
    nRight=noEvent(ceil(right/8));
    // A beam, two columns halfway along the turn and two rows on the
    // short facade. The jambs continue through every storey to the roof.
    count=1+2*(4+nLeft+nRight);
    beam=noEvent(if index<1.5 then 1 else 0);
    k=noEvent(floor((index-2)/2));
    band=noEvent(if beam>0 then 0 else index-2-2*k);
    base=storey*pitch;
    ceiling=pitch-section.slab;
    endX=noEvent(if side<0 then inset else length-inset);
    x=noEvent(if beam>0 or k>=2 then endX elseif side<0 then turn/2 else length-turn/2);
    y=noEvent(if beam>0 then span/2 elseif k<0.5 then inset elseif k<1.5 then span-inset
      elseif k<=nLeft+2 then inset+left*(k-2)/nLeft
      else entry+opening+right*(k-3-nLeft)/nRight);
    material=noEvent(if band>0 then 3 else 1);
    solid=1-band;
    dx=noEvent(if beam>0 then 0.50 elseif band>0 then 0.56 else 0.54);
    dy=noEvent(if beam>0 then span-0.08 else dx);
    dz=noEvent(if beam>0 then 0.26 elseif band>0 then 0.32 else ceiling);
    z=base+noEvent(if beam>0 then ceiling-dz/2 elseif band>0 then 1.26 else ceiling/2);
  end EndFrame;

  model Fixture "Ceiling-mounted strips and opposing traffic lanes on the shared ramp and return aisle"
    input Real entry,turn,run,levels,storey,pitch,side,index;
    output Real count,material,x,y,z,dx,dy,dz,grade,angle,radius,candela;
  protected
    Section section;
    Real light,center,available,covered,n,axis,direction,wing,offset;
  equation
    count=14;
    light=noEvent(if index<5.5 then 1 else 0);
    center=noEvent(if index>13.5 then 1 else 0);
    // The last climb ends on the open roof. The return aisle beside it
    // remains covered one storey longer than the inclined aisle.
    available=noEvent(if side>0 then levels else levels+1);
    covered=noEvent(if storey+1<available then 1 else 0);
    material=noEvent(if storey>=available then 0 elseif light>0 then 5*covered else 3);
    offset=min(0.25,6/run);
    n=noEvent(if light>0 then index/6 elseif center>0 then 0.5
      elseif index<7.5 or (index>9.5 and index<11.5) then offset else 1-offset);
    axis=noEvent(if side>0 then entry else entry+12);
    direction=noEvent(if index<9.5 then 1 else -1);
    wing=noEvent(if index-2*floor(index/2)<0.5 then -1 else 1);
    x=turn+run*n;
    y=axis+noEvent(if light>0 or center>0 then 0 else -1.5*direction+0.55*wing);
    grade=noEvent(if side>0 then pitch/run else 0);
    z=storey*pitch+grade*(x-turn)+noEvent(if light>0 then pitch-section.slab-dz/2+0.002 else 0.007);
    dx=noEvent(if light>0 then 0.24 elseif center>0 then run else 1.35);
    dy=noEvent(if light>0 then 2.2 elseif center>0 then 0.11 else 0.18);
    dz=noEvent(if light>0 then 0.12 else 0.016);
    angle=noEvent(if light>0 or center>0 then 0 else -wing*direction*0.80);
    radius=7.6*light*covered;
    candela=16*light*covered;
  end Fixture;

  model Exposure "Sky visibility beneath decks, with daylight from open edges and the upper ramp mouth"
    input Real length,span,turn,entry,rise,x,y,z,nz;
    output Real sky;
  protected
    Real edge,openAir,opening,roof;
  equation
    edge=max(0,min(min(x,length-x),min(y,span-y)));
    openAir=1/(1+(edge/2.9)^2);
    opening=max(0,min(1,(z-rise+2.5)/2.5))*max(0,min(1,(3.5-abs(y-entry))/0.6))
        *max(0,min(1,(x-turn)/2))*max(0,min(1,(length-turn-x)/2));
    roof=noEvent(if z>=rise-0.04 and nz>=-0.01 then 1 elseif x<=0 and nz>0 then 1 else 0);
    sky=max(roof,min(1,0.066+(0.54+0.16*nz)*openAir+0.48*opening));
  end Exposure;

  model Material
    input Real id;
    output Real red,green,blue;
  equation
    red=noEvent(if id<1.5 then 0.48 elseif id<2.5 then 0.15 elseif id<3.5 then 1 else 0.92);
    green=noEvent(if id<1.5 then 0.46 elseif id<2.5 then 0.16 elseif id<3.5 then 0.56 else 0.92);
    blue=noEvent(if id<1.5 then 0.42 elseif id<2.5 then 0.17 elseif id<3.5 then 0.025 else 0.86);
  end Material;

  model Footing "Clear the aisle and recess bare earth beneath the concrete"
    input Real x,y,length,span,entry,entryLength,entryWidth,road,terrain,pad;
    output Real occupied,ground;
  protected
    Real inside,approach;
  equation
    inside=noEvent(if x>=-pad and x<=length+pad and y>=-pad and y<=span+pad then 1 else 0);
    approach=noEvent(if x>=-entryLength-pad and x<=0 and abs(y-entry)<=entryWidth/2+pad then 1 else 0);
    occupied=max(inside,approach);
    ground=noEvent(if approach>0 then min(terrain,-x*road/entryLength-0.12)
      elseif inside>0 then min(terrain,-0.12) else terrain);
  end Footing;
  annotation(Documentation(info="<html>
<p><code>Fit</code> enables an open structure only when length reaches 48 m, span reaches 26 m
and height reaches 5.9 m. The inferred level count is limited to three through eight.</p>
</html>"));
end ParkingGarage;
