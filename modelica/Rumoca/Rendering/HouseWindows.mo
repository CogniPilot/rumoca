// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model HouseWindows "Usable levels and glazed openings in a traversable house"
  input Real width,depth,eaves,lift,clearHeight;
  output Real storeys,ground,upperFloor,upperHeight;

  model Pane "A glazed bay on a room wall, excluding both doors and the open entry window"
    input Real face,span,columns,index,storey,base,clearHeight;
    input Real door,doorWidth,entry,entryWidth,seed;
    output Real glazed,x,sill,width,height,red,green,blue,alpha,shade;
  protected
    Real pitch,distanceToDoor,doorCenter,tint;
  equation
    pitch=span/max(1,columns);
    x=pitch*(index+0.5);
    width=min(1.74,0.49*pitch);
    sill=base+min(0.94,0.28*clearHeight);
    height=min(1.57,0.50*clearHeight);
    doorCenter=noEvent(if face<0.5 then door else span-door);
    distanceToDoor=abs(x-doorCenter)-0.5*(doorWidth+width);
    glazed=noEvent(if min(x,span-x)-width/2<0.38 then 0
      elseif storey>0.5 then 1
      elseif face<0.5 and abs(x-entry)<0.5*(entryWidth+width)+0.3 then 0
      elseif (face<0.5 or abs(face-2)<0.5) and distanceToDoor<0.3 then 0
      else 1);
    // Seeded by bay and footprint, independent of visibility and tile order.
    tint=0.5+0.5*sin(seed*0.103+face*5.45+index*3.07+storey*7.83);
    red=0.33+0.19*tint;
    green=0.50+0.08*tint;
    blue=0.59-0.08*tint;
    alpha=0.16+0.145*tint;
    shade=0.5+0.5*cos(seed*0.031+face*2.58+index*1.31+storey*5.77);
  end Pane;

  model Dressing "Recessed sash, sill and pleated cotton at the inside jambs"
    input Real width,height,wall,shade,index,side;
    output Real count,material,x,y,z,w,h,red,green,blue;
  protected
    Real f,draw,pitch,level,palette;
  equation
    count=10;
    f=index-5;
    draw=noEvent(if shade<0.18 then 0 else min(0.46,0.10+0.34*shade));
    pitch=width*draw/6;
    level=0.74+0.18*cos(3.14159*f);
    palette=noEvent(if shade>0.63 then 1 else 0);
    material=noEvent(if index<2.5 then (if side<0 then 1 else 0)
      elseif index<4.5 then 1 elseif draw>0 then 2 else 0);
    x=noEvent(if index<2.5 then 0 elseif index<3.5 then side*(width/2-0.029)
      elseif index<4.5 then 0 else side*(width/2-(f+0.5)*pitch));
    y=noEvent(if index<4.5 then wall*0.45-0.004 else wall+0.054+0.021*cos(3.14159*f));
    z=noEvent(if index<1.5 then height/2 elseif index<2.5 then height*0.59
      elseif index<3.5 then height/2 elseif index<4.5 then height/2+side*(height/2-0.03)
      else height/2-0.04);
    w=noEvent(if index<1.5 then 0.036 elseif index<2.5 then width
      elseif index<3.5 then 0.058 elseif index<4.5 then width else pitch*1.06);
    h=noEvent(if index<1.5 then height elseif index<2.5 then 0.033
      elseif index<3.5 then height elseif index<4.5 then 0.06 else height+0.28);
    red=(0.83-0.44*palette)*level;
    green=(0.73-0.22*palette)*level;
    blue=(0.56-0.025*palette)*level;
  end Dressing;
equation
  storeys=noEvent(if eaves>=5.8 and width>=7.2 and depth>=7.2 then 2 else 1);
  ground=noEvent(if storeys>1 then min(clearHeight,(eaves-lift-0.26)/2) else clearHeight);
  upperFloor=noEvent(if storeys>1 then ground+0.16 else 0);
  upperHeight=noEvent(if storeys>1 then min(3.1,eaves-lift-upperFloor-0.10) else 0);
end HouseWindows;
