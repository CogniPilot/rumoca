// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model FacadeLayout "Regional architectural styles and linear facade colours"
  input Real urban "Regional prior for larger city centres";
  input Real area(unit="m2"),height(unit="m"),eaves(unit="m");
  input Real district,parcel "Stable street block and parcel bytes";
  input Real blockTint,variation "Shared and parcel-specific palette bytes";
  input Real program "Mapped activity: 0 unknown, 1 apartments, 2 storefronts, 3 cinemas or theatres";
  output Real style "0 house, 1 masonry, 2 ribbon glazing, 3 curtain wall";
  output Real wallR,wallG,wallB,trimR,trimG,trimB,glassR,glassG,glassB;

  model Storefront "Match a tenant to the nearest suitable wall or a street-facing entrance"
    input Real cinema,letters,wallLength,wallHeight,along,across,pointTenant;
    output Real eligible,score,center,width,height,base,projection;
  protected
    Real usable;
  equation
    usable = min(wallHeight-0.2,6);
    eligible = noEvent(if wallLength>=3.3+2.7*cinema and usable>3.3
      and (pointTenant>0.5 or across>=-1) then 1 else 0);
    width = min(wallLength-0.7, min(10+6*cinema, max(3.2,letters*(0.34+0.43*cinema))));
    height = min(0.92+0.85*cinema, min(usable-2.6, width*2.4/max(5,letters)));
    center = noEvent(if pointTenant>0.5 then min(wallLength-width/2-0.24,
      max(width/2+0.24,along)) else wallLength/2);
    score = abs(across)+abs(center-along)+1.65*max(0,letters*(0.31+0.45*cinema)-width);
    base = min(usable-height,3.12+0.64*cinema);
    projection = 0.41+1.49*cinema;
  end Storefront;

  model Marquee "Metal cabinet and trim, with a projecting canopy and lit ribs for cinemas"
    input Real cinema,width,height,projection,base,index;
    output Real count,x,y,z,dx,dy,dz,r,g,b,emission;
  protected
    Real side,bulbs;
  equation
    bulbs = max(2,noEvent(floor(width/0.37)));
    count = noEvent(if cinema>0.5 then 8+bulbs else 3);
    side = noEvent(if index-2*floor(index/2)<0.5 then 1 else -1);
    x = noEvent(if index<4.5 then 0 elseif index<8.5 then side*(width/2-0.09)
      else width*((index-8.5)/bulbs-0.5));
    y = noEvent(if index<1.5 then projection/2 elseif index<3.5 then projection
      elseif index<4.5 then projection*0.59 elseif index<6.5 then 0.21
      elseif index<8.5 then 0.43 else projection*1.17);
    z = noEvent(if index<1.5 then base+height/2 elseif index<3.5 then base+(side+1)*height/2
      elseif index<4.5 then base-0.23 elseif index<8.5 then (base+height)/2 else base-0.23);
    dx = noEvent(if index<3.5 then width elseif index<4.5 then width+0.32
      elseif index<6.5 then 0.43 elseif index<8.5 then 0.10 else 0.105);
    dy = noEvent(if index<1.5 then projection elseif index<3.5 then 0.075
      elseif index<4.5 then projection*1.18 elseif index<6.5 then 0.42 else 0.09);
    dz = noEvent(if index<1.5 then height elseif index<3.5 then 0.058
      elseif index<4.5 then 0.36 elseif index<8.5 then base+height else 0.105);
    emission = noEvent(if index>6.5 then 1 else 0);
    r = noEvent(if index<1.5 then 0.035 elseif index<3.5 then 0.75 elseif index<6.5 then 0.42 else 1);
    g = noEvent(if index<1.5 then 0.043 elseif index<3.5 then 0.46 elseif index<6.5 then 0.043 else 0.70);
    b = noEvent(if index<1.5 then 0.067 elseif index<3.5 then 0.18 elseif index<6.5 then 0.027 else 0.28);
  end Marquee;

  model Vestibule "Paired glass doors beneath the cinema canopy"
    input Real cinema,width,base,index;
    output Real count,x,y,z,dx,dy,dz,r,g,b,emission;
  protected
    Real pitch,slot,side;
  equation
    count = 20*cinema;
    pitch = (width-0.62)/8;
    slot = noEvent(if index<12.5 then index-5 else index-13);
    side = noEvent(if slot-2*floor(slot/2)<0.5 then 1 else -1);
    x = noEvent(if index<4.5 then 0 else (slot-3.5)*pitch+
      (if index>12.5 then side*(pitch/2-0.16) else 0));
    y = noEvent(if index<1.5 then 1.43 elseif index<2.5 then 0.134 elseif index<4.5 then 0.31
      elseif index<12.5 then 0.283 else 0.37);
    z = noEvent(if index<1.5 then -0.36 elseif index<2.5 then (base-0.38)/2
      elseif index<3.5 then base-0.47 elseif index<4.5 then 0.22
      elseif index<12.5 then (base-0.26)/2 else 1.14);
    dx = noEvent(if index<1.5 then width+0.23 elseif index<4.5 then width-0.55
      elseif index<12.5 then pitch-0.075 else 0.052);
    dy = noEvent(if index<1.5 then 2.86 elseif index<2.5 then 0.272 else 0.065);
    dz = noEvent(if index<1.5 then 0.74 elseif index<2.5 then base-0.38
      elseif index<4.5 then 0.16 elseif index<12.5 then base-1 else 0.63);
    emission = 0;
    r = noEvent(if index<1.5 then 0.48 elseif index<4.5 then 0.16 elseif index<12.5 then 0.042 else 0.89);
    g = noEvent(if index<1.5 then 0.46 elseif index<4.5 then 0.17 elseif index<12.5 then 0.13 else 0.64);
    b = noEvent(if index<1.5 then 0.43 elseif index<4.5 then 0.18 elseif index<12.5 then 0.20 else 0.32);
  end Vestibule;
protected
  Real era,houseSize,bandLimit,towerLimit,tint,key,shade;
  Real red,green,blue;
equation
  houseSize = noEvent(if urban > 0 then 240 else 320);
  bandLimit = noEvent(if urban > 0 then 103 else 150);
  towerLimit = noEvent(if urban > 0 then 133 else 180);
  era = noEvent(floor((2*district+parcel)/3));
  style = noEvent(if program>2.5 then 1
    elseif program>1.5 then (if height>20 then 3 else 2)
    elseif program>0.5 then (if height>24 then 2 else 1)
    elseif height < 10.5 and
      (area < houseSize or (area < 420 and height-eaves > 1.8)) then 0
    elseif (height >= 30 and era >= 92) or (height >= 13 and era > towerLimit) then 3
    elseif height >= 18 or era > bandLimit then 2 else 1);
  key = noEvent(if variation < 124 then blockTint else variation);
  tint = key - 4*noEvent(floor(key/4));
  shade = 0.86 + 0.28*variation/255;
  red = noEvent(if style < 1 then
      (if tint < 1 then 0.32 elseif tint < 2 then 0.41 elseif tint < 3 then 0.52 else 0.32)
    elseif style < 2 then
      (if tint < 1 then 0.24 elseif tint < 2 then 0.41 elseif tint < 3 then 0.49 else 0.24)
    elseif style < 3 then
      (if tint < 1 then 0.58 elseif tint < 2 then 0.41 elseif tint < 3 then 0.43 else 0.50)
    else (if tint < 1 then 0.13 elseif tint < 2 then 0.29 elseif tint < 3 then 0.21 else 0.14));
  green = noEvent(if style < 1 then
      (if tint < 1 then 0.115 elseif tint < 2 then 0.35 elseif tint < 3 then 0.48 else 0.33)
    elseif style < 2 then
      (if tint < 1 then 0.064 elseif tint < 2 then 0.17 elseif tint < 3 then 0.30 else 0.13)
    elseif style < 3 then
      (if tint < 1 then 0.51 elseif tint < 2 then 0.40 elseif tint < 3 then 0.47 else 0.41)
    else (if tint < 1 then 0.18 elseif tint < 2 then 0.33 elseif tint < 3 then 0.21 else 0.20));
  blue = noEvent(if style < 1 then
      (if tint < 1 then 0.072 elseif tint < 2 then 0.27 elseif tint < 3 then 0.40 else 0.31)
    elseif style < 2 then
      (if tint < 1 then 0.032 elseif tint < 2 then 0.09 elseif tint < 3 then 0.15 else 0.086)
    elseif style < 3 then
      (if tint < 1 then 0.39 elseif tint < 2 then 0.36 elseif tint < 3 then 0.50 else 0.31)
    else (if tint < 1 then 0.22 elseif tint < 2 then 0.34 elseif tint < 3 then 0.195 else 0.19));
  wallR = noEvent(if program>2.5 then 0.325 else red*shade);
  wallG = noEvent(if program>2.5 then 0.068 else green*shade);
  wallB = noEvent(if program>2.5 then 0.039 else blue*shade);
  trimR = noEvent(if style < 2 then 0.4+0.6*wallR elseif style < 3 then 0.37 else 0.09);
  trimG = noEvent(if style < 2 then 0.4+0.6*wallG elseif style < 3 then 0.39 else 0.12);
  trimB = noEvent(if style < 2 then 0.4+0.6*wallB elseif style < 3 then 0.4 else 0.15);
  glassR = noEvent(if style < 2 then 0.057 elseif style < 3 then 0.047 else 0.094);
  glassG = noEvent(if style < 2 then 0.082 elseif style < 3 then 0.085 else 0.183);
  glassB = noEvent(if style < 2 then 0.10 elseif style < 3 then 0.098 else 0.235);
end FacadeLayout;
