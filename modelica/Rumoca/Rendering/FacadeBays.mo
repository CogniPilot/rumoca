// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model FacadeBays "Roof relief, window spacing and shared door coordinates"
  input Real style,height,rise,span,corners,width,faceHeight;
  output Real roofRise,columns,floors,lobby,upperFloors,shopBays,pairs,mullions;
  output Real glassMargin,bandGap,doorOffset,thresholdDepth;
  model Mount "Sized equipment on an unobstructed roof triangle"
    input Real height,span,radius,rise,hip;
    output Real enabled,halfWidth,halfDepth,unitHeight,red,green,blue,inset;
  equation
    enabled = noEvent(if height >= 3 and
       ((rise <= 0 and span >= 12 and radius >= 1.6) or
        (rise > 0 and span <= 20 and radius >= 0.68 and hip < 1)) then 1 else 0);
    halfWidth = noEvent(if rise > 0 then 0.34 else 1.15);
    halfDepth = noEvent(if rise > 0 then 0.24 else 0.72);
    unitHeight = noEvent(if rise > 0 then 1.08 else 0.89);
    red = noEvent(if rise > 0 then 0.32 else 0.48);
    green = noEvent(if rise > 0 then 0.12 else 0.48);
    blue = noEvent(if rise > 0 then 0.07 else 0.45);
    inset = noEvent(if rise > 0 then -0.08 else -0.21);
  end Mount;
  model Detail "Nearest-first building detail in a mixed page"
    input Real distance,reach,rank,vertexBytes;
    output Real enabled;
  equation
    // Dense blocks and single high-rise facades can have very different vertex costs.
    enabled = noEvent(if reach>0 and distance<=reach and rank<48 and vertexBytes<5242880 then 1 else 0);
  end Detail;

  model Grid "Repeat coordinates on a distant facade, with a stable origin per wall"
    input Real east,north,style,columns,floors,pairs,mullions,upperFloors;
    output Real u0,v0,u1,v1;
  equation
    // Keep UV magnitudes bounded, so subpixel filtering stays accurate.
    u0=noEvent(floor(2*east))-256*noEvent(floor(east/128));
    v0=noEvent(floor(2*north))-256*noEvent(floor(north/128));
    u1=u0+noEvent(if style<1 then columns elseif style<2 then pairs else mullions);
    v1=v0+noEvent(if style<1 then floors else upperFloors+1);
  end Grid;

  model Front "Rank eligible walls by distance and obliqueness to the street"
    input Real width,height,outward,along;
    output Real eligible,score;
  equation
    eligible = noEvent(if width >= 2.4 and height >= 2.45 then 1 else 0);
    score = noEvent(if outward > 0 then sqrt(outward^2+along^2)+0.65*abs(along) else 1e12);
  end Front;
  model Details "Storefront shade, blade sign and parcel detailing"
    input Real style,width,lobby;
    input Real variant "Parcel hash modulo six";
    input Real paint "Palette index from zero to three";
    output Real canopy "0 door header, 1 cloth awning, 2 projecting slab";
    output Real blade,glassBottom,paintR,paintG,paintB,hip;
  protected
    Real parity;
  equation
    parity = variant - 2*noEvent(floor(variant/2));
    hip = noEvent(if variant < 0.5 or abs(variant-3) < 0.5 then 1 else 0);
    canopy = noEvent(if style < 1 or lobby < 3.55 or width < 5 then 0
      elseif style < 3 and parity < 0.5 then 1 else 2);
    blade = noEvent(if canopy > 0 and style < 3 and hip < 1 then 1 else 0);
    glassBottom = noEvent(if parity < 0.5 then 1.14 else 1.65);
    paintR = noEvent(if paint < 1 then 0.043 elseif paint < 2 then 0.18 elseif paint < 3 then 0.046 else 0.24);
    paintG = noEvent(if paint < 1 then 0.098 elseif paint < 2 then 0.041 elseif paint < 3 then 0.072 else 0.121);
    paintB = noEvent(if paint < 1 then 0.087 elseif paint < 2 then 0.029 elseif paint < 3 then 0.121 else 0.056);
  end Details;
protected
  Real relief;
equation
  relief = min(max(0,rise),max(0,height-1));
  roofRise = noEvent(if style > 0 or span < 2 or relief < 0.65 or
      ((span > 22 or corners > 32 or height > 18) and relief < span*0.085)
    then 0 else relief);
  columns = min(16,max(1,noEvent(floor(width/3.1))));
  floors = min(30,max(1,noEvent(floor(faceHeight/3.15+0.5))));
  upperFloors = min(32,max(0,noEvent(floor((faceHeight-3.8)/3.45+0.5))));
  lobby = noEvent(if upperFloors < 1 then faceHeight else min(4.35,max(2.9,faceHeight-2.7*upperFloors)));
  shopBays = min(24,max(1,noEvent(floor(width/3.85))));
  pairs = min(22,max(1,noEvent(floor(width/3.9+0.5))));
  glassMargin = noEvent(if style > 2 then 0.09 else 0.34);
  bandGap = noEvent(if style > 2 then 0.14 else 0.30);
  mullions = min(48,max(1,noEvent(floor((width-2*glassMargin)/1.65+0.5))));
  doorOffset = width/columns*(noEvent(floor(columns/2))+0.5);
  thresholdDepth = 0.62;
end FacadeBays;
