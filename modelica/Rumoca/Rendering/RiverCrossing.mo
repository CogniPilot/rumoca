// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package RiverCrossing "Surveyed river surface and pedestrian crossing"
  model Channel "Local longitudinal water grade and clearance above the terrain mesh"
    input Real north,datum,slope,ground;
    output Real surface,bed,red,green,blue,metallic,roughness;
    output Real currentEast,currentNorth,bend,shelter;
  equation
    surface = datum+slope*north;
    bed = min(ground,surface-0.18);
    red = 0.057;
    green = 0.112;
    blue = 0.101;
    metallic = 0.36;
    roughness = 0.21;
    // Nominal downstream transport, not a discharge measurement. A parabola
    // follows the bend from the north reach to the southwest reach. Channel
    // shelter suppresses open sea chop without stopping the surface drift.
    currentEast = -0.41;
    currentNorth = -0.83;
    bend = -0.00030;
    shelter = 0.96;
  end Channel;

  model Mapped "Fit a pedestrian deck to mapped abutments and sampled ground"
    input Real run,sharedPath,mappedWidth,startHeight,endHeight,bed;
    output Real halfWidth,bays,rise;
  equation
    halfWidth=noEvent(if mappedWidth>0 then max(1.6,min(14,mappedWidth/2))
      elseif sharedPath>0 then min(5.5,2+run*0.013) else min(3,1.6+run*0.006));
    bays=noEvent(12*max(1,min(16,floor(run/30+0.5))));
    rise=max(0.35,min(run*0.035,max(run*0.008,bed+min(5,run*0.03)-(startHeight+endHeight)/2)));
  end Mapped;

  model Station "Parabolic crown through two abutments and a surveyed midpoint"
    input Real west,northWest,east,northEast,zWest,zMiddle,zEast,station;
    output Real x,y,z,count;
  protected
    Real t;
  equation
    count = 96;
    t = station/count;
    x = west+(east-west)*t;
    y = northWest+(northEast-northWest)*t;
    z = (1-t)*zWest+t*zEast+4*t*(1-t)*(zMiddle-0.5*(zWest+zEast));
  end Station;

  model Member "Bridge framing in a station interval. Side zero denotes the deck centre."
    input Real index,station,count,side,span,halfWidth,top,water;
    output Real members,material,x,y,z,length,width,height,solid;
    output Real deckHeight,deckDepth "Continuous support from the walking surface to the slab underside";
  protected
    constant Real treadOffset=-0.012,treadDepth=0.040;
    Real i,foot;
    Real pier,light,frames;
    constant Real overhang=0.045 "Separate outer fascia from the slab and curb";
  equation
    members = 12;
    i = index;
    foot = water-2;
    frames = noEvent(max(1,min(12,floor(count/16+0.5))));
    pier = noEvent(abs(station-count/frames*floor(0.5+frames*station/count)));
    light = noEvent(abs(station-count/(2*frames)*floor(0.5+2*frames*station/count)));
    // Slab, walking surface, curb, rails, post, pier, crosshead, lamp and fascia.
    material = noEvent(if (i<1.5 and abs(side)>0.5) or (i>1.5 and abs(side)<0.5)
        or (i>6.5 and i<8.5 and pier>0.5) or (i>8.5 and i<11.5 and light>0.5) then 0
      elseif i<1.5 then 1 elseif i<2.5 then 2 elseif i<3.5 then 3
      elseif i<6.5 then 4 elseif i<8.5 then 1 elseif i<9.5 then 4
      elseif i<10.5 then 5 elseif i<11.5 then 4 else 3);
    x = noEvent(if i<5.5 or i>11.5 then 0 else -span/2);
    y = side*noEvent(if i<1.5 then 0 elseif i<2.5 then 0.43*halfWidth
      elseif i<3.5 then 0.93*halfWidth+overhang/2 elseif i<6.5 then halfWidth-0.18
      elseif i<7.5 then 0.57*halfWidth elseif i<8.5 then 0.5*halfWidth
      elseif i<11.5 then halfWidth-1.06 else halfWidth-0.12+2*overhang);
    z = noEvent(if i<1.5 then -0.62 elseif i<2.5 then treadOffset elseif i<3.5 then 0.060
      elseif i<4.5 then 1.13 elseif i<5.5 then 0.62 elseif i<6.5 then 0.62
      elseif i<7.5 then (foot-top-1.75)/2 elseif i<8.5 then -1.52
      elseif i<9.5 then 1.88 elseif i<10.5 then 3.83 elseif i<11.5 then 4.12 else -0.23);
    length = noEvent(if i<5.5 or i>11.5 then span elseif i<6.5 then 0.16
      elseif i<7.5 then 2.90 elseif i<8.5 then 3.65 elseif i<9.5 then 0.105
      elseif i<10.5 then 0.31 else 0.49);
    width = noEvent(if i<1.5 then 2*halfWidth elseif i<2.5 then 0.86*halfWidth
      elseif i<3.5 then 0.14*halfWidth+overhang elseif i<4.5 then 0.16 elseif i<5.5 then 0.085
      elseif i<6.5 then 0.13 elseif i<7.5 then min(3.40,halfWidth*0.8) elseif i<8.5 then halfWidth
      elseif i<11.5 then length else 0.24);
    height = noEvent(if i<1.5 then 1.18 elseif i<2.5 then treadDepth elseif i<3.5 then 0.19
      elseif i<4.5 then 0.105 elseif i<5.5 then 0.082 elseif i<6.5 then 1.02
      elseif i<7.5 then max(0.01,top-1.75-foot) elseif i<8.5 then 0.84
      elseif i<9.5 then 3.54 elseif i<10.5 then 0.57 elseif i<11.5 then 0.11 else 0.31);
    solid = noEvent(if i<1.5 or (i>=3.5 and i<10.5) then 1 else 0);
    deckHeight = top+treadOffset+treadDepth/2;
    deckDepth = noEvent(if i<1.5 and material>0 then deckHeight-(top+z-height/2) else 0);
  end Member;
  annotation(Documentation(info="<html>
<p><code>Channel</code> sets the water height to the datum plus slope times the north
coordinate. It keeps the bed at least 0.18 m below that surface even where the terrain sample
is higher.</p>
</html>"));
end RiverCrossing;
