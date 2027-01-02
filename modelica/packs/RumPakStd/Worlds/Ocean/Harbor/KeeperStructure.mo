// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
package KeeperStructure "Contact skins of the keeper's house, gallery, porch and roof"
  import K=RumPakStd.Worlds.Ocean.Harbor.KeeperHouse;

  model Plate "Shared corners of the attic, first floor and pitched roof panels"
    input Real west,east,back,north,deck,level,index;
    output Real x0,x1,y0,y1,z0,z1,thickness;
  protected
    K.Slab slab(depth=north-back,level=level,index=index);
    Real cx,ridge,peak;
  equation
    cx=(west+east)/2;
    ridge=(back+north)/2;
    x0=cx+slab.west;
    x1=cx+slab.east;
    y0=back+slab.south;
    y1=back+slab.north;
    peak=K.ridge+.075*sqrt(1+K.pitch^2);
    z0=deck+noEvent(if level<.5 then K.upper elseif level<1.5 then K.loft else peak-K.pitch*abs(y0-ridge));
    z1=noEvent(if level<1.5 then z0 else deck+(peak-K.pitch*abs(y1-ridge)));
    thickness=noEvent(if level>.5 and level<1.5 then .16 else .18);
  end Plate;

  model Flight "Main stairs climb north, attic stairs climb east"
    input Real west,east,back,north,deck,level;
    output Real x0,x1,y0,y1,z00,z10,z01,z11,thickness;
  protected
    Real cx,ridge;
  equation
    cx=(west+east)/2;
    ridge=(back+north)/2;
    x0=noEvent(if level<.5 then cx+K.stairX-K.halfRun else cx+K.loftStart);
    x1=noEvent(if level<.5 then cx+K.stairX+K.halfRun else cx+K.loftEnd);
    y0=noEvent(if level<.5 then back+K.first else ridge-K.loftHalf);
    y1=noEvent(if level<.5 then back+K.last else ridge+K.loftHalf);
    z00=noEvent(if level<.5 then deck else deck+K.upper);
    z10=noEvent(if level<.5 then deck else deck+K.loft);
    z01=deck+K.upper;
    z11=noEvent(if level<.5 then deck+K.upper else deck+K.loft);
    thickness=.17;
  end Flight;

  model Shell "Foundation, porch roof, dormer and link to the tower"
    input Real west,east,back,north,deck,front,footing,tx,ty,index;
    output Real x0,x1,y0,y1,z0,z1,thickness;
  protected
    Real cx;
  equation
    cx=(west+east)/2;
    x0=noEvent(if index<.5 then west-.2 elseif index<1.5 then west-.38 elseif index<2.5 then cx-1 else tx+2);
    x1=noEvent(if index<.5 then east+.2 elseif index<1.5 then east+.38 elseif index<2.5 then cx+1 else west);
    y0=noEvent(if index<.5 then front elseif index<1.5 then back-2.04 elseif index<2.5 then back-.25 else ty-1);
    y1=noEvent(if index<.5 then north+.17 elseif index<1.5 then back elseif index<2.5 then (back+north)/2 else ty+1);
    z0=deck+noEvent(if index<.5 then 0 elseif index<1.5 then 2.77 elseif index<2.5 then 7.26 else 2.75);
    z1=deck+noEvent(if index<.5 then 0 elseif index<1.5 then 3.21 elseif index<2.5 then 7.99 else 2.75);
    thickness=noEvent(if index<.5 then deck-footing elseif index<1.5 then .18 elseif index<2.5 then 1.65 else .36);
  end Shell;

  model Upright "Chimney footprint follows the fireplace axis, piers follow the porch survey"
    input Real west,east,back,deck,isPost,x,y,angle;
    output Real x0,x1,y0,y1,z0,z1,thickness;
  protected
    Real cx,cy,w,d;
  equation
    cx=(west+east)/2+x;
    cy=noEvent(if isPost>.5 then back-1.52 else back+y);
    w=noEvent(if isPost>.5 then .08 elseif angle<.5 then K.stackWidth/2 else K.stackDepth/2);
    d=noEvent(if isPost>.5 then .08 elseif angle<.5 then K.stackDepth/2 else K.stackWidth/2);
    x0=cx-w;
    x1=cx+w;
    y0=cy-d;
    y1=cy+d;
    thickness=noEvent(if isPost>.5 then 2.68 else K.stackTop);
    z0=deck+thickness;
    z1=z0;
  end Upright;

  model Tier "Octagonal support split into a rectangular strip and two tapered shoulders"
    input Real tx,ty,deck,footing,radius,level,side;
    output Real x00,x10,x01,x11,y0,y1,z,thickness;
  protected
    Real r,t,w0,w1;
  equation
    r=noEvent(if level<.5 then radius+.33 elseif level<1.5 then K.towerWidth else 1.54);
    t=r*(sqrt(2)-1);
    w0=noEvent(if side<-.5 then t else r);
    w1=noEvent(if side>.5 then t else r);
    x00=tx-w0;
    x10=tx+w0;
    x01=tx-w1;
    x11=tx+w1;
    y0=noEvent(if side<-.5 then ty-r elseif side>.5 then ty+t else ty-t);
    y1=noEvent(if side<-.5 then ty-t elseif side>.5 then ty+r else ty+t);
    z=deck+noEvent(if level<.5 then 0 elseif level<1.5 then K.landing else 13.3);
    thickness=noEvent(if level<.5 then deck-footing elseif level<1.5 then .24 else 13.3-K.landing);
  end Tier;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.KeeperStructure.Plate\">Plate</a>
for floor and pitched roof panel corners in the
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.KeeperHouse\">KeeperHouse</a> frame.
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.KeeperStructure.Tier\">Tier</a>
splits each octagonal support into a rectangular strip and tapered shoulders, so its
bounding rectangle includes corners outside the support.</p>
</html>"));
end KeeperStructure;
