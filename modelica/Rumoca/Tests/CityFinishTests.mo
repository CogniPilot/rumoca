within Rumoca.Tests;
model CityFinishTests "Street tree axes and the viewing frame of a glazed room"
  import Rumoca.Rendering.CityFinish;
  model PaneLamp
    extends CityFinish.WindowLight(y=0,z=0,seconds=0,rough=0.18,litR=0.03,litG=0.03,litB=0.03,
      widthM=1.6,heightM=1.5,v=.5,pixelV=.002,
      roomR=0.24,roomG=0.20,roomB=0.1,skyR=0.01,skyG=0.02,skyB=0.03,
      viewCos=1,lightCos=0,reflectedUp=0,reflectedSun=0);
  end PaneLamp;
  model Bays
    extends CityFinish.FacadeFinish(seconds=0,v=.5,vx=0,uy=0,vy=.02,
      litR=.03,litG=.03,litB=.03);
  end Bays;
  Bays litBay(u=5.5,ux=.01,sunUp=-.5),darkBay(u=.5,ux=.01,sunUp=-.5),
    pier(u=5.02,ux=.01,sunUp=-.5),dayBay(u=5.5,ux=.01,sunUp=.8),
    farA(u=5.5,ux=2,sunUp=-.5),farB(u=.02,ux=2,sunUp=-.5);
  model Slats
    extends CityFinish.Blind(widthM=1.6,heightM=1.5);
  end Slats;
  Slats open(phase=493/1024,v=.05,pixelV=.002),
    upper(phase=541/1024,v=.1,pixelV=.002),lower(phase=541/1024,v=.8,pixelV=.002),
    closed(phase=171/1024,v=.5,pixelV=.002),litSlat(phase=171/1024,v=.52,pixelV=.002),
    raisedEye(phase=171/1024+1e-7,v=.5,pixelV=.002),
    fine(phase=171/1024,v=.5,pixelV=.05),nextFine(phase=171/1024,v=.52,pixelV=.05);
  CityFinish.Blind shop(phase=171/1024,widthM=4,heightM=2,v=.5,pixelV=.002),
    door(phase=171/1024,widthM=.81,heightM=2,v=.5,pixelV=.002);
  PaneLamp nearLit(x=5,sunUp=-0.5,rangeM=18),farLit(x=5,sunUp=-0.5,rangeM=450),
    farDark(x=0,sunUp=-0.5,rangeM=450),day(x=5,sunUp=0.8,rangeM=450),
    before(x=20,sunUp=-0.5,rangeM=450),after(x=20,sunUp=-0.5,rangeM=450,seconds=560),
    laterNear(x=20,sunUp=-0.5,rangeM=18,seconds=560);
  CityFinish.CitySky unit(x=0,y=0.6,z=0.8),distant(x=0,y=3,z=4);
  CityFinish.CityTree tree(seconds=0,bottom=0,height=2,leaf=0,x=2,y=2,z=4,originX=0,originZ=0,
    axisXX=0,axisXZ=3,axisZX=-4,axisZZ=0);
  CityFinish.CityPane pane(u=0.5,v=0.5,ux=0.25,vx=0,uy=0,vy=0.25,
    viewX=0,viewY=3,viewZ=-4,dxX=0.5,dxY=0,dxZ=0,dyX=0,dyY=0.5,dyZ=0,
    worldX=1,worldY=5,worldZ=2,wxX=0,wxY=0,wxZ=0.5,wyX=0,wyY=0.5,wyZ=0);
  CityFinish.CityPane flipped(u=0.5,v=0.5,ux=-0.25,vx=0.125,uy=0.0625,vy=0.25,
    viewX=0,viewY=3,viewZ=-4,dxX=-0.5,dxY=0.25,dxZ=0,dyX=0.125,dyY=0.5,dyZ=0,
    worldX=1,worldY=5,worldZ=2,wxX=0,wxY=0.25,wxZ=-0.5,wyX=0,wyY=0.5,wyZ=0.125);
  CityFinish.CityPane flat(u=0.5,v=0.5,ux=0,vx=0,uy=0,vy=0,
    viewX=0,viewY=3,viewZ=-4,dxX=0.5,dxY=0,dxZ=0,dyX=0,dyY=0.5,dyZ=0,
    worldX=1,worldY=5,worldZ=2,wxX=0,wxY=0,wxZ=0.5,wyX=0,wyY=0.5,wyZ=0);
equation
  assert(litBay.red>.25 and darkBay.red<.03 and abs(pier.red-.03)<1e-8
    and dayBay.red<.03 and abs(farA.red-farB.red)<1e-8 and farA.red>.03,
    "Coarse windows leave masonry unlit and converge to a stable block glow below a pixel");
  assert(open.coverage==0 and upper.coverage==1 and lower.coverage==0 and closed.coverage==1,
    "Pane keys select raised, partly drawn and lowered blinds starting at the head");
  assert(closed.red<litSlat.red and abs(closed.red-raisedEye.red)<1e-8
    and abs(fine.red-nextFine.red)<1e-8,
    "Slats tolerate interpolation error and flatten when they become subpixel");
  assert(shop.coverage==0 and door.coverage==0,
    "Wide storefronts and narrow door lights keep their original virtual interiors");
  assert(nearLit.red>0.25 and farLit.red>0.25 and farLit.red>farLit.blue*2
    and abs(farDark.red-0.03)<1e-8 and abs(day.red-0.03)<1e-8,
    "Only occupied rooms keep their warm night glow beyond the parallax range");
  assert(abs(before.red-.03)<1e-8 and after.red>.25 and laterNear.red>.25
    and after.blue/after.red>farLit.blue/farLit.red,
    "Room schedules switch consistently across levels and preserve individual lamp colours");
  assert(abs(unit.red-distant.red)+abs(unit.green-distant.green)+abs(unit.blue-distant.blue)<1e-8,
    "Changing the sky radius preserves cloud placement and clear radiance");
  assert(abs(tree.pointX-(2+0.17*0.39))<1e-10 and abs(tree.pointZ-(4-0.17*0.92))<1e-10,
    "Unequal axis lengths preserve wind strength on a rotated tree");
  assert(abs(pane.incidence+0.8)<1e-10 and abs(pane.lookY-0.6)<1e-10 and abs(pane.texU-0.5)<1e-10
    and abs(pane.texV-(0.5+0.5/(1+0.85*2/3)))<1e-10,
    "An oblique view intersects the room ceiling before the back wall");
  assert(abs(pane.originX-1)+abs(pane.originY-4)+abs(pane.originZ-1)<1e-10
    and abs(flipped.originZ-pane.originZ)+abs(flipped.incidence-pane.incidence)+abs(flipped.texV-pane.texV)<1e-10,
    "Reversing and shearing the screen basis preserves the world corner and the selected texel");
  assert(abs(pane.widthM-2)+abs(pane.heightM-2)+abs(flipped.widthM-2)+abs(flipped.heightM-2)<1e-8,
    "Physical opening size is invariant under a sheared or flipped screen basis");
  assert(abs(flat.originZ-2)+abs(flat.incidence)+abs(flat.texV-0.5)<1e-10,
    "Collapsed texture coordinates preserve the world point and the centre of the room");
end CityFinishTests;
