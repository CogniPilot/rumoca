within Rumoca.Tests;
model CityFinishTests "Street tree axes and the viewing frame of a glazed room"
  import Rumoca.Rendering.CityFinish;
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
  assert(abs(flat.originZ-2)+abs(flat.incidence)+abs(flat.texV-0.5)<1e-10,
    "Collapsed texture coordinates preserve the world point and the centre of the room");
end CityFinishTests;
