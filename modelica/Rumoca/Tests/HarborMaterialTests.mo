within Rumoca.Tests;
model HarborMaterialTests "Fenders, moving deck, torch, reef and sediment shading"
  import Rumoca.Rendering.HarborField;
  import Rumoca.Rendering.IslandFinish;
  import Rumoca.Rendering.PierView;
  PierView.ReefFenderSite site(east=41.115,north=17.71,up=.53,dock=.84);
  PierView.ReefFender ray[2](each x=site.x,each y=site.y,each z=site.z,
    each eyeX=0,eyeY={1,-1},each eyeZ=0);
  PierView.ReefPierHeight far(east=10,north=26,up=.64,dock=.84,level=.2,bearing=0,seconds=1);
  IslandFinish.ReefFlamePosition flame(eyeX=4,eyeY=5,rootX=1,rootY=1,rootZ=2,leanX=.1,leanY=.2,x=.5,h=1);
  IslandFinish.ReefLeaf leaf(nx=0,ny=-1,nz=0,sunX=0,sunY=1,sunZ=0,
    red=.5,green=1,blue=0,sunR=1,sunG=.5,sunB=1,baseR=.3,baseG=.2,baseB=.1);
  IslandFinish.ReefCalix coral(u=.5,v=.5,w=.5,du=1,dv=1,dw=1,nx=0,ny=0,nz=1,r=.5,g=.8,b=.1);
  IslandFinish.ReefSediment wreck[2](each x=3,each y=4,each tile=2,each clearance=.12,
    each dxX=1,each dxY=0,each dxZ=0,each dyX=0,each dyY=1,each dyZ=0,front={1,0});
  IslandFinish.ReefWreckSlope slope(nx=0,ny=0,nz=1,dxX=1,dxY=0,dxZ=0,dyX=0,dyY=1,dyZ=0,
    dust=wreck[1].dust,dx=.75,dy=0);
  HarborField.TerrainPoint floorPoint(x=4,y=2,z=0,offsetX=10,offsetY=12,offsetZ=-10);
  HarborField.BedZone zone(z=floorPoint.up,sea=0,strength=1);
equation
  assert(site.inside>0 and ray[1].transmission>.8 and ray[2].transmission<1e-9,
    "Only a ray entering the near fender transmits its shadow");
  assert(abs(far.height-.64)<1e-9,"The gangway does not scatter distant waves");
  assert(abs(flame.east-1.5)+abs(flame.north-.9)+abs(flame.up-2.18)<1e-9,
    "The flame faces the eye relative to the torch and leans at its tip");
  assert(abs(leaf.r-.3475)+abs(leaf.g-.2475)+abs(leaf.b-.1)<1e-9,
    "The backlit leaf adds transmitted color to outgoing light");
  assert(abs(coral.red-.5)+abs(coral.green-.8)+abs(coral.blue-.1)<1e-9,
    "Unresolved coral cups preserve the colony color");
  assert(wreck[1].dust>.999 and wreck[2].dust<1e-9 and
    abs(slope.normalX+.6)+abs(slope.normalZ-.8)<1e-9,
    "Only the upward face accumulates sediment and bends toward the height gradient");
  assert(zone.shoreLit>0 and zone.deepLit>0 and zone.shore>0 and zone.shore<1,
    "Both caustic projections illuminate the translated transition band");
end HarborMaterialTests;
