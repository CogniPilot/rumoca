within Rumoca.Tests;
model MovingFinishTests "Studio carton, stair, grid and shadow materials at known sampling sites"
  import Rumoca.Rendering.CartonFinish;
  import Rumoca.Rendering.MovingStudio;
  import Rumoca.Rendering.MovingFloor;
  CartonFinish.StudioInk lid(face=2,u=.5,v=.5,x=0,y=0,spanX=.46,spanY=.35,
    across=0,pixel=.001,footprint=.001,r=.4,g=.3,b=.2,inkR=1,inkG=1,inkB=1);
  CartonFinish.StudioSeal seal(nx=0,ny=0,nz=1,fx=1,fy=0,fz=0,tape=lid.tape,gloss=.8);
  MovingStudio.StudioRelief tread[2](each dx=2,each dy=0,ux={1,0},each uy=0,each uz=0,
    each vx=0,each vy=1,each vz=0,each nx=0,each ny=0,each nz=1);
  MovingStudio.StudioGrid grid[2](each x=0,each y=.5,dx={.001,.3},each dy=.001,
    each r=.4,each g=.3,each b=.1);
  MovingStudio.StudioMirror mirror(r=grid[2].red,g=grid[2].green,b=grid[2].blue,
    mr=.8,mg=.7,mb=.5,gloss=.2);
  MovingFloor.StudioJoint tile(x=.79,y=1.63);
  MovingFloor.StudioTap taps(u=.5,v=.5,width=512,height=128,diameter=8);
  MovingFloor.StudioShadow shadow(s1=1,s2=1,s3=1,s4=1,k1=0,k2=0,k3=0,k4=0,
    b1=0,b2=0,b3=0,b4=0,h1=0,h2=0,h3=0,h4=0,ambient=.5);
equation
  assert(abs(lid.roughness-.18)+abs(seal.coat-.8)+abs(seal.x^2+seal.z^2-1)<1e-9
    and seal.x>seal.z, "The centre of the tape takes the film gloss and wrinkle normal");
  assert(abs(tread[1].x+1/sqrt(37))+abs(tread[1].z-6/sqrt(37))<1e-9
    and abs(tread[2].z-1)<1e-9, "Tread slopes saturate and a collapsed pixel keeps the base normal");
  assert(abs(grid[1].blue-.397)+abs(grid[2].blue-.1)+abs(mirror.red-.48)<1e-9,
    "A distant grid fades before adding the mirror image");
  assert(abs(tile.dx+.01)+abs(tile.dy-.03)<1e-9, "Adjacent tile edges share the same grout line");
  assert(abs(taps.west-.4940625)+abs(taps.north-.52375)+abs(taps.level-3)<1e-9
    and abs(shadow.occlusion-.565)<1e-9, "Penumbra samples track texel size and bound the contact shade");
end MovingFinishTests;
