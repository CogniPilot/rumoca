within Rumoca.Tests;
model SubmergedLampTests "Light budgets, ray clipping and depth atlas coordinates"
  import Rumoca.Rendering.SubmergedLamp;
  SubmergedLamp.Layout layout;
  SubmergedLamp.Capture preview(lights=9,hulls=8,shafts=24,sun=1,detail=3,thumbnail=1,
    offscreen=1,frame=0,width=500,height=500,msaa=4);
  SubmergedLamp.Capture dark(lights=0,hulls=0,shafts=14,sun=0,detail=2,thumbnail=0,
    offscreen=1,frame=-1,width=1920,height=1080,msaa=4);
  SubmergedLamp.LampSunPath rising(distance_m=20,rayUp=.5,sea=0,eyeUp=-2,steps=8,pixelX=0,pixelY=0);
  SubmergedLamp.LampSunPath dry(distance_m=20,rayUp=.5,sea=0,eyeUp=2,steps=8,pixelX=0,pixelY=0);
  SubmergedLamp.LampSunProbe sun(x=1,y=2,z=-2,dx=0,dy=0,dz=1,ds=1,jitter=.5,index=0,
    sea=0,rayE=0,rayN=.6,rayUp=-.8,xx=1,yx=0,zx=0,xy=0,yy=1,zy=0,xz=0,yz=0,zz=1,x0=-1,y0=-2,z0=1.5);
  SubmergedLamp.LampProbe beam(x=0,y=0,z=0,dx=0,dy=0,dz=-1,
    closest=2,width=1,lo=-.1,hi=.1,index=0,steps=1,slot=layout.slots-1,
    scaleX=1,scaleY=1,scaleZ=-1.1,translateZ=-.6);
equation
  assert(abs(preview.lamps-layout.slots)+abs(preview.glows-layout.slots)<1e-9 and preview.sunSteps<.5
    and preview.samples<.5 and preview.bypass<.5, "The preview cannot exceed the atlas or multisample");
  assert(dark.bypass>.5 and dark.sunSteps<.5,"Unlit split views bypass the capture");
  assert(abs(rising.ds*rising.count-4)<1e-9 and dry.count<.5,"Only the wet interval contributes");
  assert(abs(sun.east-1)+abs(sun.north-.875)+abs(sun.depth-1.5)<1e-9 and sun.inside>.5 and
    abs(sun.u-.5)+abs(sun.v-.5)<1e-9, "Trace the view point independently to the surface and the occluder");
  assert(abs(beam.u-(1-.5/layout.slots))+abs(beam.v-.5)+abs(beam.receiver-.9)<1e-9,
    "The optical axis lands in the centre of the last tile at the projected receiver depth");
end SubmergedLampTests;
