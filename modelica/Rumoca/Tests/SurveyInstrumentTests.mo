within Rumoca.Tests;
model SurveyInstrumentTests "Survey capture frames and sonar splats"
  import Rumoca.Rendering.SurveyInstrument;
  model RotatedLens
    extends SurveyInstrument.MastRay(xx=0,yx=1,zx=0,xy=-1,yy=0,zy=0,xz=0,yz=0,zz=1,selected=1);
  end RotatedLens;
  RotatedLens preview(u=.5,v=.5,mode=2),atlas(u=.75,v=.25,mode=0),
    panorama(u=.5,v=.5,mode=1),border(u=0,v=0,mode=2);
  SurveyInstrument.EchoSplat ping(u=0,v=0,centerX=12,centerY=8,centerZ=-4,
    x=2,y=0,z=-.5,heading=3.141592653589793/2,
    xx=0,yx=0,zx=-1,xy=1,yy=0,zy=0,xz=0,yz=1,zz=0,x0=1,y0=2,z0=3);
  SurveyInstrument.EchoSplat axial(u=1,v=0,centerX=0,centerY=0,centerZ=0,
    x=0,y=0,z=-4,heading=0,
    xx=1,yx=0,zx=0,xy=0,yy=1,zy=0,xz=0,yz=0,zz=1,x0=0,y0=0,z0=0);
equation
  assert(abs(preview.index-1)+abs(preview.x+1)+abs(preview.y)+abs(preview.z)<1e-9,
    "The selected port follows the captured attitude");
  assert(abs(atlas.index-preview.index)+abs(atlas.x-preview.x)+abs(atlas.y-preview.y)<1e-9 and border.index<0,
    "The atlas and individual lens agree inside their circular aperture");
  assert(panorama.panorama>.5 and abs(panorama.x-1)+abs(panorama.y)+abs(panorama.z)<1e-9,
    "Stitching addresses the body atlas without applying the attitude twice");
  assert(abs(ping.right-11)+abs(ping.up+2.5)+abs(ping.depth+9)<1e-9 and ping.blue>.7,
    "The heading rotates the slant return before the view transform");
  assert(abs(axial.right-.387)+abs(axial.up)+abs(axial.along-3)+abs(axial.across)<1e-9,
    "Axial returns retain a finite three-sigma footprint");
end SurveyInstrumentTests;
