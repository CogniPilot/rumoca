within Rumoca.Tests;
model FrameSensorTests "Camera depth encoding, low-contrast rejection and motion refinement"
  import Rumoca.Rendering.FrameSensor;
  import Rumoca.Rendering.ViewSample;
  ViewSample.VolumeDepth perspective(eyeDepth=1.5,clipZ=0.5,clipW=1.5,logScale=0);
  ViewSample.SurfaceDistance perspectiveEye(depth=perspective.depth,projectionZ=-3,projectionW=-4,logScale=0);
  ViewSample.VolumeDepth logarithmic(eyeDepth=1.5,clipZ=0.5,clipW=1.5,logScale=0.5);
  ViewSample.SurfaceDistance logarithmicEye(depth=logarithmic.depth,projectionZ=-3,projectionW=-4,logScale=0.5);
  FrameSensor.DepthPixel valid(clipDepth=0.5,nearPlane=1,farPlane=2);
  FrameSensor.DepthPixel sky(clipDepth=1,nearPlane=1,farPlane=2);
  FrameSensor.Tile tile(x=1.5,y=1.5,pixels=35);
  FrameSensor.Tap tap(u=tile.u,v=tile.v,stride=tile.stride,x=3,y=-2);
  FrameSensor.TextureGate blank(contrast=0,side=5,threshold=0.026);
  FrameSensor.TextureGate detailed(contrast=2,side=5,threshold=0.038);
  FrameSensor.Match first(bestX=0,bestY=0,low=tile.initialCost,second=tile.initialCost,
    x=2,y=-1,total=0,count=49);
  FrameSensor.Match tie(bestX=first.winnerX,bestY=first.winnerY,low=first.bestCost,
    second=first.nextCost,x=-2,y=1,total=0,count=49);
  FrameSensor.Estimate peak(bestX=first.winnerX,bestY=first.winnerY,low=first.bestCost,
    second=first.nextCost,left=3,right=1,down=1,up=1,count=49,search=7);
  FrameSensor.Estimate border(bestX=-7,bestY=0,low=0,second=0.5,left=1,right=1,down=1,up=1,count=49,search=7);
equation
  assert(abs(perspective.depth-2/3)<1e-10 and abs(perspectiveEye.distance_m-1.5)<1e-10,
    "Perspective depth recovers the eye distance of the volume sample");
  assert(abs(logarithmic.depth-log(2.5)/(4*log(2)))<1e-10 and abs(logarithmicEye.distance_m-1.5)<1e-10,
    "Logarithmic depth recovers the same eye distance with the selected scale");
  assert(abs(255*valid.low-53)<1e-9 and abs(255*valid.high-5)<1e-9,
    "A depth of 4/3 metres rounds to 1333 mm in little-endian bytes");
  assert(sky.low+sky.high<1e-10,"The clear plane is an invalid return");
  assert(abs(tap.sampleU-0.5-3/35)<1e-10 and abs(tap.sampleV-0.5+2/35)<1e-10,
    "The middle tile samples in sensor-pixel units");
  assert(blank.usable<0.5 and detailed.usable>0.5,"A low-contrast tile does not enter the matcher");
  assert(abs(tie.winnerX-2)<1e-10 and abs(tie.nextCost-tie.bestCost)<1e-10,
    "Tied scores retain the first candidate and report no separation");
  assert(abs(16*(peak.horizontal-0.5)-2.25)<1e-10 and abs(16*(peak.vertical-0.5)+1)<1e-10,
    "Asymmetric neighbours displace the fitted minimum toward the lower cost");
  assert(peak.quality>0.99 and border.quality<1e-10,
    "The search boundary cannot certify a match even when its cost is zero");
end FrameSensorTests;
