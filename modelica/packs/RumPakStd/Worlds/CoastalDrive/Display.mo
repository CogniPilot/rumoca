within RumPakStd.Worlds.CoastalDrive;
model Display "Drive preview with a route map and a reversible shoreline viewpoint"
  import Rumoca.GUI.Widget;
  import Rumoca.GUI.ChartLandmark;
  parameter Widget title(id="title",label="Coastal drive",role="title",row=1);
  parameter Widget scene(id="scene",label="Interactive coastal highway and downtown driving preview",role="viewport",row=1);
  parameter Widget status(id="drive-state",label="Loading downtown…",role="status",row=2);
  parameter Widget keys(id="driver-keys",label="Driving keys",role="bindings",row=2);
  parameter Widget reset(id="reset",label="Reset drive",role="button",row=3);
  parameter Widget sound(id="mute-sound",label="Mute sound",activeLabel="Unmute sound",role="toggle",row=3);
  parameter Widget beach(id="beach-view",label="View the surf",activeLabel="Return to the drive",role="toggle",row=4);
  parameter Widget home(id="change-world",label="Change world or entity",role="link",row=4,
    href="../index.html?menu=1&choose=coastal-drive");
  parameter Widget route(id="map",label="Route map",role="map",row=5);
  parameter Rumoca.GUI.MapStyle style(width=180,height=275,water="171f2a",position="f9f0e2");
  parameter ChartLandmark town(layer="map",label="Downtown",east=30,north=-11);
  parameter ChartLandmark pine(layer="map",label="Pine Ridge",east=-205,north=600);
  parameter ChartLandmark coast(layer="map",label="South Beach",east=-80,north=1520);
  parameter String highway="Coast Highway",tilesLabel="tiles",loadingLabel="Loading…";
  parameter String routeColor="e4b582",sideRoadColor="7ea69c";
  parameter Real pixelsPerEast=.37,pixelsPerNorth=.142;
  parameter Real mapOriginX=108.25,mapOriginY=254.77;
  parameter Integer downtownEnd=85,exitEast=-75,beachStart=740;
  parameter Integer lookoutNorth=1432;
  parameter Real swell(unit="m")=.74,windChop(unit="m")=.18,breakerSpan(unit="m")=8.8;
  parameter Integer sectionLength=96 "Length of each surf mesh in metres";
  parameter Integer nearRange=72,nearExit=93,middleRange=192,middleExit=225,farRange=830;
end Display;
