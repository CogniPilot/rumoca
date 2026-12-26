within RumPakStd.Worlds.Ocean.Harbor;
function landingSites "Static supports at the island and moored committee launch"
  import Shore = Rumoca.Marine.Sailing.Shore;
  output Real boxes[3,7];
protected
  constant Real halfThickness = Shore.landingRoofThickness/2;
  constant Real yaw = -Modelica.Constants.pi/2;
  constant Real launch[3] = {-42,-6.5,-0.01} "Regatta start gate at rest";
algorithm
  boxes[1,:] := cat(1,islandPad - {0,0,halfThickness},
    Shore.landingRoofHalf,{halfThickness,0});
  boxes[2,:] := cat(1,launch + {0,0,0.33},{2.91,1.1,0.45,yaw});
  boxes[3,:] := cat(1,launch + Shore.committeePadCenter - {0,0,halfThickness},
    Shore.landingPadHalf,{halfThickness,yaw});
end landingSites;
