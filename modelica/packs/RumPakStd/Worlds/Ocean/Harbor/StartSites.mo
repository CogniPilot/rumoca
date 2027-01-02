// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
package StartSites "Harbor launch survey in east, north, up metres and ENU yaw radians"
  import Rumoca.Marine.Harbor.BedGrid;
  import Rumoca.Marine.Harbor.Bathymetry;
  import Rumoca.Marine.Sailing.Shore;
  constant Real boardwalkOrigin[3](each unit="m") = {36, 36.9, 3.869223175048828}
    "Boardwalk frame origin in Ocean east, north, up";

  constant Real committeeStation[3](each unit="m")={-42,-6.5,-.01};
  constant Real islandPad[3](each unit="m")={36,34,3.869778467677436};
  model Survey

    output Real committee[2]={committeeStation[1],committeeStation[2]};
    output Real island[2]={islandPad[1],islandPad[2]};
    output Real walk[2]={boardwalkOrigin[1],boardwalkOrigin[2]};
    output Real ramp[2]={40,35.5};
    output Real pad[2]=2*Shore.landingPadHalf;
    output Real roof[3]={2*Shore.landingRoofHalf[1],2*Shore.landingRoofHalf[2],Shore.landingRoofThickness};
    output Real launchPad[2]={-1.98,.79} "Aft offset and deck height in the launch asset frame";
    output Real jetty[3]={29,5,1.23} "Southern approach, with yaw";
    output Real beach[2]={22.5,40};
    output Real diverStart[4]={-42,19,-10,0};
    output Real diverReef[4]={17,21,-2.5,-8*pi/180};
    output Real subReef[4]={16,18,-3.7,atan2(2.2,2.6)};
    output Real abyss[4]={shelfEast,shelfNorth,bedHeight+1.1,
      atan2(BedGrid.abyssNorth-.4*BedGrid.abyssNorthRadius-shelfNorth,BedGrid.abyssEast-shelfEast)};
    output Real yatush[9]={-24,26,8.8,2.6,4.9,.12,-14.7,11.7,-9.8}
      "Center, half length and beam, height, burial and submarine approach";
    output Real satil[10]={56,-50,22.4,3.8,12.7,.6,26.4,-61.5,-8,35.1}
      "As Yatush, with the approach aimed towards the bow";
    output Real wind[2]={pi/2,10*1852/3600};
    output Real gate[3]={committeeStation[1]+lineLength/2,committeeStation[2],lineLength};
  protected
    constant Real pi=atan2(0,-1);
    constant Real lineLength=64;
    constant Real shelfEast=BedGrid.abyssEast+BedGrid.abyssEastRadius+5;
    constant Real shelfNorth=BedGrid.abyssNorth+2;
    Real bedHeight,normal[3];
  equation
    (bedHeight,normal)=Bathymetry.plane(shelfEast,shelfNorth);
  end Survey;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.StartSites.Survey\">Survey</a> to
locate the island, committee station and boardwalk in the same east, north, up frame.
The <code>walk</code> output gives only east and north in metres. For a height
comparison include the third component of <code>boardwalkOrigin</code> as well.</p>
<p>For example, the local origin of
<a href=\"modelica://RumPakStd.Worlds.Ocean.Boardwalk\">Boardwalk</a> is at east 36 m
and north 36.9 m in the Ocean world.</p>
</html>"));
end StartSites;
