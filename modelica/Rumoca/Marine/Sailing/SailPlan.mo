// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Sailing;
package SailPlan "Hobie 16 pocket endpoints and leech widths, measured from tack to head"
  constant Real mainLuff[8]={.09,.20,.30,.40,.50,.61,.72,.86};
  constant Real mainLeech[8]={.160,.263,.357,.455,.557,.666,.774,.886}
    "Includes the lower clew in the foot cut";
  constant Real jibLuff[8]={.12,.33,.51,.70,0,0,0,0};
  constant Real jibLeech[8]={.19,.38,.55,.73,0,0,0,0};
  constant Real mainGirth[6]={1,.945,.855,.746,.53,.015};
  constant Real jibTaper=.985;

  model Telemetry "Observation order for a Sailboat frame and its multiplayer pose"
    output String rig[9]={"sailVertex","sailForward","sailPort","foilAxial","foilSide",
      "sheetRotation","footX","boomElevation","surge"};
    output String pose[8]={"east","north","heading","heave","heel","pitch","sheet","rudder"};
    output String navigation[13]={"buoyancy","vane","navE","navN","courseEstimate","speedE",
      "speedN","cupSpeed","p11","fixE","fixN","drumAngle","payout"};
  end Telemetry;
  annotation(Documentation(info="<html>
<p>Locate batten pocket ends by their fractions along the luff and leech, measured from
the tack toward the head. Pair entries by index within each sail. The main has eight
pairs and the jib has four followed by four zero padding entries. The main girth
values describe sail width separately.</p>
</html>"));
end SailPlan;
