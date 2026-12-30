// SPDX-License-Identifier: Apache-2.0
within Rumoca;
package Weather "Evaluate decoded weather snapshots using the simulation clock"
  record Site "Location and default weather for an outdoor world"
    String world="" "Qualified model name, empty for controlled environments";
    String timeZone="UTC" "Clock display only, astronomical time is UTC";
    Real latitude(unit="deg",min=-90,max=90)=0.0;
    Real longitude(unit="deg",min=-180,max=180)=0.0;
    Real east(unit="m/s")=0.0;
    Real north(unit="m/s")=0.0;
    Real gustiness(min=0,max=1)=1.0 "Fluctuations over the mean, zero for a world with its own wind field";
    Real cover(min=0,max=1)=0.45 "Default low cloud fraction";
    Real cloudBase(unit="m")=1050.0 "Height above local datum";
    Real cloudTop(unit="m")=2300.0;
    Real visibility(unit="m")=24000.0;
    String groundLights="" "Ground lamp atlas for the local survey";
    Boolean orbitalZoom=true;
    Real altitudeDatum(unit="m")=0.0 "Height of the local ENU origin above mean sea level";
    Real winterSnowline(unit="m",min=0)=0.0 "Optional regional minimum for seasonal snow above mean sea level";
  end Site;

  record Conditions "ENU winds and layered cloud and precipitation fields"
    Real east(unit="m/s");
    Real north(unit="m/s");
    Real kelvin(unit="K");
    Real rain "Liquid water precipitation, mm/h";
    Real snow "Frozen precipitation in liquid water equivalent, mm/h";
    Real hail(min=0)=0 "Liquid water equivalent in mm/h";
    Real visibility(unit="m",min=1)=24000 "Meteorological visibility";
    Real low(min=0,max=1);
    Real middle(min=0,max=1);
    Real high(min=0,max=1);
  end Conditions;
end Weather;
