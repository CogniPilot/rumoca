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
    annotation(Documentation(info="<html>
<p>Give latitude and longitude in degrees and wind components toward east and north in
m/s. The time zone affects display only. Cloud heights use the local datum, while
<code>altitudeDatum</code> places that origin above mean sea level in metres. Set
<code>gustiness</code> to zero if the world already supplies gusts.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Pass temperature in kelvin and precipitation rates in millimetres of liquid water
equivalent per hour. Each cloud layer takes a fraction from 0 to 1. See
<a href=\"modelica://Rumoca.Weather.Timeline.HourlyForecast\">HourlyForecast</a> to
convert percentage cover and hourly snow depth before constructing a record.</p>
</html>"));
  end Conditions;
  annotation(Documentation(info="<html>
<p>Start with <a href=\"modelica://Rumoca.Weather.Sample\">Sample</a> to turn one decoded
observation into wind speed, cloud cover and an approximate solar direction. For a
wind of 3 m/s east and 4 m/s north, expect a speed of 5 m/s and a bearing of about
0.9273 rad from east toward north.</p>
<a href=\"modelica://Rumoca.Weather.Site\">Site</a> holds location and defaults. <a href=\"modelica://Rumoca.Weather.Conditions\">Conditions</a> describes the measured quantities. Use <a href=\"modelica://Rumoca.Weather.Timeline\">Timeline</a> to relate observations and edits to elapsed simulation time. These models take weather data as inputs.
</html>"));
end Weather;
