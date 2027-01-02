// SPDX-License-Identifier: Apache-2.0
within Rumoca.Weather;
package Timeline "Sample observations and operator edits on a common simulation clock"
  constant Real lapseRate(unit="K/m")=0.0065 "Approximate temperature drop with elevation";

  model ForecastSource "Clear air at the supplied site, before forecasts or operator edits"
    input Real epoch,seconds "Unix UTC origin and elapsed simulation seconds";
    input Real siteEast,siteNorth,siteCover,siteVisibility;
    input Real altitudeDatum(unit="m") "Height of the local ENU origin above mean sea level";
    output Real utc,east,north,kelvin,rain,snow,low,middle,high,hail,visibility;
  protected
    constant Rumoca.Weather.Conditions clear(east=0,north=0,kelvin=288.15,rain=0,snow=0,low=0,middle=0,high=0);
  equation
    utc = epoch+seconds;
    east = siteEast;
    north = siteNorth;
    kelvin = clear.kelvin-lapseRate*altitudeDatum;
    rain = clear.rain;
    snow = clear.snow;
    low = siteCover;
    middle = clear.middle;
    high = clear.high;
    hail = clear.hail;
    visibility = noEvent(if siteVisibility >= 1 then siteVisibility else clear.visibility);
    annotation(Documentation(info="<html>
<p>Set <code>epoch</code> to Unix UTC seconds at the start and <code>seconds</code> to
elapsed time. Base temperature falls by 0.0065 K per metre above mean sea level from
288.15 K. The site supplies low cloud cover. Rain, snow and hail start at zero.</p>
</html>"));
  end ForecastSource;

  model WindSample "Coherent lulls, gust fronts and bearing changes on the elapsed simulation clock"
    input Real east(unit="m/s"), north(unit="m/s"), seconds(unit="s"), gustiness;
    output Real windEast(unit="m/s"), windNorth(unit="m/s");
  protected
    Real swell, gust, turn, scale;
  equation
    // Slow direction changes and short gusts share a phase. Neither view
    // position nor the number of simulation steps changes this sample.
    swell = sin(0.185*seconds+0.51*sin(0.37*seconds));
    gust = max(0,sin(0.71*seconds+0.77*sin(0.29*seconds)))^3;
    turn = gustiness*(0.25*sin(0.23*seconds)+0.11*sin(0.51*seconds)
      +0.085*gust*sin(1.23*seconds));
    scale = 1+gustiness*(0.14*swell+0.47*(gust-0.21)+0.06*sin(1.89*seconds));
    windEast = scale*(east*cos(turn)-north*sin(turn));
    windNorth = scale*(east*sin(turn)+north*cos(turn));
    annotation(Documentation(info="<html>
<p>The input wind components point east and north in m/s. A common time-dependent turn
and scale change both components. Set <code>gustiness</code> to zero to recover the
supplied wind exactly. A calm input remains calm even with gusts enabled.</p>
</html>"));
  end WindSample;

  model ForecastClock "Anchor the chosen UTC instant and include edits at the rounded solver boundary"
    input Real utc,seconds;
    output Real epoch,sampleTime;
  equation
    epoch = utc-seconds;
    sampleTime = seconds+1e-9;
    annotation(Documentation(info="<html>
<p>Subtract elapsed simulation seconds from Unix UTC seconds to recover the origin. The
sample time is elapsed time plus one nanosecond to include edits on a rounded solver
boundary.</p>
</html>"));
  end ForecastClock;

  model ForecastFields "The physical domains of a decoded observation or partial edit"
    input Real kelvin,rain,snow,hail,low,middle,high,visibility;
    output Real kelvinValid,rainValid,snowValid,hailValid,lowValid,middleValid,highValid,visibilityValid;
  equation
    kelvinValid = noEvent(if kelvin > 0 then 1 else 0);
    rainValid = noEvent(if rain >= 0 then 1 else 0);
    snowValid = noEvent(if snow >= 0 then 1 else 0);
    hailValid = noEvent(if hail >= 0 then 1 else 0);
    lowValid = noEvent(if low >= 0 and low <= 1 then 1 else 0);
    middleValid = noEvent(if middle >= 0 and middle <= 1 then 1 else 0);
    highValid = noEvent(if high >= 0 and high <= 1 then 1 else 0);
    visibilityValid = noEvent(if visibility >= 1 then 1 else 0);
    annotation(Documentation(info="<html>
<p>Each validity output is 1 or 0. Check fields independently so that one bad value need
not invalidate a partial edit. Zero precipitation is valid, but temperature must
exceed zero kelvin and visibility must be at least one metre.</p>
</html>"));
  end ForecastFields;

  model ForecastFrame "Hold the first observation before its validity time, then advance at each UTC boundary"
    input Real epoch,utc,validUtc,first;
    output Real current,nextTime;
  equation
    current = noEvent(if first > 0 or validUtc <= utc then 1 else 0);
    nextTime = validUtc-epoch;
    annotation(Documentation(info="<html>
<p>Set <code>first</code> positive for the initial observation to use it even before its
timestamp. Later observations become current at equality with UTC. The returned
boundary is in seconds relative to the simulation epoch.</p>
</html>"));
  end ForecastFrame;

  model ForecastEdit "An active clear restores the selected observation and quick settings before the edit"
    input Real elapsed,scheduled,clear,observationDue;
    output Real active,restore,nextTime;
  equation
    active = noEvent(if scheduled <= elapsed then 1 else 0);
    restore = noEvent(if active > 0 and clear > 0 then 1 else 0);
    nextTime = min(observationDue,scheduled);
    annotation(Documentation(info="<html>
<p>Use elapsed seconds for the edit and the next observation boundary. An edit becomes
active at its scheduled time. A positive clear flag requests restoration only once the
edit is active. The earlier boundary determines <code>nextTime</code>.</p>
</html>"));
  end ForecastEdit;

  model HourlyForecast "Convert a Celsius, centimetre snowfall and percent cloud report to Conditions"
    input Real celsius,snowDepth,lowPercent,middlePercent,highPercent;
    output Real kelvin,snow,low,middle,high;
  equation
    kelvin = celsius+273.15;
    snow = snowDepth*10/7;
    low = lowPercent/100;
    middle = middlePercent/100;
    high = highPercent/100;
    annotation(Documentation(info="<html>
<p>Supply snowfall in centimetres for one hour. The conversion assumes seven units of
snow depth per unit of liquid water depth. Thus 0.7 cm gives 1 mm/h. A cloud report of
50 percent becomes 0.5 and 0 degrees Celsius becomes 273.15 K.</p>
</html>"));
  end HourlyForecast;

  model Season "Seasonal colors and persistent snow constrained by the local freezing level"
    input Real utc "Unix seconds on the forecast clock";
    input Real latitude(unit="deg");
    input Real choice "0 follows the clock. 1 through 4 select spring through winter";
    input Real winterSnowline(unit="m") "Positive site limit in maritime climates";
    input Real altitudeDatum(unit="m") "Height of the local ENU origin above mean sea level";
    input Real kelvin(unit="K") "Air temperature at the site, before any camera height correction";
    output Real spring,autumn,winter;
    output Real snowline(unit="m") "Local ENU height of partial persistent snow cover";
  protected
    Real phase,hemisphere,turn,cold,temperate,polar,seasonalLine;
    Real freezingLine(unit="m");
  equation
    // Use the mean tropical year and January 15 as the northern cold maximum.
    phase=6.283185307179586*(utc-1736899200)/31556952;
    hemisphere=noEvent(if latitude<0 then -1 else 1);
    turn=hemisphere*sin(phase);
    cold=hemisphere*cos(phase);
    temperate=min(1,max(0,(abs(latitude)-14)/20));
    polar=max(0,abs(latitude)-44);
    spring=noEvent(if choice<.5 then temperate*max(0,turn)^3 elseif choice<1.5 then 1 else 0);
    autumn=noEvent(if choice<.5 then temperate*max(0,-turn)^3 elseif choice>2.5 and choice<3.5 then 1 else 0);
    winter=noEvent(if choice<.5 then temperate*max(0,cold)^2 elseif choice>3.5 then 1 else 0);
    // Spring retains snow from winter. At the same solar angle in autumn
    // the high country has had a full summer to thaw.
    seasonalLine=4900-42*max(0,abs(latitude)-16)-47*polar
      -spring*1290-autumn*610-winter*4470;
    // Terrain vertices are relative to the local datum. A forecast already
    // measures temperature at the site, so its freezing level is relative too.
    freezingLine=(kelvin-273.15)/lapseRate;
    snowline=noEvent(if choice<.5 then max(freezingLine,
      (if winterSnowline>0 then max(winterSnowline,seasonalLine) else seasonalLine)-altitudeDatum)
      else seasonalLine-altitudeDatum);
    annotation(Documentation(info="<html>
<p>With <code>choice = 0</code>, UTC and latitude set the seasonal phase and the site
temperature limits the snowline. The site limit is in metres above mean sea level,
while the result is relative to the local origin. Forced seasons use the seasonal
estimate directly.</p>
</html>"));
  end Season;

  model SurfaceStore "Water films and snow on exposed surfaces, advanced on the simulation clock"
    input Real seconds,previous "Negative previous time marks a new session";
    input Real rain,snow "Liquid-equivalent millimetres per hour";
    input Real priorWater,priorSnow,priorDry;
    output Real water,pack,drySeconds,impact;
  protected
    constant Real dryPeriod=12*3600;
    Real restart,dt,wetStart,coldStart,age,retention,flakes;
  equation
    restart=noEvent(if previous<0 or seconds<previous then 1 else 0);
    dt=(1-restart)*max(0,seconds-previous);
    impact=min(1,max(0,rain/12));
    flakes=min(1,max(0,snow/2));
    // Start inside an established weather system. Subsequent accumulation
    // is independent of the number of rendered frames.
    wetStart=(1-restart)*priorWater+restart*0.60*impact;
    coldStart=(1-restart)*priorSnow+restart*0.55*flakes;
    age=(1-restart)*priorDry;
    drySeconds=noEvent(if impact>0 then 0 else min(dryPeriod,age+dt));
    retention=noEvent(if impact>0 then 1 else (dryPeriod-drySeconds)/max(1e-6,dryPeriod-age));
    water=min(1,max(0,retention*(1-(1-wetStart)*exp(-dt*impact/15))));
    pack=min(1,max(0,noEvent(if flakes>0 then 1-(1-coldStart)*exp(-dt*flakes/30)
      else coldStart-dt*(1/dryPeriod+impact/120))));
    annotation(Documentation(info="<html>
<p>Feed back the previous water and snow fractions and dry time in seconds. Negative
previous time or a clock reversal starts a new session with initial wetness based on
precipitation. Water and snow outputs are bounded visual fractions, not depths in
millimetres.</p>
</html>"));
  end SurfaceStore;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.Weather.Timeline.ForecastClock\">ForecastClock</a> to
relate Unix UTC seconds to elapsed seconds.
<a href=\"modelica://Rumoca.Weather.Timeline.ForecastFrame\">ForecastFrame</a> compares
an observation time with UTC, whereas
<a href=\"modelica://Rumoca.Weather.Timeline.ForecastEdit\">ForecastEdit</a> compares a
scheduled edit with elapsed time. Mixing the clocks can move an edit outside the
simulation.</p>
<p>For a baseline without observations,
<a href=\"modelica://Rumoca.Weather.Timeline.ForecastSource\">ForecastSource</a> uses
site defaults. <a href=\"modelica://Rumoca.Weather.Timeline.WindSample\">WindSample</a>
adds repeatable wind variation at a given elapsed time.</p>
</html>"));
end Timeline;
