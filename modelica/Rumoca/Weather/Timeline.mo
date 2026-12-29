// SPDX-License-Identifier: Apache-2.0
within Rumoca.Weather;
package Timeline "Sample observations and operator edits on a common simulation clock"
  model ForecastSource "Clear air at the supplied site, before forecasts or operator edits"
    input Real epoch,seconds "Unix UTC origin and elapsed simulation seconds";
    input Real siteEast,siteNorth,siteCover,siteVisibility;
    output Real utc,east,north,kelvin,rain,snow,low,middle,high,hail,visibility;
  protected
    constant Rumoca.Weather.Conditions clear(east=0,north=0,kelvin=288.15,rain=0,snow=0,low=0,middle=0,high=0);
  equation
    utc = epoch+seconds;
    east = siteEast;
    north = siteNorth;
    kelvin = clear.kelvin;
    rain = clear.rain;
    snow = clear.snow;
    low = siteCover;
    middle = clear.middle;
    high = clear.high;
    hail = clear.hail;
    visibility = noEvent(if siteVisibility >= 1 then siteVisibility else clear.visibility);
  end ForecastSource;

  model ForecastClock "Anchor the chosen UTC instant and include edits at the rounded solver boundary"
    input Real utc,seconds;
    output Real epoch,sampleTime;
  equation
    epoch = utc-seconds;
    sampleTime = seconds+1e-9;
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
  end ForecastFields;

  model ForecastFrame "Hold the first observation before its validity time, then advance at each UTC boundary"
    input Real epoch,utc,validUtc,first;
    output Real current,nextTime;
  equation
    current = noEvent(if first > 0 or validUtc <= utc then 1 else 0);
    nextTime = validUtc-epoch;
  end ForecastFrame;

  model ForecastEdit "An active clear restores the selected observation and quick settings before the edit"
    input Real elapsed,scheduled,clear,observationDue;
    output Real active,restore,nextTime;
  equation
    active = noEvent(if scheduled <= elapsed then 1 else 0);
    restore = noEvent(if active > 0 and clear > 0 then 1 else 0);
    nextTime = min(observationDue,scheduled);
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
  end HourlyForecast;
end Timeline;
