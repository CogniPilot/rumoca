// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Tests;
model CourseEdits "Reposition a moored mark between heats without disturbing the other stations"
  import Rumoca.Marine.Sailing.Shore;
  parameter Real defaults[3,3]=[-27,-46,-8;-220,-102,-12;-63,-225,-12];
  Worlds.Ocean.Harbor.CourseEditor chart(original=defaults,reach={5,5,5},upwind={1,0},
    vessel={3,-15},committee={-42,-6.5},request=floor(min(time,.5)*10+.01),
    stage=if time>.48 then 3 else 1,
    target=if time<.18 then 2 elseif time<.28 then 1 else 3,
    east=if time>.48 then -112 elseif time>.38 then -96 else -75,
    north=if time>.18 and time<.28 then 500 else 55);
equation
  when time >= .16 then
    assert(abs(chart.status-1)<.5 and abs(chart.stations[2,1]+75)<1e-6 and abs(chart.stations[2,2]-55)<1e-6
        and abs(chart.stations[2,3]-Shore.seabed(-70,55))<1e-6,
      "The mark and its own anchor depth must move together");
  end when;
  when time >= .26 then
    assert(abs(chart.status-4)<.5 and max(abs(chart.stations[1,:]-defaults[1,:]))<1e-6,
      "An out-of-bounds edit moved the pin");
  end when;
  when time >= .36 then
    assert(abs(chart.status-3)<.5 and max(abs(chart.stations[3,:]-defaults[3,:]))<1e-6,
      "A mark was placed on top of another mark");
  end when;
  when time >= .46 then
    assert(abs(chart.status-1)<.5 and abs(chart.stations[3,1]+96)<1e-6 and abs(chart.stations[2,1]+75)<1e-6,
      "Moving the next mark lost a previous change");
  end when;
  when time >= .56 then
    assert(abs(chart.status-5)<.5 and abs(chart.stations[3,1]+96)<1e-6,
      "A chart edit should be rejected after the start");
  end when;
  annotation(experiment(StopTime=.6,Interval=.01));
end CourseEdits;
