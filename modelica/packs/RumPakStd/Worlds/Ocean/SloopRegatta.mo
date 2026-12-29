// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean;
model SloopRegatta "Sail the harbor course with crew controls and race timing"
  extends RumPakStd.Entities.PilothouseSloop.Sail(
    redeclare model Environment=World,
    system(raceGoal=cat(1,{1},pilotGoal),navigationMarks=navigation,
      sceneTraffic=cat(1,fleet.vessels,zeros(4,9)),sceneTilt=cat(1,fleet.tilt,zeros(4,2)),
      tacticalCourse={if system.manualHelm<.5 then headingToTurn else 0,system.heading+.64,1},
      externalWrench=race.racerLoad));
  extends Harbor.RaceEntry(final ownKind=0,race(east=system.sites[1,1],north=system.sites[1,2],
    racerState=system.racerState,racerBowRig=system.bowRig,
    hullStations=system.hullStations,hullWidths=system.hullWidths,hullOffset=system.hullOffset));
equation
  hullHits=system.hullHits;
end SloopRegatta;
