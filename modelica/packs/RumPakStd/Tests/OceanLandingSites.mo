within RumPakStd.Tests;

// SPDX-License-Identifier: Apache-2.0

model OceanLandingSites "The RDD2 rests on the decks and beach before takeoff"
  import RumPakStd.Worlds.Ocean.DroneFlight;
  import RumPakStd.Entities.Rdd2.Airframe;
  Real command = if time < 0.7999 then 0 else 1;
  DroneFlight boat(positionENU={-42,-6.5,2.35}, arm=command, climb=command);
  DroneFlight island(positionENU={36,34,3.869778467677436}, arm=command, climb=command);
  DroneFlight beach(positionENU={31.875,30.25,0.98963}, arm=command, climb=command);
  output Real clearance[3] = {boat.system.sites[1,3]-boat.positionENU[3],
                              island.system.sites[1,3]-island.positionENU[3],
                              beach.system.sites[1,3]-beach.positionENU[3]};
equation
  when time >= 0.72 then
    assert(not boat.airborneStart and not island.airborneStart and not beach.airborneStart and
      boat.thrust+island.thrust+beach.thrust < 0.01,
      "The aircraft should start with stopped motors");
    assert(max(abs(clearance - fill(Airframe.skidDrop,3))) < 0.015,
      "A skid did not settle on its landing surface");
    assert(max(abs({boat.height,island.height,beach.height} - clearance)) < 0.01,
      "The altimeter should measure clearance to the landing surface");
    assert(abs(boat.batteryVoltage - 16.786) < 0.01,
      "The resting four-cell pack must include the avionics load");
    assert(max(abs({boat.baseStationRssi,island.baseStationRssi,beach.baseStationRssi}
      - fill(-19.05,3))) < 0.01,
      "Each radio link must use its own launch point and the one metre minimum range");
  end when;
  when time >= 2.75 then
    assert(min(clearance)>1.5 and max({boat.impactTime,island.impactTime,beach.impactTime}) < 0,
      "All aircraft must climb without entering the water");
    assert(boat.batteryVoltage < 16.7 and boat.baseStationRssi < -22,
      "Takeoff should load the battery and increase radio path loss");
  end when;
  annotation(experiment(StopTime=3, Interval=0.04));
end OceanLandingSites;
