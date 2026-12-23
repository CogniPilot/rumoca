within RumPakStd.Tests;
model CityHobieContact "City Defender stops at the hull footprint of a placed Hobie"
  import City = RumPakStd.Worlds.City;
  City.HobiePlacement boat(startEast=0,startNorth=8);
  City.DefenderDrive car(drive=1,placedObstacles=cat(1,{boat.placementBox},zeros(car.nPlacedObstacles-1,7)));
  Real nose = car.chassisENU[2]+car.system.plant.bodyHalfLength;
  Real hullEdge = boat.placementBox[2]-boat.placementBox[5];
equation
  assert(nose <= hullEdge+1e-8, "The Defender crossed the Hobie's footprint");
  when terminal() then
    assert(nose > hullEdge-0.03 and abs(car.speed) < 0.05,
      "The Defender did not reach and stop at the Hobie");
  end when;
  annotation(experiment(StopTime=5,Interval=0.02));
end CityHobieContact;
