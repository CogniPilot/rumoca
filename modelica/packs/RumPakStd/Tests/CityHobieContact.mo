within RumPakStd.Tests;
model CityHobieContact "City Defender stops before the deployed rudders of a grounded Hobie"
  import City = RumPakStd.Worlds.City;
  City.HobiePlacement boat(startEast=0,startNorth=8,heading=Modelica.Constants.pi/2);
  City.DefenderDrive car(drive=1,placedObstacles=cat(1,{boat.placementBox},zeros(car.nPlacedObstacles-1,7)));
  Real nose = car.chassisENU[2]+car.system.plant.bodyHalfLength;
  Real rudderEdge = boat.placementBox[2]-boat.placementBox[4];
equation
  assert(nose <= rudderEdge+1e-8, "The Defender crossed the Hobie's rudder footprint");
  when terminal() then
    assert(nose > rudderEdge-0.03 and abs(car.speed) < 0.05,
      "The Defender did not reach and stop at the Hobie's rudders");
    assert(min(abs(boat.system.sailAngle)) > 0.05, "Both dry sails should respond to the City wind");
  end when;
  annotation(experiment(StopTime=5,Interval=0.02));
end CityHobieContact;
