within RumPakStd.Worlds.Ocean;
model DroneFlight "Start in controlled hover over water and parked on land"
  extends RumPakStd.Entities.Rdd2.Flight(
    redeclare model Environment=FlightEnvironment,
    world(focus=system.sites[1,:]),
    final waterPresent=true,
    final airborneStart=Rumoca.Marine.Sailing.Shore.seabed(positionENU[1],positionENU[2])<waterLevel,
    system(plant(initialGroundClearance_m=if airborneStart then max(0.02,waterLevel+5-positionENU[3]) else 0.02)));
end DroneFlight;
