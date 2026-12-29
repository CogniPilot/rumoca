within RumPakStd.Worlds.Ocean;
model HobieSurrogate "Sampled boat on the same club course with moving competitors"
  import Hobie=RumPakStd.Entities.Hobie16;
  extends Hobie.Surrogate.Sail(
    redeclare model Environment=World,
    system(externalWrench=race.racerLoad+{peers.sceneForce[1],peers.sceneForce[2],0,0,0,peers.sceneForce[3]}));
  extends Harbor.RaceEntry(final raceTick=.1,final ownKind=1,race(east=system.sites[1,1],north=system.sites[1,2],
    racerState=system.racerState,racerBowRig=system.bowRig,
    hullStations=Hobie.keelStations,hullWidths=Hobie.hullWidths,hullOffset=Hobie.hullOffset));
protected
  Rumoca.Marine.Sailing.FleetCollision peers(final kind=1,final contactPeriod=Hobie.Surrogate.dt,
    pose=system.fleetPose,tilt=system.fleetTilt,traffic=zeros(4,9),trafficTilt=zeros(4,2),
    sceneTraffic=cat(1,fleet.vessels,zeros(4,9)),sceneTilt=cat(1,fleet.tilt,zeros(4,2)),collisionRank=0);
equation
  hullHits=peers.sceneContact[1:2];
end HobieSurrogate;
