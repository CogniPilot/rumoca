within RumPakStd.Worlds.Ocean;
model Regatta "The race course System: committee, marks and racers, on the Ocean world's sampled surface grids"
  import Impact = Rumoca.Marine.Environment.WaveImpacts;
  extends RumPakStd.Entities.RegattaBase(windSea=world.shortWaves,windSeaBearing=world.windBearing,
    localAir=courseWind[:,1:2],
    redeclare discrete Real wakeTile[64,64],
    redeclare discrete Real hullWaveTile[64,64],
    redeclare discrete Real backgroundTile[32,32]);
  outer RumPakStd.Worlds.Ocean.FleetWater world;
  discrete Real courseWind[buoyCapacity+1,3](each start=0,each fixed=true);
  parameter Real bowSites[2,3]=zeros(2,3);
  function launchSites "Intersect the three central hull sections with the loaded waterline"
    input Real vertices[42,3];
    output Real sites[6,3];
  protected
    Integer sheer,chine;
    Real f;
  algorithm
    for i in 1:3 loop
      for j in 1:2 loop
        sheer:=7*i+1+6*(j-1);
        chine:=sheer+3-2*j;
        f:=(.21-vertices[chine,3])/(vertices[sheer,3]-vertices[chine,3]);
        sites[2*i+j-2,:]:=(1-f)*vertices[chine,:]+f*vertices[sheer,:];
      end for;
    end for;
  end launchSites;
  output Real dockState[2]={world.landing.deck,world.landing.speed};
  Real pierPoints[24,3]=Harbor.jettySites(world.landing.deck,world.landing.boxes);
  Impact.Port pier[24];
  Impact.Sites committee(n=6,offsets=launchSites(committeeContactVertices),origin=deckState[1:3],
    axes=hullAxes(deckState[4],deckState[5],-deckState[6]),enabled=1);
  Impact.Sites bow(n=2,offsets=bowSites,origin={east,north,racerState[5]},
    axes=hullAxes(racerState[2],racerState[3],racerState[4]),enabled=racerState[1]);
  Impact.Port markSites[buoyCapacity];
  final parameter Integer siteCount=32+buoyCapacity;
  Impact.System impacts(n=siteCount,level=incident);
  discrete Real incident[siteCount](each start=0,each fixed=true);
equation
  for i in 1:24 loop
    pier[i].point=pierPoints[i,:];
    pier[i].enabled=1;
    connect(pier[i],impacts.sites[i]);
  end for;
  for i in 1:6 loop
    connect(committee.contacts[i],impacts.sites[24+i]);
  end for;
  for i in 1:2 loop
    connect(bow.contacts[i],impacts.sites[30+i]);
  end for;
  for i in 1:buoyCapacity loop
    markSites[i].point={buoyEast[i],buoyNorth[i],markPose[i,1]}+
      transpose(hullAxes(0,markPose[i,2],-markPose[i,3]))*{0,.63,.08};
    markSites[i].enabled=if noEvent(i<=activeBuoys) then 1 else 0;
    connect(markSites[i],impacts.sites[32+i]);
  end for;
  when sample(0,impacts.dt) then
    incident={tide+elevationAt(backgroundTile,impacts.points[i,1],impacts.points[i,2],64)
        +stationChop(windSea,windSeaBearing,impacts.points[i,1],impacts.points[i,2],
          swellHeight,swellK,swellBearing,world.swell[2]+impacts.points[i,1:2]*world.swell[3:4])
        +Rumoca.Marine.Environment.localWaveElevation(wakeTile,hullWaveTile,impacts.points[i,1:2],{driftEast,driftNorth},{east,north},64)
        +swellHeight*sin(world.swell[2]+impacts.points[i,1:2]*world.swell[3:4]) for i in 1:siteCount};
  end when;
  when sample(0,world.wind.dt) then
    courseWind={Rumoca.Marine.Environment.sampleWind(world.wind.field,
        mooringPoint[i,1],mooringPoint[i,2],world.wind.period) for i in 1:buoyCapacity+1};
  end when;
  when sample(0,world.waves.dt) then
    wakeTile=world.waves.height;
    hullWaveTile=world.waves.wakeHeight;
  end when;
  // The world's water column computes its spectral tile every 0.2 s.
  when sample(0,.2) then
    backgroundTile=world.boatWater.tile;
  end when;
end Regatta;
