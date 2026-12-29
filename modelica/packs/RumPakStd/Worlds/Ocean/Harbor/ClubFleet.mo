// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
model ClubFleet "Two optional competitors sharing the local boat's start, marks and collision clock"
  import H=RumPakStd.Entities.Hobie16;
  import Sailing=Rumoca.Marine.Sailing;
  parameter Real raceTick(unit="s",min=Modelica.Constants.small)=Rumoca.Simulation.Systems.contactTick;
  final parameter Real scorePeriod=max(.05,raceTick);
  input Real count(min=0,max=2);
  input Real own[9],ownTilt[2],committee[1,9];
  input Real ends[2,2],marks[3,2],level[3,3],drift[3,2],rates[3,3],start;
  input Real wireStiffness,wireDamping;
  output Real vessels[2,9],tilt[2,2];
  output Real reaction[3,6];
  output Real status[2],lap[2];
  Rumoca.Simulation.Systems.Render render(nEntities=2,present=racers.present);
protected
  H.FleetBoat racers[2](id={4,5},each meshId=4,startPose=[-10,-18,-1.74;-15,-33,-1.74]);
  ClubSkipper pilot[2](each final callPeriod=raceTick,each final scorePeriod=scorePeriod,
    each raceStart=start,each ends=ends,each marks=marks,each committee=committee[1,2:3]);
  Rumoca.Simulation.Systems.ShellContacts shore[2](each final contactStep=H.Surrogate.dt,present=racers.present,bodyId={4,5},each final sites=
    Sailing.HullContact.hullSites(H.keelStations,H.hullWidths,H.hullOffset,true));
  Real neighbors[2,3,9],neighborTilt[2,3,2];
  Sailing.RacerContacts contacts[2](each final markPeriod=raceTick,each final peerPeriod=max(.02,raceTick),
    rank={4,5},each stations=H.keelStations,each widths=H.hullWidths,
    each offset=H.hullOffset,each marks=marks,each level=level,each drift=drift,each rates=rates,
    each wireStiffness=wireStiffness,each wireDamping=wireDamping);
equation
  for i in 1:2 loop
    connect(racers[i].commands,pilot[i].orders);
    connect(racers[i].shell,shore[i].frame);
    connect(racers[i].rendered,render.entities[i]);
    racers[i].present=if count>=i then 1 else 0;
    vessels[i,:]=racers[i].track;
    tilt[i,:]=racers[i].racerState[3:4];
    neighbors[i,1,:]=own;
    neighbors[i,2,:]=vessels[3-i,:];
    neighbors[i,3,:]=committee[1,:];
    neighborTilt[i,1,:]=ownTilt;
    neighborTilt[i,2,:]=tilt[3-i,:];
    neighborTilt[i,3,:]=zeros(2);
    pilot[i].east=vessels[i,2];
    pilot[i].north=vessels[i,3];
    pilot[i].racerState=racers[i].racerState;
    pilot[i].logSpeed=racers[i].logSpeed;
    pilot[i].wind=racers[i].wind;
    pilot[i].neighbors=neighbors[i,:,:];
    pilot[i].loads=if count>=i then {contacts[i].hit[1],contacts[i].hit[2],0} else zeros(3);
    status[i]=if count>=i then 1+pilot[i].stage else 0;
    lap[i]=if count>=i then pilot[i].lapTime else 0;
    // The moored launch is already one of the world's solid supports.
    // Only the two sailing peers use the moving hull contact calculation.
    contacts[i].track=vessels[i,:];
    contacts[i].state=racers[i].racerState;
    contacts[i].traffic=neighbors[i,1:2,:];
    contacts[i].trafficTilt=neighborTilt[i,1:2,:];
    for b in 1:3 loop
      pilot[i].touch[b]=sqrt(contacts[i].markWrench[b,1:3]*contacts[i].markWrench[b,1:3]);
    end for;
    racers[i].load=contacts[i].load;
  end for;
  reaction=contacts[1].markWrench[:,7:12]+contacts[2].markWrench[:,7:12];
end ClubFleet;
