within RumPakStd.Entities.Hobie16.Surrogate;
model Boat "Recurrent motion and rig response in a measured local sea"
  import Sailing=Rumoca.Marine.Sailing;
  extends Motion;
  extends Rumoca.Marine.Sailing.SailingVessel(
    manualHelm=1,
    rudderInput=0,
    trimInput=0,
    vangInput=.5,
    downhaulInput=.5,
    outhaulInput=.65,
    sailVortexLattice=0,
    deckManual=0,
    jibSheetCommand=2,
    manualJibAssist=1,
    ballastManual=0,
    mainCarInput=.2,
    jibCarInput=.45,
    jibHalyardInput=.55,
    ballastCmdX=0,
    ballastCmdY=0,
    signedLogSpeed(start=.45,fixed=true),
    cupSpeed(start=0,fixed=true),
    vane(start=0,fixed=true));
  discrete Real geometry[350](each start=0,each fixed=true);
  output Real trimRate[2]=state[15:16];
  Real mastRotation=state[17],boomElevation=state[18],mainCar=state[19];
  constant Real maximumLine=sqrt(.90^2+.0234^2+.004^2)+sqrt(.90^2+.042^2+.059^2)+.06;
  output Real linePaid[3]=state[22:24];
  output Real ballastZ=.52;
  Real awx=(field[1]-ve)*cos(heading)+(field[2]-vn)*sin(heading);
  Real awy=-(field[1]-ve)*sin(heading)+(field[2]-vn)*cos(heading);
  discrete output Real vaneRate(start=0,fixed=true),downhaul(start=0,fixed=true);
  Real workingDirection=if sin(vane)>=0 then -1 else 1;
  output Real forestayTension=max(0,geometry[337]);
  Real mainGooseneck[3]=geometry[253:255];
  Real mastStations[8,3]={{geometry[192+3*(i-1)+j] for j in 1:3} for i in 1:8};
  Real sectionVolume[2,6]={{max(0,geometry[338+6*(i-1)+k]) for k in 1:6} for i in 1:2};
  discrete output Real bowSources[14,6](each start=0,each fixed=true);
  discrete Real bowProfile[4,25,4](each start=0,each fixed=true);
protected
  final parameter Trained.Geometry panels;
equation
  trim=state[13:14];
  travelerEase=min(1,max(0,(state[21]-atRest[18])/(maximumLine-atRest[18])));
  jibSheet=state[25];
  jibCar=state[26];
  ballastX=state[27];
  ballastY=state[28];
  rudder=state[29];
  payout=state[30];
  mainClewOffset=state[31];
  jibWorkingSide=if abs(jibSheetCommand)<=1 then -sign(jibSheetCommand) else workingDirection;
  downhaulTension=45000*downhaul/(7.315*cos(.112)+45000/40000);
  activeSailAerodynamics=integer(sailVortexLattice);
  sheetYaw=geometry[331:333];
  mainTension=max(0,geometry[334]);
  jibSheetLoads={max(0,geometry[335]),max(0,geometry[336])};
  jibHalyardTension=max(0,geometry[338]);
  standingPaths={{{geometry[216+9*(i-1)+3*(j-1)+k] for k in 1:3} for j in 1:3} for i in 1:4};
  sheetRotation=sailAxes(trim);
  rigContactVertices=cloth(geometry[1:192],sheetRotation);
  rigContactCapsules=Sailing.RigContact.appendRig(
    Sailing.Sailboat.rigCapsules(mastStations,standingPaths[{1,2,4},:,:],rudder),
    mainGooseneck,sheetRotation[1,:,:],boomElevation,2.873);
  controls={rudderInput,trimInput,1-manualHelm,vangInput,downhaulInput,outhaulInput,
    sailVortexLattice,deckManual,if abs(jibSheetCommand)<=1 then 1 else 0,manualJibAssist,ballastManual,
    mainCarInput,jibCarInput,jibSheetCommand,jibHalyardInput,ballastCmdX,ballastCmdY/ballastTrapezeReach,seaState};
  when sample(0,dt) then
    geometry=decode(state[1:31],field,controls,scaling,panels);
    signedLogSpeed=if initial() then surge else pre(signedLogSpeed)+(surge+.012*sin(7*time)-pre(signedLogSpeed))*(1-exp(-dt/.42));
    cupSpeed=if initial() then sqrt(awx^2+awy^2) else pre(cupSpeed)+(sqrt(awx^2+awy^2)-pre(cupSpeed))*(1-exp(-dt/.32));
    vaneRate=if initial() then 0 else (pre(vaneRate)+64*dt*sin(atan2(-awy,-awx)-pre(vane)))/(1+12*dt);
    vane=if initial() then atan2(-awy,-awx) else pre(vane)+dt*vaneRate;
    downhaul=if initial() then 0 else pre(downhaul)+(.14*downhaulInput-pre(downhaul))*(1-exp(-dt/.25));
    (bowSources,bowProfile)=BowWave({surge,sway},Rumoca.Marine.Environment.hullSource(
      0,0,0,heel,pitch,keelStations,hullOffset,sectionVolume),keelStations,hullWidths,awy);
  end when;
end Boat;
