within RumPakStd.Entities.Hobie16;
model Sail "Hobie 16 with helm, deck trim and crew weight controls"
  extends RumPakStd.Systems.SailingHelm(redeclare replaceable model PlatformType=System constrainedby Rumoca.Simulation.Robotics.PartialSystem,
    system(deckManual=deckManual,mainCarInput=traveler,jibCarInput=lead,
      jibSheetCommand=if jibManual>.5 then jib else 2,
      manualJibAssist=tackAssist,jibHalyardInput=halyard,
      ballastManual=crewManual,ballastCmdX=foreAft,
      ballastCmdY=outboard*system.ballastTrapezeReach));
  input Real deckManual(min=0,max=1)=0,jibManual(min=0,max=1)=0,
    tackAssist(min=0,max=1)=1,crewManual(min=0,max=1)=0;
  input Real traveler(min=0,max=1)=.20,lead(min=0,max=.88)=.45,
    jib(min=-1,max=1)=0,halyard(min=0,max=1)=.55;
  input Real showCrew(min=0,max=1)=1;
  output Real crewVisible=showCrew;
  input Real foreAft(min=-.72,max=.72)=0 "Crew forward of centre [m]";
  input Real outboard(min=-1,max=1)=0 "Port-positive share of trapeze reach";
  output Real crewX=system.ballastX,crewY=system.ballastY;
  output Real crewAcross=crewY/system.ballastTrapezeReach;
  output Real actualMainCar=system.travelerEase,actualJibCar=system.jibCar;
  output Real workingJib=-system.jibWorkingSide*(1-system.jibSheet)
    "Haul on the working sheet, negative port, positive starboard";
  output Real portJib=system.jibSheetLoads[1],starboardJib=system.jibSheetLoads[2];
  output Real mainLoad=system.mainTension "Resultant mainsheet force at the boom [N]";
  output Real mainTrim=system.trim[1],jibTrim=system.trim[2];
  output Real mainDrive=system.sheetYaw[1],jibDrive=sum(system.sheetYaw[2:3])
    "Torque from the sheet forces about each luff [N m]";
end Sail;
