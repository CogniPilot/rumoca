within RumPakStd.Entities.Piccard;
model Dive "Survey submarine with manual translation, attitude, depth and ballast"
  extends RumPakStd.Systems.Sounding(redeclare model PlatformType=System,
    transducer={.6,0,-.15},fanDepression=.21,
    acoustic(enabled=if system.powered then sonar else 0),
    system(hotelPower=12,accessoryPower=6*lights+4*sonar,manual=1-route,pilot={surge,sway,turn,climb},
      manualMode=mode,attitudePilot={bank,pitch},ballastTrim=if trimManual>.5 then fillLevel else -1));
  input Real lights(min=0,max=1)=1 "Survey lamps";
  output Real surveyPower=if system.powered then lights else 0;
  input Real route(min=0,max=1)=0,mode(min=0,max=3)=0;
  input Real surge=0,sway=0,turn=0,climb=0,bank=0,pitch=0;
  input Real trimManual(min=0,max=1)=0,fillLevel(min=0,max=1)=.5;
  Rumoca.Simulation.Systems.Collision.TerrainQuery sounding(
    final nSites=1,sites=system.sites[1:1,:]);
  output Real heightAboveTerrain=system.sites[1,3]-sounding.height[1]
    "Vertical distance to the bed at the body origin";
  output Real depth=max(0,system.surface[1]-system.sites[1,3]);
  output Real pressure=system.pressure;
  output Real speed=system.speed;
  output Real charge=system.charge;
  output Real voltage=system.voltage;
  output Real currentDraw=system.currentDraw;
  output Real thrusterRPM=system.thrusterRPM;
  output Real climbRate=system.climbRate;
  output Real contact=system.contact;
end Dive;
