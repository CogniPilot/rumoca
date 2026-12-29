within RumPakStd.Entities.SeaRaySundancer320;
model Cruise "Operate the helm in any world with a water field"
  extends RumPakStd.Systems.PowerboatHelm(redeclare model PlatformType = System,
    system(driveMode=driveMode,autoTabs=autoTabs,portTab=portTab,starboardTab=starboardTab));
  input Real driveMode(min=0,max=2)=0,autoTabs(min=0,max=1)=1;
  input Real portTab(min=0,max=12)=0,starboardTab(min=0,max=12)=0;
  output Real portRPM=system.portRPM;
  output Real starboardRPM=system.starboardRPM;
  output Real portAngle=system.portAngle;
  output Real starboardAngle=system.starboardAngle;
  output Real twist=system.twist;
end Cruise;
