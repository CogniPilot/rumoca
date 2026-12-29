within RumPakStd;
model ExteriorVolumes "Local flow material bounds and telemetry in forward, left and up coordinates"
  constant Rumoca.Rendering.FlowVolume duct(
    entity="RumPakStd.Entities.F16.F16",kind=4,drive="jetIntensity",stopAt="crashTime",fleet=true,
    forward=-6.22,up=-0.11,length=1.02,height=0.85,width=0.85);
  constant Rumoca.Rendering.FlowVolume exhaust(
    entity="RumPakStd.Entities.F16.F16",kind=0,drive="afterburner",gain=2.6,stopAt="crashTime",fleet=true,
    forward=-7.36,up=-0.11,anchor=0.5,length=0.8,lengthDrive="afterburner",lengthGain=9.2,
    height=1.54,width=1.54,spreadDrive="nozzleOpening",spreadGain=0.74);
  constant Rumoca.Rendering.FlowVolume compression(
    entity="RumPakStd.Entities.F16.F16",kind=1,drive="transonicVapor",gain=1.6,stopAt="crashTime",
    forward=-1.7,minEyeDistance=4.24,length=10.0,height=9.0,width=12.0,
    spreadDrive="shockSlope",spreadLimit=4.0,spreadGain=1.0);
  constant Rumoca.Rendering.FlowVolume port(
    entity="RumPakStd.Entities.F16.F16",kind=3,drive="wingVapor",gain=1.2,stopAt="crashTime",
    forward=-3.3,left=1.8,up=0.35,minEyeDistance=4.24,length=9.0,height=1.6,width=-3.9);
  constant Rumoca.Rendering.FlowVolume starboard(
    entity="RumPakStd.Entities.F16.F16",kind=3,drive="wingVapor",gain=1.2,stopAt="crashTime",
    forward=-3.3,left=-1.8,up=0.35,minEyeDistance=4.24,length=9.0,height=1.6,width=3.9);
end ExteriorVolumes;
